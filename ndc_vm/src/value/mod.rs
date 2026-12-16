mod function;
mod number;
mod numeric;
mod opaque;
mod range;
mod string;

pub use function::*;
pub use number::{AdvancedNumber, BinaryOperatorError, ExactFraction, NumberToFloatError};
pub use numeric::{NumericMode, NumericRef};
pub use opaque::OpaqueValue;
pub use range::{Ints, Range, RangeFrom, Walk};
pub use string::VmString;

use crate::hash_map::HashMap;
use crate::iterator::ValueIter;
use crate::lazy::{Lazy, LazyCursor};
use ndc_core::collections::quality_hasher;
use ndc_core::r#struct::StructInfo;
use ndc_core::{StaticType, TypeCtor};
use std::cell::RefCell;
use std::cmp::{Ordering, Reverse};
use std::collections::BinaryHeap;
use std::collections::VecDeque;
use std::fmt;
use std::fmt::Formatter;
use std::hash::{Hash, Hasher};
use std::rc::Rc;

thread_local! {
    static UNIT: Value = Value::Object(Rc::new(Object::Tuple(vec![])));
}

const DIAGNOSTIC_TYPE_MAX_DEPTH: usize = 4;
const DIAGNOSTIC_TYPE_VALUE_BUDGET: usize = 256;
type ConformanceKey = (*const Object, *const StaticType);
type ConformanceCache = HashMap<ConformanceKey, bool>;

fn bounded_element_type<'a>(
    values: impl Iterator<Item = &'a Value>,
    depth: usize,
    budget: &mut usize,
) -> StaticType {
    let mut element_type: Option<StaticType> = None;
    for value in values {
        if *budget == 0 {
            return StaticType::Any;
        }
        let found = value.static_type_with_budget(depth, budget);
        element_type = Some(match element_type {
            Some(previous) => previous.join(&found),
            None => found,
        });
    }
    element_type.unwrap_or(StaticType::Any)
}

/// What [`Value::deep_copy`] has copied so far: each original container's
/// address, with its copy.
type DeepCopies = HashMap<*const Object, Rc<Object>>;

fn deep_copy_all<'a, C: FromIterator<Value>>(
    values: impl Iterator<Item = &'a Value>,
    copies: &mut DeepCopies,
) -> C {
    values.map(|value| value.deep_copy_with(copies)).collect()
}

/// What [`Value::unshare`] has copied so far: each container it copied, by
/// its address and the part of the type it was reached as, with the
/// container itself, kept so that no other container gets its address while
/// the walk goes on, and the copy.
type UnsharedCopies = HashMap<(*const Object, *const StaticType), (Value, Value)>;

/// Gives each of `values`, a `target`, containers of its own, as
/// [`Value::unshare`] does. Whether it replaced any of them.
fn unshare_all<'v>(
    values: impl IntoIterator<Item = &'v mut Value>,
    target: &StaticType,
    copies: &mut UnsharedCopies,
) -> bool {
    // A list of Ints has nothing in it to copy, so it isn't walked.
    if !target.holds_a_mutable_container() {
        return false;
    }
    values.into_iter().fold(false, |replaced, value| {
        value.unshare_with(target, copies) | replaced
    })
}

/// Enumerates all the different types of values that exist in the language
/// All values should be pretty cheap to clone because the bigger ones are wrapped using Rc's
pub enum Value {
    Int(i64),
    Float(f64),
    Number(Rc<AdvancedNumber>),
    Bool(bool),
    None,
    Object(Rc<Object>),
    /// A captured local, shared by the frame that declares it and the
    /// closures that capture it. It lives in the local's register or a
    /// closure's upvalues and is never a value a program can see.
    Cell(Rc<RefCell<Self>>),
}

/// What a map gives a key it doesn't hold when it's read, which the map
/// then holds under that key: the `0` of `%{:0}`, or a new list from
/// `fn() => []` in `%{:fn() => []}`. The compiler picks which from the
/// default's type.
#[derive(Clone, Debug)]
pub enum MapDefault {
    /// The value every missing key gets, as `0` in `%{:0}`. A function here
    /// is a value like any other and is never called: `d` in
    /// `let d: Any = fn() => 1; %{:d}`.
    Value(Value),
    /// A function that takes no arguments, called for each missing key to
    /// make its value, as `fn() => []` in `%{:fn() => []}`. It's behind an
    /// `Rc` so that an `Option<MapDefault>` is as small as a `Value`, which
    /// keeps a map, and so every `Object`, at 56 bytes.
    Make(Rc<Function>),
}

#[derive(Clone)]
pub enum Object {
    Some(Value),
    String(VmString),
    List(RefCell<Vec<Value>>),
    Tuple(Vec<Value>),
    Map {
        entries: RefCell<HashMap<Value, Value>>,
        default: Option<MapDefault>,
    },
    Function(Function),
    Struct {
        info: Rc<StructInfo>,
        fields: RefCell<Vec<Value>>,
    },
    /// `a..b` or `a..=b`.
    Range(Range),
    /// `a..`: the `Int`s from `a` on, up to the largest.
    RangeFrom(RangeFrom),
    /// `lazy(xs)` and what the functions that take one give.
    Lazy(Lazy),
    /// Where a `for` loop over a deque, string, map, heap or range has got
    /// to, in the loop's register: never a value a program holds.
    Cursor(Rc<RefCell<ValueIter>>),
    /// Where a `for` loop over a lazy sequence has got to, in the loop's
    /// register: never a value a program holds.
    LazyCursor(Rc<RefCell<LazyCursor>>),
    Deque(RefCell<VecDeque<Value>>),
    MinHeap(RefCell<BinaryHeap<Reverse<OrdValue>>>),
    MaxHeap(RefCell<BinaryHeap<OrdValue>>),
    /// A value of a type a native library defines, such as a solver's term.
    Opaque(Rc<dyn OpaqueValue>),
}

/// Newtype wrapper around `Value` that imposes a total order so values can be
/// stored in a `BinaryHeap`.
#[derive(Clone)]
pub struct OrdValue(pub Value);

impl PartialEq for OrdValue {
    fn eq(&self, other: &Self) -> bool {
        self.0 == other.0
    }
}
impl Eq for OrdValue {}
impl PartialOrd for OrdValue {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}
impl Ord for OrdValue {
    fn cmp(&self, other: &Self) -> Ordering {
        self.0.partial_cmp(&other.0).unwrap_or(Ordering::Equal)
    }
}

impl Value {
    pub fn unit() -> Self {
        UNIT.with(Clone::clone)
    }

    pub fn is_unit(&self) -> bool {
        matches!(self, Self::Object(obj) if matches!(&**obj, Object::Tuple(v) if v.is_empty()))
    }

    pub fn function(function: Function) -> Self {
        Self::Object(Rc::new(Object::Function(function)))
    }

    pub fn string<S: Into<String>>(string: S) -> Self {
        Self::Object(Rc::new(Object::String(VmString::new(string.into()))))
    }

    pub fn range(range: Range) -> Self {
        Self::Object(Rc::new(Object::Range(range)))
    }

    pub fn range_from(range: RangeFrom) -> Self {
        Self::Object(Rc::new(Object::RangeFrom(range)))
    }

    pub fn list(values: Vec<Self>) -> Self {
        Self::Object(Rc::new(Object::list(values)))
    }

    pub fn tuple(values: Vec<Self>) -> Self {
        Self::Object(Rc::new(Object::Tuple(values)))
    }

    /// The map a map literal makes of its `pairs`, of which there are
    /// `len`, put in in order, so a key replaces an equal one before it:
    /// `%{1: "a", 1: "b"}` is `%{1: "b"}`. It makes the map as the VM's
    /// `MakeMap` does, with room for `len` keys, so a map the compiler
    /// builds as a constant iterates in the same order as one `MakeMap`
    /// makes.
    pub fn map_literal(
        pairs: impl IntoIterator<Item = (Self, Self)>,
        len: usize,
        default: Option<MapDefault>,
    ) -> Self {
        let mut entries = HashMap::with_capacity_and_hasher(len, Default::default());
        for (key, value) in pairs {
            entries.insert(key, value);
        }
        Self::Object(Rc::new(Object::map(entries, default)))
    }

    /// Whether nothing can change this value, or anything in it: a number,
    /// a bool, `None`, a range, or a tuple or option of those, as
    /// `(-1, 0)`. A string, list, map, deque, heap or struct can change,
    /// through anything that holds it, and so can a tuple that holds one,
    /// as `(1, [])`.
    pub fn is_immutable(&self) -> bool {
        match self {
            Self::Int(_) | Self::Float(_) | Self::Number(_) | Self::Bool(_) | Self::None => true,
            Self::Object(object) => match object.as_ref() {
                Object::Tuple(values) => values.iter().all(Self::is_immutable),
                Object::Some(value) => value.is_immutable(),
                Object::Range(_) | Object::RangeFrom(_) | Object::Opaque(_) => true,
                Object::String(_)
                | Object::List(_)
                | Object::Map { .. }
                | Object::Function(_)
                | Object::Struct { .. }
                | Object::Lazy(_)
                | Object::Cursor(_)
                | Object::LazyCursor(_)
                | Object::Deque(_)
                | Object::MinHeap(_)
                | Object::MaxHeap(_) => false,
            },
            Self::Cell(_) => false,
        }
    }

    /// Whether going over this value with a `for` loop gives out only
    /// values nothing can change, or new ones, so a loop can't change it
    /// through what it gets: a string's characters are new strings, and
    /// `[(0, 1), (1, 0)]` gives tuples of numbers. `["a", "b"]` gives the
    /// strings it holds, which the loop could change.
    pub fn iterates_immutably(&self) -> bool {
        let Self::Object(object) = self else {
            return false;
        };
        match object.as_ref() {
            Object::String(_) | Object::Range(_) | Object::RangeFrom(_) => true,
            Object::Tuple(values) => values.iter().all(Self::is_immutable),
            Object::List(values) => values.borrow().iter().all(Self::is_immutable),
            Object::Map { entries, .. } => entries
                .borrow()
                .iter()
                .all(|(key, value)| key.is_immutable() && value.is_immutable()),
            _ => false,
        }
    }

    /// `Some(value)`, or `None` when there's no value.
    pub fn option(value: Option<Self>) -> Self {
        value.map_or(Self::None, |value| {
            Self::Object(Rc::new(Object::Some(value)))
        })
    }

    pub fn int(i: i64) -> Self {
        Self::Int(i)
    }

    pub fn float(f: f64) -> Self {
        Self::Float(f)
    }

    pub fn bigint(i: num::BigInt) -> Self {
        Self::number(AdvancedNumber::Int(i))
    }

    pub fn complex(c: num::complex::Complex64) -> Self {
        Self::number(AdvancedNumber::Complex(c))
    }

    pub fn number(number: AdvancedNumber) -> Self {
        Self::Number(Rc::new(number))
    }

    /// Creates a shallow copy: scalars are copied by value; mutable collection
    /// types (String, List, Map, Deque, heaps, structs) get new independent
    /// containers with cloned contents; immutable / identity types (Tuple,
    /// Function, Some, ranges, lazy sequences) share the Rc.
    pub fn shallow_clone(&self) -> Self {
        match self {
            Self::Object(obj) => match obj.as_ref() {
                Object::String(string) => Self::string(string.borrow().clone()),
                Object::List(refcell) => Self::Object(Rc::new(Object::List(RefCell::new(
                    refcell.borrow().clone(),
                )))),
                Object::Deque(refcell) => Self::Object(Rc::new(Object::Deque(RefCell::new(
                    refcell.borrow().clone(),
                )))),
                Object::MinHeap(refcell) => Self::Object(Rc::new(Object::MinHeap(RefCell::new(
                    refcell.borrow().clone(),
                )))),
                Object::MaxHeap(refcell) => Self::Object(Rc::new(Object::MaxHeap(RefCell::new(
                    refcell.borrow().clone(),
                )))),
                Object::Map { entries, default } => Self::Object(Rc::new(Object::Map {
                    entries: RefCell::new(entries.borrow().clone()),
                    default: default.clone(),
                })),
                Object::Struct { info, fields } => Self::Object(Rc::new(Object::Struct {
                    info: Rc::clone(info),
                    fields: RefCell::new(fields.borrow().clone()),
                })),
                _ => Self::Object(obj.clone()),
            },
            // Scalars are already independent — just copy.
            other => other.clone(),
        }
    }

    /// Creates a deep copy: all nested mutable containers are recursively
    /// duplicated so the result shares no mutable state with the original.
    ///
    /// Each container is copied once, so the copy has the same shape as the
    /// original: `[a, a]` copies to `[b, b]` with one new `b`, and a list
    /// that holds itself copies to a new list that holds itself.
    pub fn deep_copy(&self) -> Self {
        self.deep_copy_with(&mut HashMap::default())
    }

    /// [`Self::deep_copy`], where `copies` maps each container copied so far
    /// to its copy.
    fn deep_copy_with(&self, copies: &mut DeepCopies) -> Self {
        match self {
            Self::Object(obj) => Self::Object(Object::deep_copy(obj, copies)),
            other => other.clone(),
        }
    }

    /// Returns the static type of this value.
    ///
    /// # Performance
    ///
    /// **O(n) for `List`, `Map`, and `Deque`** — these variants iterate all
    /// elements to join their types into the element type.  Avoid calling this in
    /// hot paths on container values.
    pub fn static_type(&self) -> StaticType {
        let mut budget = usize::MAX;
        self.static_type_with_budget(usize::MAX, &mut budget)
    }

    /// Returns a runtime type description whose recursion depth and total
    /// number of inspected values are bounded. Once either limit is reached,
    /// the remaining subtree is widened to `Any`.
    pub fn diagnostic_type(&self) -> StaticType {
        let mut budget = DIAGNOSTIC_TYPE_VALUE_BUDGET;
        self.static_type_with_budget(DIAGNOSTIC_TYPE_MAX_DEPTH, &mut budget)
    }

    fn static_type_with_budget(&self, depth: usize, budget: &mut usize) -> StaticType {
        if *budget == 0 {
            return StaticType::Any;
        }
        *budget -= 1;

        match self {
            Self::Int(_) => StaticType::int(),
            Self::Float(_) => StaticType::float(),
            Self::Number(_) => StaticType::number(),
            Self::Bool(_) => StaticType::bool(),
            Self::None => StaticType::option(StaticType::Any),
            Self::Object(obj) => obj.static_type_with_budget(depth, budget),
            Self::Cell(cell) => cell.borrow().static_type_with_budget(depth, budget),
        }
    }

    /// Whether this value is a `target`, a type that holds no other values
    /// as a container does: a scalar, a struct, a function or a range.
    /// A function is one if its own type says so (see [`Function::fit`]):
    /// only [`Self::converted_to`] can make one that may be one a function
    /// whose calls are checked.
    fn is_a(&self, target: &StaticType) -> bool {
        if let StaticType::Function { .. } = target
            && let Self::Object(object) = self
            && let Object::Function(function) = object.as_ref()
        {
            return function.fit(target) == FunctionFit::Proven;
        }
        self.static_type() == *target
    }

    /// This value as a `target`, if it is one, checking every element of a
    /// container, or `Err` with the value as it was if it isn't: a function
    /// that may be a function `target` is wrapped so that each call checks
    /// what it returns, and a container something else holds is copied (see
    /// `Value::unshare`).
    pub fn converted_to(mut self, target: &StaticType) -> Result<Self, Self> {
        if let StaticType::Function { .. } = target
            && let Self::Object(object) = &self
            && let Object::Function(function) = object.as_ref()
        {
            return match function.fit(target) {
                FunctionFit::Proven => Ok(self),
                FunctionFit::IfChecked => Ok(Self::function(Function::Checked {
                    function: Rc::new(function.unchecked().clone()),
                    typ: Box::new(target.clone()),
                })),
                FunctionFit::No => Err(self),
            };
        }
        if !self.conforms_to(target) {
            return Err(self);
        }
        self.unshare(target);
        Ok(self)
    }

    /// Gives this value, a `target`, containers of its own: each list, map,
    /// deque or heap that `target` names and that something else holds is
    /// copied, and a tuple or `Some` around a copy is rebuilt around it.
    /// After `let a: Any = xs`, `cast::<[Any]>(a)` gets a copy of `xs`'s
    /// list, so a push through one leaves the other as it was, and
    /// `cast::<[Int]>([1, 2])` gets the list itself, which nothing else
    /// holds.
    ///
    /// Something else holds a container when its reference count is above
    /// one, or when it's reached through a tuple or `Some` that something
    /// else holds: copying the tuple's elements counts one more for each.
    /// A count that's one too high, as a leftover register can make it,
    /// costs a copy that wasn't needed.
    ///
    /// Only what `target` names is copied: in `[[Int]]` the inner lists
    /// too, in `[Any]` the list but none of its elements. A container
    /// reached twice as the same part of `target` is copied once.
    fn unshare(&mut self, target: &StaticType) {
        if target.holds_a_mutable_container() {
            self.unshare_with(target, &mut UnsharedCopies::default());
        }
    }

    /// [`Self::unshare`], where `copies` has what's been copied so far.
    /// Whether it replaced this value with a copy.
    fn unshare_with(&mut self, target: &StaticType, copies: &mut UnsharedCopies) -> bool {
        if !target.holds_a_mutable_container() {
            return false;
        }
        let Self::Object(object) = self else {
            return false;
        };
        let key = (Rc::as_ptr(object), std::ptr::from_ref(target));
        if let Some((_, copy)) = copies.get(&key) {
            *self = copy.clone();
            return true;
        }
        if let Some(object) = Rc::get_mut(object) {
            // Nothing else holds it, so it's kept, and only what's in it may
            // be copied.
            object.unshare_contents(target, copies);
            return false;
        }
        let Some(copy) = object.unshared_copy(target, copies) else {
            return false;
        };
        let original = std::mem::replace(self, Self::Object(Rc::new(copy)));
        copies.insert(key, (original, self.clone()));
        true
    }

    /// Check whether this value conforms to `target`, scanning container
    /// elements recursively. Empty containers conform to any element type.
    ///
    /// It backs the runtime check of casts, and of the arguments of a call of
    /// a [`Function::Checked`]. Shared container aliases are memoized by object and target
    /// type. What a lazy sequence gives can't be checked without making it,
    /// so it only conforms to a `Lazy<Any>`.
    pub fn conforms_to(&self, target: &StaticType) -> bool {
        self.conforms_to_cached(target, &mut ConformanceCache::default())
    }

    fn conforms_to_cached(&self, target: &StaticType, cache: &mut ConformanceCache) -> bool {
        // Only a container target looks inside the value, which may be shared
        // or cyclic; checking against another type takes no time to redo.
        let looks_inside = matches!(
            target,
            StaticType::Tuple(_)
                | StaticType::Named(
                    TypeCtor::Option
                        | TypeCtor::List
                        | TypeCtor::Deque
                        | TypeCtor::Map
                        | TypeCtor::MinHeap
                        | TypeCtor::MaxHeap
                        | TypeCtor::Iterable,
                    _
                )
        );
        let cache_key = match self {
            Self::Object(object) if looks_inside => {
                Some((Rc::as_ptr(object), std::ptr::from_ref(target)))
            }
            _ => None,
        };
        if let Some(cache_key) = cache_key
            && let Some(result) = cache.get(&cache_key)
        {
            return *result;
        }

        // Static types are finite trees, so this pair cannot be re-entered
        // before its result is stored.
        let result = match target {
            target if target.is_unknown() => true,
            StaticType::Named(TypeCtor::Option, inner) => match self {
                Self::None => true,
                Self::Object(object) => match object.as_ref() {
                    Object::Some(value) => value.conforms_to_cached(&inner[0], cache),
                    _ => false,
                },
                _ => false,
            },
            StaticType::Named(TypeCtor::List, element) => matches!(
                self,
                Self::Object(object) if matches!(object.as_ref(), Object::List(values)
                    if values.borrow().iter().all(|value| value.conforms_to_cached(&element[0], cache)))
            ),
            StaticType::Named(TypeCtor::Deque, element) => matches!(
                self,
                Self::Object(object) if matches!(object.as_ref(), Object::Deque(values)
                    if values.borrow().iter().all(|value| value.conforms_to_cached(&element[0], cache)))
            ),
            StaticType::Tuple(elements) => matches!(
                self,
                Self::Object(object) if matches!(object.as_ref(), Object::Tuple(values)
                    if values.len() == elements.len()
                        && values.iter().zip(elements).all(|(value, element)| value.conforms_to_cached(element, cache)))
            ),
            StaticType::Named(TypeCtor::Map, pair) => match self {
                Self::Object(object) => match object.as_ref() {
                    Object::Map { entries, default } => {
                        let (key, value) = (&pair[0], &pair[1]);
                        // A missing-key lookup inserts the default, or what
                        // calling it makes, so that has to conform to the
                        // value type as well: a function default's own type
                        // has to say it returns one.
                        let default_conforms = match default {
                            None => true,
                            Some(MapDefault::Value(default)) => {
                                default.conforms_to_cached(value, cache)
                            }
                            Some(MapDefault::Make(function)) => {
                                function.fit(&StaticType::Function {
                                    parameters: Some(Vec::new()),
                                    return_type: Box::new(value.clone()),
                                }) == FunctionFit::Proven
                            }
                        };
                        default_conforms
                            && entries.borrow().iter().all(|(entry_key, entry_value)| {
                                entry_key.conforms_to_cached(key, cache)
                                    && entry_value.conforms_to_cached(value, cache)
                            })
                    }
                    _ => false,
                },
                _ => false,
            },
            StaticType::Named(TypeCtor::MinHeap, element) => matches!(
                self,
                Self::Object(object) if matches!(object.as_ref(), Object::MinHeap(values)
                    if values.borrow().iter().all(|Reverse(OrdValue(value))| value.conforms_to_cached(&element[0], cache)))
            ),
            StaticType::Named(TypeCtor::MaxHeap, element) => matches!(
                self,
                Self::Object(object) if matches!(object.as_ref(), Object::MaxHeap(values)
                    if values.borrow().iter().all(|OrdValue(value)| value.conforms_to_cached(&element[0], cache)))
            ),
            StaticType::Named(TypeCtor::Iterable, element) => {
                let element = &element[0];
                match self {
                    Self::Object(object) => match object.as_ref() {
                        Object::List(values) => values
                            .borrow()
                            .iter()
                            .all(|value| value.conforms_to_cached(element, cache)),
                        Object::Tuple(values) => values
                            .iter()
                            .all(|value| value.conforms_to_cached(element, cache)),
                        Object::Deque(values) => values
                            .borrow()
                            .iter()
                            .all(|value| value.conforms_to_cached(element, cache)),
                        Object::String(_) => StaticType::string().fits(element),
                        Object::Range(_) | Object::RangeFrom(_) => StaticType::int().fits(element),
                        Object::Map { entries, .. } => {
                            entries.borrow().iter().all(|(key, value)| match element {
                                StaticType::Any => true,
                                StaticType::Tuple(elements) if elements.len() == 2 => {
                                    key.conforms_to_cached(&elements[0], cache)
                                        && value.conforms_to_cached(&elements[1], cache)
                                }
                                StaticType::Named(TypeCtor::Iterable, inner) => {
                                    key.conforms_to_cached(&inner[0], cache)
                                        && value.conforms_to_cached(&inner[0], cache)
                                }
                                _ => false,
                            })
                        }
                        Object::MinHeap(values) => {
                            values.borrow().iter().all(|Reverse(OrdValue(value))| {
                                value.conforms_to_cached(element, cache)
                            })
                        }
                        Object::MaxHeap(values) => values
                            .borrow()
                            .iter()
                            .all(|OrdValue(value)| value.conforms_to_cached(element, cache)),
                        _ => false,
                    },
                    _ => false,
                }
            }
            // What a lazy sequence gives can't be known without making it.
            StaticType::Named(TypeCtor::Lazy, element) => {
                matches!(element[0], StaticType::Any)
                    && matches!(self, Self::Object(object) if matches!(object.as_ref(), Object::Lazy(_)))
            }
            // The remaining targets are non-container types (Never, Bool,
            // numerics, String, Function, Struct, Iterator). Container values
            // conform to none of them; answering that without `static_type`
            // keeps recursion bounded by the target's depth, so conformance
            // checks terminate even on self-referential containers.
            _ => match self {
                Self::Object(object)
                    if matches!(
                        object.as_ref(),
                        Object::List(_)
                            | Object::Tuple(_)
                            | Object::Map { .. }
                            | Object::Deque(_)
                            | Object::Some(_)
                    ) =>
                {
                    false
                }
                _ => self.is_a(target),
            },
        };

        if let Some(cache_key) = cache_key {
            cache.insert(cache_key, result);
        }
        result
    }

    /// A cursor over this value's elements, or `None` if it isn't something
    /// a `for` loop iterates over: the elements of a list, tuple or deque,
    /// a string's characters, a map's `(key, value)` tuples, a heap's
    /// elements in the order it gives them, a range's `Int`s, or what an
    /// iterator gives. See [`ValueIter`].
    pub fn iter(&self) -> Option<ValueIter> {
        ValueIter::new(self)
    }

    pub fn function_prototype(&self) -> Option<&Rc<CompiledFunction>> {
        let Self::Object(obj) = self else { return None };
        obj.function_prototype()
    }

    /// Clone the payload of a Number value.
    pub fn to_number(&self) -> Option<AdvancedNumber> {
        self.as_number().cloned()
    }

    pub fn as_number(&self) -> Option<&AdvancedNumber> {
        self.numeric_ref().and_then(NumericRef::as_number)
    }

    pub fn numeric_ref(&self) -> Option<NumericRef<'_>> {
        match self {
            Self::Int(value) => Some(NumericRef::Int(*value)),
            Self::Float(value) => Some(NumericRef::Float(*value)),
            Self::Number(value) => Some(NumericRef::Number(value.as_ref())),
            Self::Bool(_) | Self::None | Self::Object(_) | Self::Cell(_) => None,
        }
    }
}

impl Object {
    pub fn list(values: Vec<Value>) -> Self {
        Self::List(RefCell::new(values))
    }

    pub fn map(entries: HashMap<Value, Value>, default: Option<MapDefault>) -> Self {
        Self::Map {
            entries: RefCell::new(entries),
            default,
        }
    }

    /// A copy of this container, a `target`, with containers of its own
    /// inside, for [`Value::unshare`]. A tuple or `Some` is copied only to
    /// rebuild it around a copy of what it holds: `None` for `(1, None)`,
    /// which holds nothing to copy, and for a container `target` doesn't
    /// name.
    fn unshared_copy(&self, target: &StaticType, copies: &mut UnsharedCopies) -> Option<Self> {
        let only_around_a_copy = match (target, self) {
            (StaticType::Named(TypeCtor::List, _), Self::List(_))
            | (StaticType::Named(TypeCtor::Deque, _), Self::Deque(_))
            | (StaticType::Named(TypeCtor::MinHeap, _), Self::MinHeap(_))
            | (StaticType::Named(TypeCtor::MaxHeap, _), Self::MaxHeap(_))
            | (StaticType::Named(TypeCtor::Map, _), Self::Map { .. }) => false,
            (StaticType::Tuple(_), Self::Tuple(_))
            | (StaticType::Named(TypeCtor::Option, _), Self::Some(_)) => true,
            _ => return None,
        };
        let mut copy = self.clone();
        let replaced = copy.unshare_contents(target, copies);
        (replaced || !only_around_a_copy).then_some(copy)
    }

    /// Gives what this container, a `target`, holds containers of its own,
    /// in place, as [`Value::unshare`] does. Whether it replaced any of
    /// them.
    fn unshare_contents(&mut self, target: &StaticType, copies: &mut UnsharedCopies) -> bool {
        match (target, self) {
            (StaticType::Named(TypeCtor::List, element), Self::List(values)) => {
                unshare_all(values.get_mut(), &element[0], copies)
            }
            (StaticType::Named(TypeCtor::Deque, element), Self::Deque(values)) => {
                unshare_all(values.get_mut(), &element[0], copies)
            }
            (StaticType::Named(TypeCtor::MinHeap, element), Self::MinHeap(heap))
                if element[0].holds_a_mutable_container() =>
            {
                // A copy is equal to what it copies, so the order holds.
                let mut values = std::mem::take(heap.get_mut()).into_vec();
                let replaced = unshare_all(
                    values.iter_mut().map(|Reverse(OrdValue(value))| value),
                    &element[0],
                    copies,
                );
                *heap.get_mut() = BinaryHeap::from(values);
                replaced
            }
            (StaticType::Named(TypeCtor::MaxHeap, element), Self::MaxHeap(heap))
                if element[0].holds_a_mutable_container() =>
            {
                let mut values = std::mem::take(heap.get_mut()).into_vec();
                let replaced = unshare_all(
                    values.iter_mut().map(|OrdValue(value)| value),
                    &element[0],
                    copies,
                );
                *heap.get_mut() = BinaryHeap::from(values);
                replaced
            }
            (StaticType::Named(TypeCtor::Map, pair), Self::Map { entries, default }) => {
                let (key, value) = (&pair[0], &pair[1]);
                let entries = entries.get_mut();
                let mut replaced = match default {
                    Some(MapDefault::Value(default)) => default.unshare_with(value, copies),
                    Some(MapDefault::Make(_)) | None => false,
                };
                if key.holds_a_mutable_container() {
                    // A key can't be changed in place, but a copy of one
                    // hashes as it did, so the map is made again.
                    *entries = std::mem::take(entries)
                        .into_iter()
                        .map(|(mut entry_key, mut entry_value)| {
                            replaced |= entry_key.unshare_with(key, copies);
                            replaced |= entry_value.unshare_with(value, copies);
                            (entry_key, entry_value)
                        })
                        .collect();
                    replaced
                } else {
                    unshare_all(entries.values_mut(), value, copies) | replaced
                }
            }
            (StaticType::Tuple(elements), Self::Tuple(values)) => elements
                .iter()
                .zip(values)
                .fold(false, |replaced, (element, value)| {
                    value.unshare_with(element, copies) | replaced
                }),
            (StaticType::Named(TypeCtor::Option, inner), Self::Some(value)) => {
                value.unshare_with(&inner[0], copies)
            }
            _ => false,
        }
    }

    /// The copy of `object` in a [`Value::deep_copy`], made the first time
    /// it's reached. A mutable container is in `copies` before its contents
    /// are copied, so the contents can lead back to it.
    fn deep_copy(object: &Rc<Self>, copies: &mut DeepCopies) -> Rc<Self> {
        let key = Rc::as_ptr(object);
        if let Some(copy) = copies.get(&key) {
            return Rc::clone(copy);
        }
        let copy = match object.as_ref() {
            Self::List(values) => {
                let copy = Rc::new(Self::list(Vec::new()));
                copies.insert(key, Rc::clone(&copy));
                let values = deep_copy_all(values.borrow().iter(), copies);
                if let Self::List(target) = copy.as_ref() {
                    *target.borrow_mut() = values;
                }
                copy
            }
            Self::Deque(values) => {
                let copy = Rc::new(Self::Deque(RefCell::default()));
                copies.insert(key, Rc::clone(&copy));
                let values = deep_copy_all(values.borrow().iter(), copies);
                if let Self::Deque(target) = copy.as_ref() {
                    *target.borrow_mut() = values;
                }
                copy
            }
            Self::MinHeap(values) => {
                let copy = Rc::new(Self::MinHeap(RefCell::default()));
                copies.insert(key, Rc::clone(&copy));
                let values = values
                    .borrow()
                    .iter()
                    .map(|Reverse(OrdValue(value))| Reverse(OrdValue(value.deep_copy_with(copies))))
                    .collect();
                if let Self::MinHeap(target) = copy.as_ref() {
                    *target.borrow_mut() = values;
                }
                copy
            }
            Self::MaxHeap(values) => {
                let copy = Rc::new(Self::MaxHeap(RefCell::default()));
                copies.insert(key, Rc::clone(&copy));
                let values = values
                    .borrow()
                    .iter()
                    .map(|OrdValue(value)| OrdValue(value.deep_copy_with(copies)))
                    .collect();
                if let Self::MaxHeap(target) = copy.as_ref() {
                    *target.borrow_mut() = values;
                }
                copy
            }
            Self::Struct { info, fields } => {
                let copy = Rc::new(Self::Struct {
                    info: Rc::clone(info),
                    fields: RefCell::default(),
                });
                copies.insert(key, Rc::clone(&copy));
                let values = deep_copy_all(fields.borrow().iter(), copies);
                if let Self::Struct { fields, .. } = copy.as_ref() {
                    *fields.borrow_mut() = values;
                }
                copy
            }
            // The default can't change, so it's copied before the map. If it
            // leads back to the map, the map was copied along the way.
            Self::Map { entries, default } => {
                let default = default.as_ref().map(|default| match default {
                    MapDefault::Value(value) => MapDefault::Value(value.deep_copy_with(copies)),
                    MapDefault::Make(function) => MapDefault::Make(Rc::clone(function)),
                });
                if let Some(copy) = copies.get(&key) {
                    return Rc::clone(copy);
                }
                let copy = Rc::new(Self::map(HashMap::default(), default));
                copies.insert(key, Rc::clone(&copy));
                let pairs = entries
                    .borrow()
                    .iter()
                    .map(|(k, v)| (k.deep_copy_with(copies), v.deep_copy_with(copies)))
                    .collect();
                if let Self::Map { entries, .. } = copy.as_ref() {
                    *entries.borrow_mut() = pairs;
                }
                copy
            }
            // These can't hold themselves except through a mutable container,
            // which is in `copies` by the time it's reached again.
            Self::Some(value) => Rc::new(Self::Some(value.deep_copy_with(copies))),
            Self::Tuple(values) => Rc::new(Self::Tuple(deep_copy_all(values.iter(), copies))),
            Self::String(string) => Rc::new(Self::String(VmString::new(string.borrow().clone()))),
            Self::Lazy(lazy) => Rc::new(Self::Lazy(
                lazy.deep_copy_source(|source| source.deep_copy_with(copies)),
            )),
            // A function, range or opaque value is shared: none can change.
            // A lazy cursor is never a program's value.
            Self::Function(_)
            | Self::Range(_)
            | Self::RangeFrom(_)
            | Self::Opaque(_)
            | Self::Cursor(_)
            | Self::LazyCursor(_) => Rc::clone(object),
        };
        copies.insert(key, Rc::clone(&copy));
        copy
    }

    /// Returns the best static type descriptor for this runtime value.
    ///
    /// `[1, 2]` reports `[Int]` and `%{"a": 1}` reports `%{String: Int}`:
    /// lists and deques join their element types, the type they share or else
    /// `Any`, while maps do so separately for keys and values. Tuples preserve each position's
    /// type, and `Some` wraps the type of its inner value. Empty lists, deques, and
    /// maps report `Any` for the types they cannot infer.
    ///
    /// Heaps and lazy sequences always report `Any` elements: a heap's
    /// elements aren't looked at, and a lazy sequence's aren't made.
    pub fn static_type(&self) -> StaticType {
        let mut budget = usize::MAX;
        self.static_type_with_budget(usize::MAX, &mut budget)
    }

    fn static_type_with_budget(&self, depth: usize, budget: &mut usize) -> StaticType {
        match self {
            Self::Some(inner) => {
                if depth == 0 {
                    return StaticType::option(StaticType::Any);
                }
                StaticType::option(inner.static_type_with_budget(depth - 1, budget))
            }
            Self::String(_) => StaticType::string(),
            Self::List(elements) => {
                if depth == 0 {
                    return StaticType::list(StaticType::Any);
                }
                let elements = elements.borrow();
                let elem_type = bounded_element_type(elements.iter(), depth - 1, budget);
                StaticType::list(elem_type)
            }
            Self::Tuple(elements) => {
                if depth == 0 {
                    if elements.len() > *budget {
                        return StaticType::Any;
                    }
                    *budget -= elements.len();
                    return StaticType::Tuple(vec![StaticType::Any; elements.len()]);
                }
                if elements.len() > *budget {
                    return StaticType::Any;
                }
                let mut types = Vec::with_capacity(elements.len());
                for element in elements {
                    if *budget == 0 {
                        return StaticType::Any;
                    }
                    types.push(element.static_type_with_budget(depth - 1, budget));
                }
                StaticType::Tuple(types)
            }
            Self::Map { entries, .. } => {
                if depth == 0 {
                    return StaticType::map(StaticType::Any, StaticType::Any);
                }
                let entries = entries.borrow();
                let mut key_type: Option<StaticType> = None;
                let mut value_type: Option<StaticType> = None;
                for (key, value) in entries.iter() {
                    if *budget == 0 {
                        return StaticType::map(StaticType::Any, StaticType::Any);
                    }
                    let found_key = key.static_type_with_budget(depth - 1, budget);
                    if *budget == 0 {
                        return StaticType::map(StaticType::Any, StaticType::Any);
                    }
                    let found_value = value.static_type_with_budget(depth - 1, budget);
                    key_type = Some(match key_type {
                        Some(previous) => previous.join(&found_key),
                        None => found_key,
                    });
                    value_type = Some(match value_type {
                        Some(previous) => previous.join(&found_value),
                        None => found_value,
                    });
                }
                StaticType::map(
                    key_type.unwrap_or(StaticType::Any),
                    value_type.unwrap_or(StaticType::Any),
                )
            }
            Self::Function(f) => f.static_type(),
            Self::Lazy(_) => StaticType::lazy(StaticType::Any),
            // A cursor is never a program's value.
            Self::Cursor(_) | Self::LazyCursor(_) => StaticType::Any,
            Self::Range(_) => StaticType::range(),
            Self::RangeFrom(_) => StaticType::range_from(),
            Self::Deque(elements) => {
                if depth == 0 {
                    return StaticType::deque(StaticType::Any);
                }
                let elements = elements.borrow();
                let elem_type = bounded_element_type(elements.iter(), depth - 1, budget);
                StaticType::deque(elem_type)
            }
            Self::MinHeap(_) => StaticType::min_heap(StaticType::Any),
            Self::MaxHeap(_) => StaticType::max_heap(StaticType::Any),
            Self::Struct { info, .. } => info.static_type(),
            Self::Opaque(value) => StaticType::opaque(value.opaque_type()),
        }
    }

    pub fn function_prototype(&self) -> Option<&Rc<CompiledFunction>> {
        let Self::Function(f) = self else { return None };
        f.prototype()
    }
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Self::Int(n) => write!(f, "{n}"),
            Self::Float(n) => number::format_float(*n, f),
            Self::Number(n) => write!(f, "{n}"),
            Self::Bool(b) => write!(f, "{b}"),
            Self::None => write!(f, "None"),
            Self::Object(obj) => write!(f, "{obj}"),
            Self::Cell(cell) => write!(f, "{}", cell.borrow()),
        }
    }
}

thread_local! {
    /// The containers being displayed, outermost first, so that one that
    /// holds itself displays as `[...]` there instead of without end.
    static DISPLAYING: RefCell<Vec<*const Object>> = const { RefCell::new(Vec::new()) };
}

impl fmt::Display for Object {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        let this = std::ptr::from_ref(self);
        if DISPLAYING.with_borrow(|displaying| displaying.contains(&this)) {
            return f.write_str(match self {
                Self::List(_) => "[...]",
                Self::Tuple(_) => "(...)",
                Self::Map { .. } => "%{...}",
                Self::Some(_) => "Some(...)",
                _ => "{...}",
            });
        }
        DISPLAYING.with_borrow_mut(|displaying| displaying.push(this));
        let result = display_contents(self, f);
        DISPLAYING.with_borrow_mut(|displaying| displaying.pop());
        result
    }
}

/// What [`Object`]'s `Display` shows of `object`, which isn't one it's
/// displaying already.
fn display_contents(object: &Object, f: &mut Formatter<'_>) -> fmt::Result {
    match object {
        Object::Opaque(value) => value.fmt(f),
        Object::Some(v) => write!(f, "Some({v:?})"),
        // Strings display without quotes at the top level.
        Object::String(s) => write!(f, "{}", s.borrow()),
        Object::List(vs) => {
            let vs = vs.borrow();
            write!(f, "[")?;
            for (i, v) in vs.iter().enumerate() {
                // Use Debug (repr) for elements so strings appear quoted inside lists.
                write!(f, "{v:?}")?;
                if i + 1 < vs.len() {
                    write!(f, ",")?;
                }
            }
            write!(f, "]")
        }
        // Empty tuple is the unit value, which prints as nothing on its
        // own; inside another value it shows as `()`.
        Object::Tuple(vs) if vs.is_empty() => Ok(()),
        Object::Tuple(vs) => {
            write!(f, "(")?;
            for (i, v) in vs.iter().enumerate() {
                write!(f, "{v:?}")?;
                if i + 1 < vs.len() {
                    write!(f, ",")?;
                }
            }
            // `(1,)` is a tuple, `(1)` is just 1.
            if vs.len() == 1 {
                write!(f, ",")?;
            }
            write!(f, ")")
        }
        Object::Map { entries, .. } => {
            write!(f, "%{{")?;
            let entries = entries.borrow();
            // A set is a map whose values are all `()`: `%{1,2}`.
            let is_set = entries.values().all(Value::is_unit);
            for (i, (k, v)) in entries.iter().enumerate() {
                if is_set {
                    write!(f, "{k:?}")?;
                } else {
                    write!(f, "{k:?}: {v:?}")?;
                }
                if i + 1 < entries.len() {
                    write!(f, ",")?;
                }
            }
            write!(f, "}}")
        }
        Object::Function(func) => write!(f, "{func}"),
        Object::Lazy(lazy) => write!(f, "{lazy}"),
        Object::LazyCursor(_) => write!(f, "<lazy cursor>"),
        Object::Cursor(_) => write!(f, "<cursor>"),
        Object::Range(range) => write!(f, "{range}"),
        Object::RangeFrom(range) => write!(f, "{range}"),
        Object::Deque(d) => write!(f, "Deque(len={})", d.borrow().len()),
        Object::MinHeap(h) => write!(f, "MinHeap(len={})", h.borrow().len()),
        Object::MaxHeap(h) => write!(f, "MaxHeap(len={})", h.borrow().len()),
        Object::Struct { info, fields } => {
            let length = info.fields.len();
            write!(f, "{} {{", info.name)?;
            for (i, ((field, _type), v)) in
                info.fields.iter().zip(fields.borrow().iter()).enumerate()
            {
                write!(f, "{field}: {v:?}")?;
                if i + 1 < length {
                    write!(f, ", ")?;
                }
            }
            write!(f, "}}")
        }
    }
}

impl fmt::Debug for Value {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        match self {
            // Strings in repr/debug context are quoted.
            Self::Object(obj) if matches!(obj.as_ref(), Object::String(_)) => {
                write!(f, "{obj:?}")
            }
            // Unit displays as nothing on its own, but as an element it has
            // to show: `[()]`, not `[]`.
            _ if self.is_unit() => write!(f, "()"),
            // Everything else uses Display.
            _ => write!(f, "{self}"),
        }
    }
}

impl fmt::Debug for Object {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        match self {
            Self::Some(v) => f.debug_tuple("Some").field(v).finish(),
            // Strings in debug/repr context are shown quoted.
            Self::String(s) => write!(f, "\"{}\"", s.borrow()),
            Self::List(vs) => f.debug_tuple("List").field(&vs.borrow()).finish(),
            Self::Tuple(vs) => f.debug_tuple("Tuple").field(vs).finish(),
            Self::Map { entries, default } => f
                .debug_struct("Map")
                .field("entries", &*entries.borrow())
                .field("default", default)
                .finish(),
            Self::Function(func) => write!(f, "{func:?}"),
            Self::Lazy(lazy) => write!(f, "{lazy}"),
            Self::LazyCursor(_) => write!(f, "<lazy cursor>"),
            Self::Cursor(_) => write!(f, "<cursor>"),
            Self::Range(range) => write!(f, "{range}"),
            Self::RangeFrom(range) => write!(f, "{range}"),
            Self::Deque(d) => write!(f, "Deque(len={})", d.borrow().len()),
            Self::MinHeap(h) => write!(f, "MinHeap(len={})", h.borrow().len()),
            Self::MaxHeap(h) => write!(f, "MaxHeap(len={})", h.borrow().len()),
            Self::Opaque(value) => value.fmt(f),
            Self::Struct { info, fields } => {
                let values = fields.borrow();
                let mut s = f.debug_struct(&info.name);
                for ((name, _), value) in info.fields.iter().zip(values.iter()) {
                    s.field(name, value);
                }
                s.finish()
            }
        }
    }
}

impl PartialOrd for Value {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        if let (Some(left), Some(right)) = (self.numeric_ref(), other.numeric_ref()) {
            return Some(left.compare(right));
        }

        match (self, other) {
            (Self::Bool(a), Self::Bool(b)) => a.partial_cmp(b),
            (Self::Object(a), Self::Object(b)) => a.partial_cmp(b),
            _ => None,
        }
    }
}

impl PartialOrd for Object {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        match (self, other) {
            (Self::String(a), Self::String(b)) => a.borrow().partial_cmp(&*b.borrow()),
            (Self::List(a), Self::List(b)) => a.borrow().partial_cmp(&*b.borrow()),
            (Self::Tuple(a), Self::Tuple(b)) => a.partial_cmp(b),
            _ => None,
        }
    }
}

impl Value {
    /// Like `partial_cmp`, but says why two values can't be compared.
    #[inline]
    pub fn try_cmp(&self, other: &Self) -> Result<Ordering, String> {
        self.partial_cmp(other).ok_or_else(|| {
            format!(
                "cannot compare {} and {}",
                self.diagnostic_type(),
                other.diagnostic_type()
            )
        })
    }

    /// Compare a comparator return value to zero, returning the ordering.
    /// Comparators return a number: negative means less, zero means equal, positive means greater.
    /// A comparator's type says it returns an `Int`, a `Float` or a `Number`, so anything else
    /// panics; a NaN or a complex number is an error.
    pub fn cmp_to_zero(&self) -> Result<Ordering, String> {
        match self {
            Self::Int(n) => Ok(n.cmp(&0)),
            Self::Float(f) => f
                .partial_cmp(&0.0)
                .ok_or_else(|| "NaN in comparator result".to_string()),
            Self::Number(number) => match number.as_ref() {
                AdvancedNumber::Int(i) => Ok(i.cmp(&num::BigInt::from(0))),
                AdvancedNumber::Float(f) => f
                    .partial_cmp(&0.0)
                    .ok_or_else(|| "NaN in comparator result".to_string()),
                AdvancedNumber::Rational(r) => Ok(r
                    .as_ref()
                    .cmp(&num::BigRational::from(num::BigInt::from(0)))),
                AdvancedNumber::Complex(_) => {
                    Err("comparator must return a real number, got a complex number".to_string())
                }
            },
            _ => panic!(
                "internal error: a comparator's type says it returns a number, but it returned {}",
                self.static_type()
            ),
        }
    }
}

impl Clone for Value {
    fn clone(&self) -> Self {
        match self {
            Self::Int(n) => Self::Int(*n),
            Self::Float(f) => Self::Float(*f),
            Self::Number(n) => Self::Number(Rc::clone(n)),
            Self::Bool(b) => Self::Bool(*b),
            Self::None => Self::None,
            Self::Object(o) => Self::Object(Rc::clone(o)),
            Self::Cell(c) => Self::Cell(Rc::clone(c)),
        }
    }

    /// Writes the clone of `source` straight to `self`, a variant at a
    /// time. `*self = source.clone()` makes the clone first and then copies
    /// it whole, and that copy reads what the clone wrote in smaller
    /// pieces, which the processor can't forward from its stores.
    #[inline(always)]
    fn clone_from(&mut self, source: &Self) {
        match source {
            Self::Int(n) => *self = Self::Int(*n),
            Self::Float(f) => *self = Self::Float(*f),
            Self::Number(n) => *self = Self::Number(Rc::clone(n)),
            Self::Bool(b) => *self = Self::Bool(*b),
            Self::None => *self = Self::None,
            Self::Object(o) => *self = Self::Object(Rc::clone(o)),
            Self::Cell(c) => *self = Self::Cell(Rc::clone(c)),
        }
    }
}

impl PartialEq for Value {
    fn eq(&self, other: &Self) -> bool {
        if let (Some(left), Some(right)) = (self.numeric_ref(), other.numeric_ref()) {
            return left == right;
        }

        match (self, other) {
            (Self::Bool(a), Self::Bool(b)) => a == b,
            (Self::None, Self::None) => true,
            (Self::Object(a), Self::Object(b)) => a == b,
            _ => false,
        }
    }
}

impl Eq for Value {}

impl Hash for Value {
    fn hash<H: Hasher>(&self, state: &mut H) {
        // A number starts with its own tag, 0 to 2, which none of the tags
        // below shares, so it needs no tag of its own here: one write less
        // for each number a map or a memo cache hashes.
        if let Some(number) = self.numeric_ref() {
            number.hash(state);
            return;
        }

        match self {
            Self::Bool(true) => state.write_u8(3),
            Self::Bool(false) => state.write_u8(4),
            Self::None => state.write_u8(5),
            Self::Object(o) => {
                state.write_u8(6);
                o.hash(state);
            }
            Self::Cell(_) => unreachable!("a cell is never hashed"),
            Self::Int(_) | Self::Float(_) | Self::Number(_) => unreachable!("handled above"),
        }
    }
}

impl PartialEq for Object {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Some(a), Self::Some(b)) => a == b,
            (Self::String(a), Self::String(b)) => a.borrow().eq(&*b.borrow()),
            (Self::List(a), Self::List(b)) => a.borrow().eq(&*b.borrow()),
            (Self::Tuple(a), Self::Tuple(b)) => a == b,
            (
                Self::Map {
                    entries: a_entries, ..
                },
                Self::Map {
                    entries: b_entries, ..
                },
            ) => a_entries.borrow().eq(&*b_entries.borrow()),
            (Self::Function(a), Self::Function(b)) => {
                // Compare function values by identity (pointer equality)
                match (a.unchecked(), b.unchecked()) {
                    (Function::Compiled(a), Function::Compiled(b)) => {
                        std::ptr::addr_eq(Rc::as_ptr(a), Rc::as_ptr(b))
                    }
                    (Function::Native(a), Function::Native(b)) => {
                        std::ptr::addr_eq(Rc::as_ptr(a), Rc::as_ptr(b))
                    }
                    (Function::Closure(a), Function::Closure(b)) => {
                        Rc::as_ptr(&a.prototype) == Rc::as_ptr(&b.prototype)
                    }
                    (Function::Memoized { cache: a, .. }, Function::Memoized { cache: b, .. }) => {
                        Rc::ptr_eq(a, b)
                    }
                    _ => false,
                }
            }
            (
                Self::Struct {
                    info: a_info,
                    fields: a_fields,
                },
                Self::Struct {
                    info: b_info,
                    fields: b_fields,
                },
            ) => Rc::ptr_eq(a_info, b_info) && a_fields.borrow().eq(&*b_fields.borrow()),
            // A lazy sequence is equal only to itself, as its elements
            // can't be compared without making them.
            (Self::Lazy(a), Self::Lazy(b)) => std::ptr::eq(a, b),
            (Self::LazyCursor(a), Self::LazyCursor(b)) => Rc::ptr_eq(a, b),
            (Self::Cursor(a), Self::Cursor(b)) => Rc::ptr_eq(a, b),
            (Self::Range(a), Self::Range(b)) => a == b,
            (Self::RangeFrom(a), Self::RangeFrom(b)) => a == b,
            (Self::Deque(a), Self::Deque(b)) => a.borrow().eq(&*b.borrow()),
            // Heaps: pointer identity (no meaningful value equality).
            // The RefCell lives inside the Rc<Object> allocation, so comparing its
            // address is equivalent to comparing the outer Rc pointers.
            (Self::MinHeap(a), Self::MinHeap(b)) => std::ptr::eq(a, b),
            (Self::MaxHeap(a), Self::MaxHeap(b)) => std::ptr::eq(a, b),
            (Self::Opaque(a), Self::Opaque(b)) => a.equals(b.as_ref()),
            _ => false,
        }
    }
}

impl Eq for Object {}

/// A sequence hashes its length first, so that `[[[]]]` and `[[], []]` hash
/// apart.
impl Hash for Object {
    fn hash<H: Hasher>(&self, state: &mut H) {
        match self {
            Self::Some(v) => {
                state.write_u8(1);
                v.hash(state);
            }
            Self::String(s) => {
                state.write_u8(5);
                s.borrow().hash(state);
            }
            Self::List(vs) => {
                state.write_u8(6);
                let vs = vs.borrow();
                state.write_usize(vs.len());
                for v in vs.iter() {
                    v.hash(state);
                }
            }
            Self::Tuple(vs) => {
                state.write_u8(7);
                state.write_usize(vs.len());
                for v in vs {
                    v.hash(state);
                }
            }
            Self::Map { entries, .. } => {
                state.write_u8(8);
                // Order-independent hash: the wrapping sums of the pair
                // hashes and of their squares
                // NOTE: the default value is not part of the identity of the map
                let entries = entries.borrow();
                state.write_usize(entries.len());
                let mut acc = 0u64;
                let mut cube_acc = 0u64;
                for (key, value) in entries.iter() {
                    let mut hasher = quality_hasher();
                    key.hash(&mut hasher);
                    value.hash(&mut hasher);

                    let f = hasher.finish();
                    acc = acc.wrapping_add(f);
                    cube_acc = cube_acc.wrapping_add(f.wrapping_mul(f));
                }
                state.write_u64(acc);
                state.write_u64(cube_acc);
            }
            // A function, iterator or heap is equal only to itself, but hashes by
            // what stays the same from run to run, never its address: a map's
            // order follows its keys' hashes, and the same program prints the
            // same map every time.
            Self::Function(f) => {
                state.write_u8(9);
                hash_function(f, state);
            }
            Self::Cursor(_) => state.write_u8(11),
            Self::Lazy(_) => state.write_u8(18),
            Self::LazyCursor(_) => state.write_u8(19),
            Self::Deque(d) => {
                state.write_u8(12);
                let d = d.borrow();
                state.write_usize(d.len());
                for v in d.iter() {
                    v.hash(state);
                }
            }
            Self::MinHeap(_) => state.write_u8(13),
            Self::MaxHeap(_) => state.write_u8(14),
            Self::Range(range) => {
                state.write_u8(16);
                range.hash(state);
            }
            Self::RangeFrom(range) => {
                state.write_u8(17);
                range.hash(state);
            }
            Self::Opaque(value) => {
                state.write_u8(20);
                value.hash(state);
            }
            Self::Struct { info, fields } => {
                state.write_u8(15);
                info.id.hash(state);
                for v in fields.borrow().iter() {
                    v.hash(state);
                }
            }
        }
    }
}

/// Hashes `function` by what stays the same from run to run: its name and
/// where its code is, never its address.
fn hash_function<H: Hasher>(function: &Function, state: &mut H) {
    match function.unchecked() {
        Function::Compiled(function) => {
            state.write_u8(1);
            function.hash_stable(state);
        }
        Function::Native(native) => {
            state.write_u8(2);
            native.name.hash(state);
        }
        Function::Closure(closure) => {
            state.write_u8(3);
            closure.prototype.hash_stable(state);
        }
        Function::Memoized { function, .. } => {
            state.write_u8(4);
            hash_function(function, state);
        }
        Function::Checked { .. } => unreachable!("`unchecked` strips the checks"),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::hash_map::hasher;

    fn value_hash(value: &Value) -> u64 {
        let mut hasher = hasher();
        value.hash(&mut hasher);
        hasher.finish()
    }

    #[test]
    fn numeric_ref_reports_its_mode_and_converts_checked() {
        let integer = Value::Int(42);
        let float = Value::Float(42.75);
        let rational = Value::number(AdvancedNumber::rational(num::BigRational::new(
            7.into(),
            2.into(),
        )));
        let complex = Value::complex(num::Complex::new(1.0, 2.0));

        assert_eq!(integer.numeric_ref().unwrap().mode(), NumericMode::Int);
        assert_eq!(float.numeric_ref().unwrap().mode(), NumericMode::Float);
        assert_eq!(rational.numeric_ref().unwrap().mode(), NumericMode::Number);
        assert_eq!(float.numeric_ref().unwrap().to_i64_truncating(), Some(42));
        assert_eq!(rational.numeric_ref().unwrap().to_i64_truncating(), Some(3));
        assert_eq!(rational.numeric_ref().unwrap().to_f64(), Some(3.5));
        assert_eq!(complex.numeric_ref().unwrap().to_f64(), None);
        assert!(Value::Bool(true).numeric_ref().is_none());
    }

    #[test]
    fn equal_numbers_hash_alike_in_every_representation() {
        let values = [
            Value::Int(1),
            Value::Float(1.0),
            Value::number(AdvancedNumber::Int(1.into())),
            Value::number(AdvancedNumber::Float(1.0)),
            // the constructor collapses this to an integer rather than
            // leaving a whole fraction in the rational variant
            Value::number(AdvancedNumber::rational(num::BigRational::from_integer(
                1.into(),
            ))),
            Value::complex(num::Complex::new(1.0, 0.0)),
        ];

        for left in &values {
            for right in &values {
                assert_eq!(left, right);
                assert_eq!(left.partial_cmp(right), Some(Ordering::Equal));
                assert_eq!(value_hash(left), value_hash(right));
            }
        }
    }

    #[test]
    fn conformance_memoizes_aliased_containers() {
        let list = Rc::new(Object::List(RefCell::new(Vec::new())));
        let value = Value::Object(Rc::clone(&list));
        let Object::List(elements) = list.as_ref() else {
            unreachable!();
        };
        elements
            .borrow_mut()
            .extend(std::iter::repeat_n(value.clone(), 100));

        let target = StaticType::list(StaticType::list(StaticType::list(StaticType::Any)));
        let mut cache = ConformanceCache::default();

        assert!(value.conforms_to_cached(&target, &mut cache));
        // One entry per list level; the `Any` inside needs no looking into.
        assert_eq!(cache.len(), 3);

        // Break the reference cycle so the test does not leak its allocations.
        elements.borrow_mut().clear();
    }

    /// Whether `a` and `b` are the same container, not two equal ones.
    fn same(a: &Value, b: &Value) -> bool {
        match (a, b) {
            (Value::Object(a), Value::Object(b)) => Rc::ptr_eq(a, b),
            _ => panic!("expected two containers"),
        }
    }

    /// The elements of the list or tuple `value`.
    fn elements(value: &Value) -> Vec<Value> {
        match value {
            Value::Object(object) => match object.as_ref() {
                Object::List(values) => values.borrow().clone(),
                Object::Tuple(values) => values.clone(),
                Object::Some(value) => vec![value.clone()],
                _ => panic!("expected a list, tuple or option"),
            },
            _ => panic!("expected a list, tuple or option"),
        }
    }

    fn list_of(element: StaticType) -> StaticType {
        StaticType::list(element)
    }

    fn cast(value: Value, target: &StaticType) -> Value {
        value
            .converted_to(target)
            .unwrap_or_else(|_| panic!("expected a {target}"))
    }

    /// Where the container `value` is.
    fn address(value: &Value) -> *const Object {
        match value {
            Value::Object(object) => Rc::as_ptr(object),
            _ => panic!("expected a container"),
        }
    }

    #[test]
    fn a_cast_keeps_a_list_nothing_else_holds() {
        let fresh = Value::list(vec![Value::Int(1)]);
        let before = address(&fresh);
        let cast = cast(fresh, &list_of(StaticType::int()));
        assert_eq!(address(&cast), before);
    }

    #[test]
    fn a_cast_keeps_a_new_list_and_copies_a_held_list_in_it() {
        let held = Value::list(vec![Value::Int(1)]);
        let outer = Value::list(vec![held.clone(), Value::list(Vec::new())]);
        let before = address(&outer);
        let fresh = address(&elements(&outer)[1]);
        let cast = cast(outer, &list_of(list_of(StaticType::int())));
        assert_eq!(address(&cast), before);
        assert!(!same(&elements(&cast)[0], &held));
        assert_eq!(address(&elements(&cast)[1]), fresh);
    }

    #[test]
    fn a_cast_copies_only_the_containers_its_type_names() {
        let inner = Value::list(vec![Value::Int(1)]);
        let held = Value::list(vec![inner.clone()]);
        let cast = cast(held.clone(), &list_of(StaticType::Any));
        assert!(!same(&cast, &held));
        assert!(same(&elements(&cast)[0], &inner));
    }

    #[test]
    fn a_cast_rebuilds_a_shared_tuple_only_around_a_copy() {
        let target = StaticType::Tuple(vec![
            StaticType::int(),
            StaticType::option(list_of(StaticType::int())),
        ]);

        let list = Value::list(vec![Value::Int(2)]);
        let shared = Value::tuple(vec![Value::Int(1), Value::option(Some(list.clone()))]);
        drop(list);
        let cast_value = cast(shared.clone(), &target);
        assert!(!same(&cast_value, &shared));
        let option = elements(&cast_value)[1].clone();
        let original_option = elements(&shared)[1].clone();
        assert!(!same(&option, &original_option));
        assert!(!same(&elements(&option)[0], &elements(&original_option)[0]));

        let without_a_list = Value::tuple(vec![Value::Int(1), Value::None]);
        let cast_value = cast(without_a_list.clone(), &target);
        assert!(same(&cast_value, &without_a_list));
    }

    #[test]
    fn a_cast_to_a_type_without_a_container_copies_nothing() {
        let pair = Value::tuple(vec![Value::Int(1), Value::string("a")]);
        let target = StaticType::Tuple(vec![StaticType::int(), StaticType::string()]);
        assert!(same(&cast(pair.clone(), &target), &pair));

        let list = Value::list(vec![Value::Int(1)]);
        assert!(same(&cast(list.clone(), &StaticType::Any), &list));
    }

    #[test]
    fn numbers_of_one_representation_compare_by_value() {
        assert!(Value::int(-1) < Value::int(1));
        assert_eq!(Value::float(-0.0), Value::float(0.0));
        assert_eq!(Value::float(f64::NAN), Value::float(f64::NAN));
        assert!(Value::float(f64::NAN) > Value::float(f64::INFINITY));

        let one = Value::bigint(num::BigInt::from(1));
        let two = Value::bigint(num::BigInt::from(2));
        assert!(one < two);
    }

    #[test]
    fn int_float_comparison_is_exact() {
        let integers = [
            i64::MIN,
            i64::MIN + 1,
            -9_007_199_254_740_993,
            -1,
            0,
            1,
            9_007_199_254_740_993,
            i64::MAX,
        ];
        let floats = [
            f64::NEG_INFINITY,
            i64::MIN as f64,
            -9_007_199_254_740_992.0,
            -1.5,
            -0.0,
            0.5,
            1.0,
            9_007_199_254_740_992.0,
            i64::MAX as f64,
            f64::INFINITY,
            f64::NAN,
        ];

        for integer in integers {
            for float in floats {
                let fast_integer = Value::int(integer);
                let fast_float = Value::float(float);
                let canonical_integer = AdvancedNumber::Int(num::BigInt::from(integer));
                let canonical_float = AdvancedNumber::Float(float);

                assert_eq!(
                    fast_integer.partial_cmp(&fast_float),
                    canonical_integer.partial_cmp(&canonical_float),
                    "ordering differs for {integer} and {float}"
                );
                assert_eq!(
                    fast_integer == fast_float,
                    canonical_integer == canonical_float,
                    "equality differs for {integer} and {float}"
                );
            }
        }
    }
}
