use crate::OpaqueType;
use crate::r#struct::StructId;
use crate::type_constructor::TypeCtor;
use itertools::Itertools;
use std::fmt;

/// A type the analyser hasn't worked out yet. See [`StaticType::Var`].
#[derive(Debug, Clone, Copy, Eq, PartialEq, Hash)]
pub struct TypeVar(pub u32);

#[derive(Debug, Clone, Eq, PartialEq, Hash, Default)]
pub enum StaticType {
    #[default]
    Any,
    /// A type the analyser hasn't worked out yet, such as the element type
    /// of `[]` before anything is stored in it. Only the analyser creates
    /// these, and it replaces every one before handing its results on. Until
    /// then, every method here treats one as `Any`.
    Var(TypeVar),
    /// A type parameter of a generic built-in's signature, such as `T` in
    /// `push<T>([T], T)`. Each call stands for its own type in place of
    /// it, which the analyser works out from the arguments. Every method
    /// here treats one as `Any`.
    Generic(Box<str>),
    /// The type of an expression whose check failed, which was reported.
    /// Nothing built from it is reported again: it fits anything, anything
    /// fits it, and a call it's passed to fails silently. In `[p].map(fn(p)
    /// => p.size).sum()`, only the missing `size` is reported, not `sum` of
    /// a list of what it gave. Only the analyser makes it, and it shows as
    /// `Any`.
    Error,
    /// Bottom type for diverging expressions (`return`, `break`, `continue`).
    /// A value of it fits anywhere, and it joins with any type as that type.
    Never,
    /// The type of what nothing in the program says the type of, as what an
    /// empty `[]`, `%{}` or `None` holds, or the parameter of a function
    /// that's never called: a type no other type is, which has no values. A type parameter or an
    /// `Any` takes it, but a `[Int]` or a `[Any]` isn't a
    /// `[Unknown]`, so which overload `pick([])` means isn't decided by
    /// it. Only the analyser makes it.
    Unknown,
    /// A type written by its name, as `Int` and `Option<Int>` are, or as a
    /// list `[Int]` or a map `%{String: Int}`: its constructor and the type
    /// arguments it's applied to, as many as it takes.
    Named(TypeCtor, Box<[Self]>),
    Function {
        parameters: Option<Vec<Self>>,
        return_type: Box<Self>,
    },
    Tuple(Vec<Self>),
    /// The elements of a tuple spread into a tuple, as `..R` is in
    /// `first<A, ..R>((A, ..R)) -> A`, where `R` is a tuple type: a
    /// `(Int, String, Bool)` is a `(A, ..R)` with `A` an Int and `R` a
    /// `(String, Bool)`. It's only ever an element of a tuple in a built-in's
    /// signature. Once what it spreads is a known tuple, the tuple holding
    /// it has those elements in its place: see [`Self::replace`].
    Spread(Box<Self>),
}

impl StaticType {
    /// `ctor` applied to no type arguments.
    fn plain(ctor: TypeCtor) -> Self {
        Self::Named(ctor, Box::default())
    }

    /// `ctor` applied to the one type argument `argument`.
    fn around(ctor: TypeCtor, argument: Self) -> Self {
        Self::Named(ctor, Box::new([argument]))
    }

    #[must_use]
    pub fn bool() -> Self {
        Self::plain(TypeCtor::Bool)
    }

    #[must_use]
    pub fn number() -> Self {
        Self::plain(TypeCtor::Number)
    }

    #[must_use]
    pub fn float() -> Self {
        Self::plain(TypeCtor::Float)
    }

    #[must_use]
    pub fn int() -> Self {
        Self::plain(TypeCtor::Int)
    }

    #[must_use]
    pub fn string() -> Self {
        Self::plain(TypeCtor::String)
    }

    #[must_use]
    pub fn range() -> Self {
        Self::plain(TypeCtor::Range)
    }

    #[must_use]
    pub fn range_from() -> Self {
        Self::plain(TypeCtor::RangeFrom)
    }

    #[must_use]
    pub fn option(value: Self) -> Self {
        Self::around(TypeCtor::Option, value)
    }

    #[must_use]
    pub fn iterable(element: Self) -> Self {
        Self::around(TypeCtor::Iterable, element)
    }

    /// `[element]`.
    #[must_use]
    pub fn list(element: Self) -> Self {
        Self::around(TypeCtor::List, element)
    }

    #[must_use]
    pub fn lazy(element: Self) -> Self {
        Self::around(TypeCtor::Lazy, element)
    }

    #[must_use]
    pub fn min_heap(element: Self) -> Self {
        Self::around(TypeCtor::MinHeap, element)
    }

    #[must_use]
    pub fn max_heap(element: Self) -> Self {
        Self::around(TypeCtor::MaxHeap, element)
    }

    #[must_use]
    pub fn deque(element: Self) -> Self {
        Self::around(TypeCtor::Deque, element)
    }

    /// `%{key: value}`.
    #[must_use]
    pub fn map(key: Self, value: Self) -> Self {
        Self::Named(TypeCtor::Map, Box::new([key, value]))
    }

    /// The struct `name`, which the registry knows as `id`.
    #[must_use]
    pub fn structure(id: StructId, name: Box<str>) -> Self {
        Self::plain(TypeCtor::Struct { id, name })
    }

    /// The opaque type `opaque`, which a native library declares.
    #[must_use]
    pub fn opaque(opaque: &'static OpaqueType) -> Self {
        Self::plain(TypeCtor::Opaque(opaque))
    }

    /// The type a value of either type has: the type itself when both are
    /// the same, and otherwise `Any`. `Never` has no values, so it joins as
    /// the other type. `[Int]` and `[Float]` join as `Any`, not as
    /// `[Any]`, which neither list is.
    #[must_use]
    pub fn join(&self, other: &Self) -> Self {
        match (self, other) {
            (Self::Never, other) | (other, Self::Never) => other.clone(),
            (Self::Error, _) | (_, Self::Error) => Self::Error,
            _ if self == other => self.clone(),
            _ => Self::Any,
        }
    }

    /// Computes the element type of a tuple when viewed as a sequence: the
    /// type its elements join as.
    fn compute_tuple_element_type(elems: &[Self]) -> Self {
        elems
            .iter()
            .cloned()
            .reduce(|acc, elem| acc.join(&elem))
            .unwrap_or(Self::Any)
    }

    /// Checks if a type is a sequence-like type.
    fn is_sequence(ty: &Self) -> bool {
        match ty {
            Self::Tuple(_) => true,
            Self::Named(ctor, _) => matches!(
                ctor,
                TypeCtor::Iterable
                    | TypeCtor::List
                    | TypeCtor::String
                    | TypeCtor::Map
                    | TypeCtor::Range
                    | TypeCtor::RangeFrom
                    | TypeCtor::MinHeap
                    | TypeCtor::MaxHeap
                    | TypeCtor::Deque
            ),
            _ => false,
        }
    }

    /// Gets the element type when treating a type as a sequence.
    ///
    /// - `[T]`, `Lazy<T>`, etc. → `T`
    /// - `String` → `String`
    /// - `(T1, ..., Tn)` → the join of `T1`, ..., `Tn`
    /// - `%{K: V}` → `(K, V)`
    /// - `%{K}`, a set, which is a `%{K: ()}` → `K`
    pub fn sequence_element_type(&self) -> Option<Self> {
        match self {
            Self::Named(ctor, arguments) => match (ctor, &arguments[..]) {
                (
                    TypeCtor::Iterable
                    | TypeCtor::List
                    | TypeCtor::Lazy
                    | TypeCtor::MinHeap
                    | TypeCtor::MaxHeap
                    | TypeCtor::Deque,
                    [element],
                ) => Some(element.clone()),
                (TypeCtor::String, []) => Some(Self::string()),
                (TypeCtor::Range | TypeCtor::RangeFrom, []) => Some(Self::int()),
                (TypeCtor::Map, [key, _]) if self.is_set() => Some(key.clone()),
                (TypeCtor::Map, [key, value]) => {
                    Some(Self::Tuple(vec![key.clone(), value.clone()]))
                }
                _ => None,
            },
            Self::Tuple(elems) => Some(Self::compute_tuple_element_type(elems)),
            Self::Error => Some(Self::Error),
            unknown if unknown.is_unknown() => Some(Self::Any),
            _ => None,
        }
    }

    /// Whether a value of this type can be passed where `parameter` is
    /// expected as it is, with nothing to check as the program runs. The
    /// two types are the same, except that `parameter` can be `Any`, which
    /// takes anything, and that its type parameters and the parts of it not
    /// known yet stand for any type. Inside a container, an `Option` or a
    /// tuple, `Any` is just another type: a `[Int]` doesn't fit a
    /// `[Any]`, as the list could then get a String. A function that
    /// takes an `Any` fits a function type with any parameter there, and
    /// any function fits one that returns `Any`. A `Iterable<T>` takes any
    /// kind of sequence of what fits `T`.
    pub fn fits(&self, parameter: &Self) -> bool {
        matches!(parameter, Self::Any) || self.matches(parameter, false, true)
    }

    /// How many parts this type has, itself included: `[(Int, String)]`
    /// has four.
    pub fn size(&self) -> usize {
        let parts = std::cell::Cell::new(0);
        self.contains(&|_| {
            parts.set(parts.get() + 1);
            false
        });
        parts.get()
    }

    /// Whether a value of this type might be passed where `parameter` is
    /// expected, once what isn't known about it is: as [`Self::fits`],
    /// except that the parts of this type not known yet stand for any type
    /// too. `Any` is not one of them: it goes only where `Any` is taken,
    /// and takes a cast to go anywhere else.
    pub fn may_fit(&self, parameter: &Self) -> bool {
        matches!(parameter, Self::Any) || self.matches(parameter, true, true)
    }

    /// Whether this type is `parameter`, where what [`Self::fits`] and
    /// [`Self::may_fit`] let stand for any type does, and the variables of
    /// this type too if `unknowns_match`. Where `loose`, a function that
    /// takes an `Any` fits a function type with any parameter there, and any
    /// function one that returns `Any`. That holds for a value and what a
    /// function returns, not inside a container, which could be given the
    /// other function, or a parameter, which flips which side takes what: a
    /// `fn(fn(Any) -> Int) -> Int` may pass a String to its callback, so it
    /// isn't a `fn(fn(Int) -> Int) -> Int`.
    fn matches(&self, parameter: &Self, unknowns_match: bool, loose: bool) -> bool {
        let wildcard = |typ: &Self| matches!(typ, Self::Var(_) | Self::Generic(_));
        if wildcard(parameter)
            || (unknowns_match && wildcard(self))
            || self.is_error()
            || parameter.is_error()
        {
            return true;
        }
        let matches = |a: &Self, p: &Self| a.matches(p, unknowns_match, false);
        match (self, parameter) {
            (Self::Never, _) => true,
            (argument, Self::Named(TypeCtor::Iterable, p)) if Self::is_sequence(argument) => {
                let element = argument
                    .sequence_element_type()
                    .expect("a sequence has elements");
                element.fits(&p[0]) || matches(&element, &p[0])
            }
            (Self::Named(a_ctor, a), Self::Named(p_ctor, p)) if a_ctor == p_ctor => {
                a.iter().zip(p).all(|(a, p)| matches(a, p))
            }
            (Self::Tuple(a), Self::Tuple(p)) => match Self::split_spread(p) {
                // What's spread is a type parameter, which any elements are.
                Some((prefix, _, suffix)) => {
                    a.len() >= prefix.len() + suffix.len()
                        && a.iter().zip(prefix).all(|(a, p)| matches(a, p))
                        && a.iter()
                            .rev()
                            .zip(suffix.iter().rev())
                            .all(|(a, p)| matches(a, p))
                }
                None => a.len() == p.len() && a.iter().zip(p).all(|(a, p)| matches(a, p)),
            },
            (
                Self::Function {
                    parameters: a,
                    return_type: ar,
                },
                Self::Function {
                    parameters: p,
                    return_type: pr,
                },
            ) => {
                let parameters = match (a, p) {
                    // A function value whose parameters aren't known fits
                    // a function type that says nothing about them either.
                    (_, None) => true,
                    // A function that takes anything, as `print` does,
                    // takes what any function type passes, as one that
                    // takes `Any` does.
                    (None, Some(_)) => loose || unknowns_match,
                    (Some(a), Some(p)) => {
                        a.len() == p.len()
                            && a.iter()
                                .zip(p)
                                .all(|(a, p)| (loose && matches!(a, Self::Any)) || matches(a, p))
                    }
                };
                parameters
                    && ((loose && matches!(pr.as_ref(), Self::Any))
                        || ar.matches(pr, unknowns_match, loose))
            }
            _ => self == parameter,
        }
    }

    /// Whether this type stands for every type: `Any`, a type variable, a
    /// type parameter or a failed check's type, which are all `Any` to the
    /// methods here.
    pub fn is_unknown(&self) -> bool {
        matches!(
            self,
            Self::Any | Self::Var(_) | Self::Generic(_) | Self::Error
        )
    }

    /// Whether this is the type of an expression whose check failed.
    pub fn is_error(&self) -> bool {
        matches!(self, Self::Error)
    }

    /// Whether a failed check's type is part of this type: `[Error]`
    /// is the type of a list holding a value whose check failed.
    pub fn has_errors(&self) -> bool {
        self.contains(&Self::is_error)
    }

    /// This type with each part that `replace` gives a type for replaced by
    /// that type, looking at the outer parts first: `[?0]` becomes
    /// `[Int]` when `replace` maps `?0` to `Int`.
    #[must_use]
    pub fn replace(&self, replace: &impl Fn(&Self) -> Option<Self>) -> Self {
        if let Some(replaced) = replace(self) {
            return replaced;
        }
        let map = |typ: &Self| Box::new(typ.replace(replace));
        match self {
            Self::Function {
                parameters,
                return_type,
            } => Self::Function {
                parameters: parameters
                    .as_ref()
                    .map(|parameters| parameters.iter().map(|p| p.replace(replace)).collect()),
                return_type: map(return_type),
            },
            Self::Named(ctor, arguments) => Self::Named(
                ctor.clone(),
                arguments.iter().map(|a| a.replace(replace)).collect(),
            ),
            Self::Tuple(elements) => Self::Tuple(
                elements
                    .iter()
                    .flat_map(|element| match element.replace(replace) {
                        // A tuple spread into a tuple is its elements there.
                        Self::Spread(spread) => match *spread {
                            Self::Tuple(spread) => spread,
                            other => vec![Self::Spread(Box::new(other))],
                        },
                        element => vec![element],
                    })
                    .collect(),
            ),
            Self::Spread(t) => Self::Spread(map(t)),
            Self::Any
            | Self::Var(_)
            | Self::Generic(_)
            | Self::Error
            | Self::Never
            | Self::Unknown => self.clone(),
        }
    }

    /// Whether this type or any of its parts satisfies `test`.
    pub fn contains(&self, test: &impl Fn(&Self) -> bool) -> bool {
        if test(self) {
            return true;
        }
        match self {
            Self::Function {
                parameters,
                return_type,
            } => {
                parameters
                    .iter()
                    .flatten()
                    .any(|parameter| parameter.contains(test))
                    || return_type.contains(test)
            }
            Self::Spread(t) => t.contains(test),
            Self::Named(_, elements) => elements.iter().any(|e| e.contains(test)),
            Self::Tuple(elements) => elements.iter().any(|e| e.contains(test)),
            Self::Any
            | Self::Var(_)
            | Self::Generic(_)
            | Self::Error
            | Self::Never
            | Self::Unknown => false,
        }
    }

    /// The type parameters in this type, each once, outermost first: `T`
    /// and `U` in `fn(T) -> [U]`.
    pub fn type_parameters(&self) -> Vec<Box<str>> {
        let names = std::cell::RefCell::new(Vec::<Box<str>>::new());
        self.contains(&|part| {
            if let Self::Generic(name) = part
                && !names.borrow().contains(name)
            {
                names.borrow_mut().push(name.clone());
            }
            false
        });
        names.into_inner()
    }

    /// The type parameters in this type as a signature declares them, in
    /// the order of [`Self::type_parameters`], one spread into a tuple as
    /// `..R`: `["A", "..R"]` for `fn((A, ..R)) -> A`.
    pub fn type_parameter_declarations(&self) -> Vec<String> {
        self.type_parameters()
            .into_iter()
            .map(|name| {
                let spread = Self::Spread(Box::new(Self::Generic(name.clone())));
                if self.contains(&|part| *part == spread) {
                    format!("..{name}")
                } else {
                    name.into()
                }
            })
            .collect()
    }

    /// The type parameters a built-in's signature declares, as the types
    /// that stand for them: a signature declares them in the order they're
    /// first used in, which is the order of [`Self::type_parameters`].
    #[must_use]
    pub fn declared_type_parameters(&self) -> Vec<Self> {
        self.type_parameters()
            .into_iter()
            .map(Self::Generic)
            .collect()
    }

    /// Whether any type variable is left in this type.
    pub fn has_vars(&self) -> bool {
        self.contains(&|t| matches!(t, Self::Var(_)))
    }

    #[must_use]
    pub fn unit() -> Self {
        Self::Tuple(vec![])
    }

    /// The elements of a tuple before the one tuple spread into it, what's
    /// spread, and the elements after it: `(A, ..R, Z)` is `[A]`, `R` and
    /// `[Z]`. `None` if nothing is spread into it, or more than one tuple
    /// is, as in `(..A, ..B)`, which only a signature's return type has.
    #[must_use]
    pub fn split_spread(elements: &[Self]) -> Option<(&[Self], &Self, &[Self])> {
        let mut spreads = elements
            .iter()
            .enumerate()
            .filter(|(_, element)| matches!(element, Self::Spread(_)));
        let (index, Self::Spread(spread)) = spreads.next()? else {
            unreachable!("only spreads are left");
        };
        if spreads.next().is_some() {
            return None;
        }
        Some((&elements[..index], spread, &elements[index + 1..]))
    }

    /// Whether this is the type of a set: a map whose values are `()`,
    /// `%{K}`, which iterates as its keys.
    #[must_use]
    pub fn is_set(&self) -> bool {
        matches!(self, Self::Named(TypeCtor::Map, arguments)
            if matches!(&arguments[1], Self::Tuple(elements) if elements.is_empty()))
    }

    /// Checks whether some runtime value could satisfy both `self` and `other`.
    ///
    /// # Examples
    /// - `Iterable<String>` overlaps `[Any]`: a list of Strings is
    ///   both
    /// - `Any` overlaps every type
    /// - `[Int]` does not overlap `[String]`
    /// - `Int` does not overlap `String`
    /// - `fn(String) -> String` does not overlap `fn(Int) -> Int`, but
    ///   `fn(*) -> Int`, a function that takes anything, does
    ///
    /// This is the question a cast asks: `cast` is impossible only when no value
    /// could satisfy both the operand's type and the target, and anything else
    /// is left to the runtime check.
    ///
    /// Element types are treated as inhabited, so `[Int]` and `[String]`
    /// count as disjoint even though the empty list inhabits both. Casting an
    /// empty container to an unrelated element type is therefore rejected —
    /// a deliberate trade, because the alternative gives up the compile-time
    /// error on every non-empty `cast::<[String]>(ints)` to allow a cast
    /// that could only ever be vacuous.
    ///
    /// `Never` overlaps nothing, since no value inhabits it. A container of
    /// `Never` is empty, though, and an empty container of one kind is a
    /// container of anything: `Option<Never>` overlaps `Option<Int>`, as
    /// `None` is both.
    pub fn overlaps(&self, other: &Self) -> bool {
        // Never has no inhabitants, so nothing can satisfy it — not even
        // another Never.
        if matches!(self, Self::Never) || matches!(other, Self::Never) {
            return false;
        }

        // `Any` and what isn't known yet could be anything, and a type has
        // the values it has.
        if self.is_unknown() || other.is_unknown() || self == other {
            return true;
        }

        match (self, other) {
            // Iterable<T> overlaps every kind of sequence whose elements
            // could be Ts.
            (Self::Named(TypeCtor::Iterable, t), sequence)
            | (sequence, Self::Named(TypeCtor::Iterable, t)) => match sequence {
                Self::Tuple(elems) => elems.iter().all(|elem| elem.overlaps(&t[0])),
                sequence if Self::is_sequence(sequence) => {
                    let element = sequence
                        .sequence_element_type()
                        .expect("a sequence has elements");
                    Self::held_overlap(&t[0], &element)
                }
                _ => false,
            },

            // Types of one constructor overlap when what they hold could be
            // the same.
            (Self::Named(s_ctor, s), Self::Named(t_ctor, t)) if s_ctor == t_ctor => {
                s.iter().zip(t).all(|(s, t)| Self::held_overlap(s, t))
            }
            // A tuple with elements spread into it could be of any length
            // but that of the elements around them.
            (Self::Tuple(s_elems), Self::Tuple(t_elems))
                if Self::split_spread(s_elems).is_some()
                    || Self::split_spread(t_elems).is_some() =>
            {
                true
            }
            (Self::Tuple(s_elems), Self::Tuple(t_elems)) => {
                s_elems.len() == t_elems.len()
                    && s_elems.iter().zip(t_elems).all(|(s, t)| s.overlaps(t))
            }

            // A function that takes anything, `(*)`, could be one of any
            // parameter list.
            (
                Self::Function {
                    parameters: p1,
                    return_type: r1,
                },
                Self::Function {
                    parameters: p2,
                    return_type: r2,
                },
            ) => {
                let parameters = match (p1, p2) {
                    (Some(p1), Some(p2)) => {
                        p1.len() == p2.len() && p1.iter().zip(p2).all(|(a, b)| a.overlaps(b))
                    }
                    _ => true,
                };
                parameters && Self::held_overlap(r1, r2)
            }

            _ => false,
        }
    }

    /// Whether what two containers hold, or two functions return, could be
    /// the same: the types overlap, or one is `Never`, so there's nothing
    /// there, which the other could have too. An `Option<Never>` is `None`,
    /// and a function returning `Never` doesn't return.
    fn held_overlap(a: &Self, b: &Self) -> bool {
        matches!(a, Self::Never) || matches!(b, Self::Never) || a.overlaps(b)
    }

    pub fn index_element_type(&self) -> Option<Self> {
        match self {
            Self::Named(TypeCtor::Map, arguments) => return Some(arguments[1].clone()),
            Self::Named(TypeCtor::Lazy, _) => return None,
            _ => {}
        }

        self.sequence_element_type()
    }

    /// Whether a value of this type can be called: a function, or a value
    /// whose type isn't known yet or whose check failed. An `Any` takes a
    /// cast to a function type to be called, like any other use.
    pub fn could_be_callable(&self) -> bool {
        matches!(
            self,
            Self::Function { .. } | Self::Var(_) | Self::Generic(_) | Self::Error
        )
    }

    /// Whether a value of this type is, or holds, a container a program can
    /// write to: a list, map, deque or heap, as `Option<[Int]>` does. A
    /// function holds none: what it takes and returns is checked per call.
    pub fn holds_a_mutable_container(&self) -> bool {
        match self {
            Self::Named(
                TypeCtor::List
                | TypeCtor::Map
                | TypeCtor::Deque
                | TypeCtor::MinHeap
                | TypeCtor::MaxHeap,
                _,
            ) => true,
            Self::Named(TypeCtor::Option, inner) => inner[0].holds_a_mutable_container(),
            Self::Tuple(elements) => elements.iter().any(Self::holds_a_mutable_container),
            _ => false,
        }
    }

    /// The types of the `count` parts a value of this type unpacks into, as
    /// `let (a, b) = value` does, if it unpacks: a tuple into its elements,
    /// and a list, a string or a range into as many elements as it's asked
    /// for.
    pub fn unpack(&self, count: usize) -> Option<Vec<Self>> {
        let repeat = |part: &Self| Some(vec![part.clone(); count]);
        match self {
            Self::Error => repeat(&Self::Error),
            Self::Tuple(types) => Some(types.iter().take(count).cloned().collect()),
            Self::Named(ctor, arguments) => match (ctor, &arguments[..]) {
                (
                    TypeCtor::List
                    | TypeCtor::Iterable
                    | TypeCtor::MinHeap
                    | TypeCtor::MaxHeap
                    | TypeCtor::Deque,
                    [element],
                ) => repeat(element),
                (TypeCtor::String, []) => repeat(self),
                (TypeCtor::Range | TypeCtor::RangeFrom, []) => repeat(&Self::int()),
                // An `Option`, a map or a struct isn't unpacked, and a lazy
                // sequence is unpacked once it's a list.
                _ => None,
            },
            // An `Any` could hold anything, which a cast has to say first. What
            // isn't known yet is unpacked by the analyser once it is.
            Self::Any
            | Self::Var(_)
            | Self::Generic(_)
            | Self::Function { .. }
            | Self::Spread(_)
            | Self::Never
            | Self::Unknown => None,
        }
    }
}

impl fmt::Display for StaticType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            // A failed check's type shows as what it was before there was one.
            Self::Any | Self::Error => write!(f, "Any"),
            Self::Var(_) => write!(f, "_"),
            Self::Never => write!(f, "Never"),
            Self::Unknown => write!(f, "Unknown"),
            Self::Function {
                parameters,
                return_type,
            } => write!(
                f,
                "fn({}) -> {return_type}",
                parameters
                    .as_deref()
                    .map_or(String::from("*"), |p| p.iter().join(", "))
            ),
            Self::Generic(name) => write!(f, "{name}"),
            Self::Named(TypeCtor::List, arguments) => write!(f, "[{}]", arguments[0]),
            Self::Named(TypeCtor::Map, arguments) if self.is_set() => {
                write!(f, "%{{{}}}", arguments[0])
            }
            Self::Named(TypeCtor::Map, arguments) => {
                write!(f, "%{{{}: {}}}", arguments[0], arguments[1])
            }
            Self::Named(ctor, arguments) if arguments.is_empty() => write!(f, "{}", ctor.name()),
            Self::Named(ctor, arguments) => {
                write!(f, "{}<{}>", ctor.name(), arguments.iter().join(", "))
            }
            Self::Tuple(tup) if tup.is_empty() => write!(f, "()"),
            Self::Tuple(tup) if tup.len() == 1 && !matches!(tup[0], Self::Spread(_)) => {
                write!(f, "({},)", tup[0])
            }
            Self::Tuple(tup) => write!(f, "({})", tup.iter().join(", ")),
            Self::Spread(spread) => write!(f, "..{spread}"),
        }
    }
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn lists_tuples_maps_and_functions_show_as_they_are_written() {
        let list = |elem| StaticType::list(elem);
        assert_eq!(list(list(StaticType::int())).to_string(), "[[Int]]");
        assert_eq!(
            StaticType::Tuple(vec![StaticType::int(), list(StaticType::string())]).to_string(),
            "(Int, [String])"
        );
        assert_eq!(
            StaticType::Tuple(vec![StaticType::int()]).to_string(),
            "(Int,)"
        );
        assert_eq!(StaticType::unit().to_string(), "()");
        let map = |key, value| StaticType::map(key, value);
        assert_eq!(
            map(StaticType::string(), list(StaticType::int())).to_string(),
            "%{String: [Int]}"
        );
        assert_eq!(
            map(StaticType::int(), StaticType::unit()).to_string(),
            "%{Int}"
        );
        assert_eq!(
            StaticType::Function {
                parameters: Some(vec![StaticType::int()]),
                return_type: Box::new(StaticType::bool()),
            }
            .to_string(),
            "fn(Int) -> Bool"
        );
    }

    #[test]
    fn a_list_fits_only_a_list_of_its_own_element_type() {
        let list_of_two_tuple_int = StaticType::list(StaticType::Tuple(vec![
            StaticType::int(),
            StaticType::int(),
        ]));
        let list_of_any = StaticType::list(StaticType::Any);
        assert!(!list_of_two_tuple_int.fits(&list_of_any));
        assert!(list_of_two_tuple_int.fits(&list_of_two_tuple_int));
        assert!(list_of_two_tuple_int.fits(&StaticType::Any));
        // An `Any` goes only where `Any` is taken, whatever it holds.
        assert!(!StaticType::Any.may_fit(&list_of_two_tuple_int));
    }

    #[test]
    fn test_overlaps() {
        let list_of = |elem: StaticType| StaticType::list(elem);
        let seq_of = |elem: StaticType| StaticType::iterable(elem);

        // Mixed-direction relationships overlap: a [String] inhabits both.
        assert!(seq_of(StaticType::string()).overlaps(&list_of(StaticType::Any)));
        assert!(list_of(StaticType::Any).overlaps(&seq_of(StaticType::string())));

        // Any overlaps everything, including containers of concrete elements.
        assert!(StaticType::Any.overlaps(&list_of(StaticType::int())));
        assert!(list_of(StaticType::int()).overlaps(&StaticType::Any));

        // Functions overlap when their parameters and returns could: one that
        // takes anything, `(*)`, could take any parameters, and one that
        // never returns could return anything.
        let function =
            |parameters: Option<Vec<StaticType>>, returns: StaticType| StaticType::Function {
                parameters,
                return_type: Box::new(returns),
            };
        let int_to_int = function(Some(vec![StaticType::int()]), StaticType::int());
        let string_to_string = function(Some(vec![StaticType::string()]), StaticType::string());
        assert!(!string_to_string.overlaps(&int_to_int));
        assert!(
            !function(Some(vec![StaticType::int()]), StaticType::string()).overlaps(&int_to_int)
        );
        assert!(function(None, StaticType::int()).overlaps(&int_to_int));
        assert!(function(Some(vec![StaticType::int()]), StaticType::Never).overlaps(&int_to_int));
        assert!(function(Some(vec![StaticType::Any]), StaticType::Any).overlaps(&int_to_int));

        // A container of `Never` is empty, which a container of anything
        // could be, but a tuple with a `Never` in it has no value at all.
        let option_of = |elem: StaticType| StaticType::option(elem);
        assert!(!StaticType::Never.overlaps(&StaticType::int()));
        assert!(option_of(StaticType::Never).overlaps(&option_of(StaticType::int())));
        assert!(list_of(StaticType::int()).overlaps(&list_of(StaticType::Never)));
        assert!(seq_of(StaticType::Never).overlaps(&StaticType::string()));
        assert!(
            !StaticType::Tuple(vec![StaticType::Never, StaticType::int()]).overlaps(
                &StaticType::Tuple(vec![StaticType::int(), StaticType::int()])
            )
        );
        assert!(
            function(Some(vec![]), option_of(StaticType::Never))
                .overlaps(&function(Some(vec![]), option_of(StaticType::int())))
        );

        // Element types are treated as inhabited, so concrete containers with
        // disjoint element types are disjoint.
        assert!(!list_of(StaticType::int()).overlaps(&list_of(StaticType::string())));
        assert!(!seq_of(StaticType::int()).overlaps(&list_of(StaticType::string())));

        // Disjoint scalar constructors never overlap.
        assert!(!StaticType::int().overlaps(&StaticType::string()));
        assert!(!StaticType::bool().overlaps(&StaticType::number()));

        // A string is a sequence of strings.
        assert!(StaticType::string().overlaps(&seq_of(StaticType::Any)));
        assert!(!StaticType::string().overlaps(&seq_of(StaticType::int())));
    }

    #[test]
    fn public_numeric_types_are_siblings() {
        assert!(!StaticType::int().fits(&StaticType::number()));
        assert!(!StaticType::float().fits(&StaticType::number()));
        assert_eq!(
            StaticType::int().join(&StaticType::float()),
            StaticType::Any
        );
        assert_eq!(
            StaticType::int().join(&StaticType::number()),
            StaticType::Any
        );
    }
}
