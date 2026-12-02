//! The natives the VM has instructions for: it runs a [`NativeOp`] as an
//! instruction where a call resolves to a native that does it, and the
//! native runs the same code when it's called as a value, as tuple
//! vectorisation does.

use crate::error::{Help, VmError};
use crate::value::{Object, Value};
use std::cmp::Ordering;

/// What a native does, when the VM has an instruction that does the same:
/// the compiler writes the instruction in place of a call the analyser
/// resolved to that native, as `n - 1` where `n` is an `Int`. Unlike an
/// [`ndc_core::Intrinsic`], the native is still there, typed by its
/// signature, for calls the compiler can't resolve and for using it as a
/// value, and the analyser doesn't know about it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum NativeOp {
    /// `+(Int, Int)`, an error if it overflows.
    AddInt,
    /// `-(Int, Int)`, an error if it overflows.
    SubInt,
    /// `*(Int, Int)`, an error if it overflows.
    MulInt,
    /// `+(Float, Float)`.
    AddFloat,
    /// `-(Float, Float)`.
    SubFloat,
    /// `*(Float, Float)`.
    MulFloat,
    /// `/(Float, Float)`.
    DivFloat,
    /// `-(Int)`, an error if it overflows.
    NegInt,
    /// `-(Float)`.
    NegFloat,
    /// `!(Bool)`.
    Not,
    /// `<` of two values that have an order.
    Less,
    /// `<=` of two values that have an order.
    LessEqual,
    /// `>` of two values that have an order.
    Greater,
    /// `>=` of two values that have an order.
    GreaterEqual,
    /// `==` of any two values.
    Equal,
    /// `!=` of any two values.
    NotEqual,
    /// `[]([T], Int)`: the element of a list at an index, counting a
    /// negative one from the end, as `xs[-1]` is the last.
    ListIndex,
    /// `[]=([T], Int, T)`: puts a value in a list at an index, counting a
    /// negative one from the end, as `xs[-1] = 0` does.
    ListSet,
}

impl NativeOp {
    /// How many operands it takes.
    #[must_use]
    pub fn arity(self) -> usize {
        match self {
            Self::NegInt | Self::NegFloat | Self::Not => 1,
            Self::ListSet => 3,
            _ => 2,
        }
    }

    /// What it returns for `args`, as its native returns it.
    pub fn apply(self, args: &[Value]) -> Result<Value, VmError> {
        match args {
            [value] if self.arity() == 1 => self.unary(value),
            [left, right] if self.arity() == 2 => self.binary(left, right),
            [list, index, value] if self == Self::ListSet => {
                list_set(list, index, value.clone()).map(|()| Value::unit())
            }
            _ => unreachable!(
                "internal error: {self:?} is called with the {} arguments it takes",
                self.arity()
            ),
        }
    }

    /// What a binary op returns for `left` and `right`: `3 - 1` is `2`, and
    /// an `Int` operation that overflows fails.
    #[inline(always)]
    pub(crate) fn binary(self, left: &Value, right: &Value) -> Result<Value, VmError> {
        match self {
            Self::AddInt => int_operation(left, right, "+", i64::checked_add),
            Self::SubInt => int_operation(left, right, "-", i64::checked_sub),
            Self::MulInt => int_operation(left, right, "*", i64::checked_mul),
            Self::AddFloat | Self::SubFloat | Self::MulFloat | Self::DivFloat => {
                Ok(self.float(left, right))
            }
            Self::Less => compare(left, right).map(|ordering| Value::Bool(ordering.is_lt())),
            Self::LessEqual => compare(left, right).map(|ordering| Value::Bool(ordering.is_le())),
            Self::Greater => compare(left, right).map(|ordering| Value::Bool(ordering.is_gt())),
            Self::GreaterEqual => {
                compare(left, right).map(|ordering| Value::Bool(ordering.is_ge()))
            }
            Self::Equal => Ok(Value::Bool(equal(left, right))),
            Self::NotEqual => Ok(Value::Bool(!equal(left, right))),
            Self::ListIndex => {
                list_element(left, right).ok_or_else(|| list_index_error(left, right))
            }
            Self::NegInt | Self::NegFloat | Self::Not => {
                unreachable!("internal error: {self:?} takes one operand")
            }
            Self::ListSet => unreachable!("internal error: {self:?} takes three operands"),
        }
    }

    /// What a `Float` op returns for `left` and `right`, two `Float`s:
    /// `1.5 + 1.0` is `2.5`.
    #[inline(always)]
    pub(crate) fn float(self, left: &Value, right: &Value) -> Value {
        let (Value::Float(left), Value::Float(right)) = (left, right) else {
            unreachable!("internal error: the operands of {self:?} are Floats");
        };
        Value::Float(match self {
            Self::AddFloat => left + right,
            Self::SubFloat => left - right,
            Self::MulFloat => left * right,
            Self::DivFloat => left / right,
            _ => unreachable!("internal error: {self:?} isn't an operation on Floats"),
        })
    }

    /// What a unary op returns for `value`: `-(1.5)` is `-1.5`, and an
    /// `Int` negation that overflows fails.
    #[inline(always)]
    pub(crate) fn unary(self, value: &Value) -> Result<Value, VmError> {
        match self {
            Self::NegInt => {
                let Value::Int(value) = value else {
                    unreachable!("internal error: the operand of {self:?} is an Int");
                };
                value
                    .checked_neg()
                    .map(Value::Int)
                    .ok_or_else(|| VmError::native("integer negation overflowed"))
            }
            Self::NegFloat | Self::Not => Ok(self.infallible_unary(value)),
            _ => unreachable!("internal error: {self:?} takes two operands"),
        }
    }

    /// What `NegFloat` or `Not`, which can't fail, returns for `value`, a
    /// `Float` or a `Bool`.
    #[inline(always)]
    pub(crate) fn infallible_unary(self, value: &Value) -> Value {
        match (self, value) {
            (Self::NegFloat, Value::Float(value)) => Value::Float(-value),
            (Self::Not, Value::Bool(value)) => Value::Bool(!value),
            _ => unreachable!("internal error: the operand of {self:?} is the type it takes"),
        }
    }
}

/// The element of the list `list` at the `Int` `index`, counting a negative
/// one from the end: `None` if there's none there.
#[inline(always)]
pub(crate) fn list_element(list: &Value, index: &Value) -> Option<Value> {
    if let (Value::Object(object), Value::Int(index)) = (list, index)
        && let Object::List(elements) = object.as_ref()
    {
        let elements = elements.borrow();
        return list_position(*index, elements.len()).map(|position| elements[position].clone());
    }
    None
}

/// Where element `index` of a list of `len` is, counting a negative `index`
/// from the end: `None` past either end.
#[inline(always)]
fn list_position(index: i64, len: usize) -> Option<usize> {
    let position = if index < 0 {
        len.checked_sub(index.unsigned_abs() as usize)?
    } else {
        usize::try_from(index).ok()?
    };
    (position < len).then_some(position)
}

/// What `list[index]` fails with when [`list_element`] found nothing: the
/// `Int` `index` is past an end of the list `list`.
#[cold]
#[inline(never)]
pub(crate) fn list_index_error(list: &Value, index: &Value) -> VmError {
    let (Value::Object(object), Value::Int(index)) = (list, index) else {
        unreachable!("internal error: a list is indexed by an Int");
    };
    let Object::List(elements) = object.as_ref() else {
        unreachable!("internal error: a list is indexed by an Int");
    };
    list_out_of_bounds(*index, elements.borrow().len())
}

/// Puts `value` in the list `list` at the `Int` `index`, counting a negative
/// one from the end: `xs[i] = value`.
#[inline(always)]
pub(crate) fn list_set(list: &Value, index: &Value, value: Value) -> Result<(), VmError> {
    if let (Value::Object(object), Value::Int(index)) = (list, index)
        && let Object::List(elements) = object.as_ref()
        && let Ok(mut elements) = elements.try_borrow_mut()
        && let Some(position) = list_position(*index, elements.len())
    {
        elements[position] = value;
        return Ok(());
    }
    Err(list_set_error(list, index))
}

/// What `list[index] = value` fails with.
#[cold]
#[inline(never)]
fn list_set_error(list: &Value, index: &Value) -> VmError {
    if let Value::Object(object) = list
        && let Object::List(elements) = object.as_ref()
        && elements.try_borrow_mut().is_err()
    {
        return VmError::native(
            "Mutation error: you cannot mutate a value in a list while you're iterating over this list",
        );
    }
    list_index_error(list, index)
}

/// "index 5 is out of bounds for a list of 3 elements".
#[cold]
#[inline(never)]
fn list_out_of_bounds(index: i64, len: usize) -> VmError {
    let plural = if len == 1 { "" } else { "s" };
    VmError::native(format!(
        "index {index} is out of bounds for a list of {len} element{plural}"
    ))
}

/// The order of two values, as the comparisons find it.
#[inline(always)]
fn compare(left: &Value, right: &Value) -> Result<Ordering, VmError> {
    match (left, right) {
        (Value::Int(left), Value::Int(right)) => Ok(left.cmp(right)),
        _ => left.try_cmp(right).map_err(VmError::native),
    }
}

/// Whether `left` and `right` are equal, as `==` says.
#[inline(always)]
fn equal(left: &Value, right: &Value) -> bool {
    match (left, right) {
        (Value::Int(left), Value::Int(right)) => left == right,
        _ => left == right,
    }
}

/// `operation` of two `Int`s, `operator` being its name, which fails when
/// the result doesn't fit an `Int`.
#[inline(always)]
fn int_operation(
    left: &Value,
    right: &Value,
    operator: &str,
    operation: fn(i64, i64) -> Option<i64>,
) -> Result<Value, VmError> {
    match (left, right) {
        (Value::Int(left), Value::Int(right)) => operation(*left, *right)
            .map(Value::Int)
            .ok_or_else(|| integer_overflow(*left, operator, *right)),
        _ => unreachable!("internal error: the operands of `{operator}` are Ints"),
    }
}

/// What an `Int` operation that overflows, or has no result, fails with:
/// `integer operation overflowed or is undefined: 9223372036854775807 + 1`,
/// with help that says how to count past an `Int`.
#[cold]
#[inline(never)]
pub fn integer_overflow(left: i64, operator: &str, right: i64) -> VmError {
    VmError::native(format!(
        "integer operation overflowed or is undefined: {left} {operator} {right}"
    ))
    .with_help(&INTEGERS_OF_ANY_SIZE)
}

/// The help of an error about an `Int` operation that overflows.
static INTEGERS_OF_ANY_SIZE: Help = Help(
    "An Int holds 64 bits. A Number holds integers of any size: write one operand as a Number, as in `2n ^ 100` or `Number(x) * y`",
);

/// The help of an error about a `sum` or `product` of `Int`s that overflows.
pub static AGGREGATES_OF_ANY_SIZE: Help = Help(
    "An Int holds 64 bits. A Number holds integers of any size: make the elements Numbers, as in `xs.map(Number).product`",
);
