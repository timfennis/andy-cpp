//! Functions on tuples of numbers taken as vectors: `rot90`, `rot270`, `dot`,
//! `cross` and `manhattan`.
//!
//! The operators already work on tuples element by element (`(1, 2) + (3, 4)`
//! is `(4, 6)`); these are the vector operations that aren't one element at
//! a time. Every overload takes tuples whose elements are all of one kind of
//! number, `Int`, `Float` or `Number`, and gives that kind back, as `sum`
//! does: a tuple of `Int`s stays exact and can be a key of a set. The
//! signatures say each tuple's length, so a tuple of the wrong length or of
//! something other than numbers is reported before the program runs. What's
//! left for a run to report is an `Int` that overflows, as `+` reports it.

use crate::exactly;
use crate::math::{BinaryOperation, absolute, same_mode_binary};
use ndc_core::FunctionRegistry;
use ndc_vm::error::VmError;
use ndc_vm::value::{NativeFunc, NumericMode, NumericRef, Object, Value};
use ndc_vm::{NativeSpec, SignatureText};
use std::ops::Neg;

/// The longest tuple `dot` and `manhattan` take, as for the other natives
/// with one overload per length of tuple.
const LONGEST: usize = 12;

pub fn register(env: &mut FunctionRegistry<NativeSpec>) {
    for mode in NumericMode::ALL {
        declare(
            env,
            "rot90",
            "Rotates a 2D vector a quarter turn, as multiplying `a + bi` by `i` does: `(a, b)` gives `(-b, a)`. In `(row, column)` coordinates, `rot90((0, 1))` turns right into up, `(-1, 0)`.",
            move || {
                let pair = tuple_type(mode, 2);
                format!("({pair}) -> {pair}")
            },
            move |args| rotate(args, mode, true),
        );
        declare(
            env,
            "rot270",
            "Rotates a 2D vector three quarter turns, the other way from `rot90`, as multiplying `a + bi` by `-i` does: `(a, b)` gives `(b, -a)`.",
            move || {
                let pair = tuple_type(mode, 2);
                format!("({pair}) -> {pair}")
            },
            move |args| rotate(args, mode, false),
        );
        declare(
            env,
            "cross",
            "Returns the 2D cross product `a0 * b1 - a1 * b0` of two vectors. Its sign says which way the second turns from the first, the same way as `rot90` turns: positive towards where `rot90` of the first points, negative away from it, and zero when they're parallel. Its size is the area of the parallelogram the two span.",
            move || {
                let pair = tuple_type(mode, 2);
                format!("({pair}, {pair}) -> {}", mode.static_type())
            },
            move |args| cross(args, mode),
        );

        for length in 2..=LONGEST {
            declare(
                env,
                "dot",
                "Returns the dot product of two vectors of the same length, the sum of the products of their elements: `dot((1, 2), (3, 4))` is `1 * 3 + 2 * 4`. It's zero when the vectors are at right angles, positive when they point the same way and negative when they point apart.",
                move || {
                    let vector = tuple_type(mode, length);
                    format!("({vector}, {vector}) -> {}", mode.static_type())
                },
                move |args| dot(args, mode),
            );
            declare(
                env,
                "manhattan",
                "Returns the Manhattan distance between two points of the same length, the sum of the absolute differences of their elements: the steps between them on a grid without diagonal moves.",
                move || {
                    let vector = tuple_type(mode, length);
                    format!("({vector}, {vector}) -> {}", mode.static_type())
                },
                move |args| manhattan(args, mode),
            );
        }
    }
}

fn declare(
    env: &mut FunctionRegistry<NativeSpec>,
    name: &'static str,
    documentation: &'static str,
    signature: impl SignatureText,
    func: impl Fn(&[Value]) -> Result<Value, VmError> + 'static,
) {
    env.declare_global_fn(NativeSpec::with_signature(
        name,
        documentation,
        signature,
        || NativeFunc::Simple(Box::new(func)),
    ));
}

/// The type of a tuple of `length` numbers of `mode`: `(Int, Int)`.
fn tuple_type(mode: NumericMode, length: usize) -> String {
    let element = mode.static_type().to_string();
    format!("({})", vec![element; length].join(", "))
}

/// The elements of `value`, a tuple, as the signatures here say it is.
fn elements(value: &Value) -> &[Value] {
    match value {
        Value::Object(object) if let Object::Tuple(values) = object.as_ref() => values,
        _ => unreachable!(
            "a vector's signature promised a tuple, but it got {}",
            value.static_type()
        ),
    }
}

/// The two elements of `value`, a pair.
fn pair(value: &Value) -> [&Value; 2] {
    match elements(value) {
        [first, second] => [first, second],
        other => unreachable!(
            "a 2D vector's signature promised a pair, but it got {} elements",
            other.len()
        ),
    }
}

/// `-value`, for a number of the kind `mode`. An `Int` negates as `0 - value`
/// so that `-i64::MIN` is the same overflow error the operator gives.
fn negate(mode: NumericMode, value: &Value) -> Result<Value, VmError> {
    match (mode, value.numeric_ref()) {
        (NumericMode::Int, _) => {
            same_mode_binary(BinaryOperation::Sub, mode, &Value::Int(0), value)
        }
        (NumericMode::Float, Some(NumericRef::Float(float))) => Ok(Value::Float(-float)),
        (NumericMode::Number, Some(NumericRef::Number(number))) => {
            Ok(Value::number(number.clone().neg()))
        }
        _ => unreachable!(
            "the signature promised {}, but it got {}",
            mode.static_type(),
            value.static_type()
        ),
    }
}

/// `(-b, a)` for `rot90`, `(b, -a)` for `rot270`.
fn rotate(args: &[Value], mode: NumericMode, quarter: bool) -> Result<Value, VmError> {
    let [vector] = exactly(args);
    let [a, b] = pair(vector);
    let rotated = if quarter {
        vec![negate(mode, b)?, a.clone()]
    } else {
        vec![b.clone(), negate(mode, a)?]
    };
    Ok(Value::tuple(rotated))
}

fn cross(args: &[Value], mode: NumericMode) -> Result<Value, VmError> {
    let [left, right] = exactly(args);
    let [a0, a1] = pair(left);
    let [b0, b1] = pair(right);
    let first = same_mode_binary(BinaryOperation::Mul, mode, a0, b1)?;
    let second = same_mode_binary(BinaryOperation::Mul, mode, a1, b0)?;
    same_mode_binary(BinaryOperation::Sub, mode, &first, &second)
}

/// The sum of `term` of each pair of elements of the two tuples in `args`,
/// which the signatures promise are of one length, at least two.
fn sum_of_pairs(
    args: &[Value],
    mode: NumericMode,
    term: impl Fn(&Value, &Value) -> Result<Value, VmError>,
) -> Result<Value, VmError> {
    let [left, right] = exactly(args);
    let mut pairs = elements(left).iter().zip(elements(right));
    let (a, b) = pairs
        .next()
        .expect("internal error: a vector's signature promised elements");
    let mut total = term(a, b)?;
    for (a, b) in pairs {
        total = same_mode_binary(BinaryOperation::Add, mode, &total, &term(a, b)?)?;
    }
    Ok(total)
}

fn dot(args: &[Value], mode: NumericMode) -> Result<Value, VmError> {
    sum_of_pairs(args, mode, |a, b| {
        same_mode_binary(BinaryOperation::Mul, mode, a, b)
    })
}

fn manhattan(args: &[Value], mode: NumericMode) -> Result<Value, VmError> {
    sum_of_pairs(args, mode, |a, b| {
        absolute(mode, &same_mode_binary(BinaryOperation::Sub, mode, a, b)?)
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use ndc_core::StaticType;

    fn tuple(element: &StaticType, length: usize) -> StaticType {
        StaticType::Tuple(vec![element.clone(); length])
    }

    fn has(name: &str, parameters: Vec<StaticType>, return_type: StaticType) -> bool {
        let registry = crate::built(register);
        let expected = StaticType::Function {
            parameters: Some(parameters),
            return_type: Box::new(return_type),
        };
        registry
            .iter()
            .any(|function| function.name == name && function.static_type == expected)
    }

    #[test]
    fn every_numeric_kind_has_each_2d_function() {
        for mode in NumericMode::ALL {
            let number = mode.static_type();
            let pair = tuple(&number, 2);
            for name in ["rot90", "rot270"] {
                assert!(
                    has(name, vec![pair.clone()], pair.clone()),
                    "{name}({pair})"
                );
            }
            assert!(
                has("cross", vec![pair.clone(), pair.clone()], number.clone()),
                "cross({pair}, {pair})"
            );
        }
    }

    #[test]
    fn dot_and_manhattan_take_every_length_up_to_the_longest() {
        for mode in NumericMode::ALL {
            let number = mode.static_type();
            for length in 2..=LONGEST {
                let vector = tuple(&number, length);
                for name in ["dot", "manhattan"] {
                    assert!(
                        has(name, vec![vector.clone(), vector.clone()], number.clone()),
                        "{name}({vector}, {vector})"
                    );
                }
            }
        }
    }
}
