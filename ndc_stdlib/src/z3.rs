//! Z3 terms as values: `int_var("x")` is a `Z3Int`, `real_var("r")` a
//! `Z3Real` (an exact rational), the operators on one build bigger terms
//! (`x + 1 > y` is a `Z3Bool`), and `solve` asks Z3 for values that make a
//! list of `Z3Bool`s true.
//!
//! ```ndc
//! let x = int_var("x");
//! let y = int_var("y");
//! let m = solve([x + y == 10, x > 3, y > x]).unwrap;
//! print(m[x], m[y]);
//! ```
//!
//! Every term lives in the thread's own Z3 context, which is the thread the
//! VM runs on.

use std::any::Any;
use std::fmt;
use std::hash::{Hash, Hasher};
use std::rc::Rc;
use std::str::FromStr;

use ndc_core::FunctionRegistry;
use ndc_vm::NativeSpec;
use ndc_vm::error::VmError;
use ndc_vm::value::{AdvancedNumber, NativeFunc, Object, OpaqueValue, Value};
use num::BigRational;
use z3::ast::{Ast, Bool, Int, Real};
use z3::{Model, Optimize, SatResult, Solver};

/// A `Z3Int`: a term of Z3's integers, which have no bounds.
struct Z3Int(Int);

/// A `Z3Real`: a term of Z3's reals, which are exact rationals: half of 1 is
/// `1/2`, not a float near it.
struct Z3Real(Real);

/// A `Z3Bool`: a term of Z3's booleans, a constraint `solve` can be given.
struct Z3Bool(Bool);

/// A `Z3Model`: the values Z3 found for the variables of what it solved.
struct Z3Model(Model);

/// Makes the wrapper of a Z3 term an opaque value: it prints as SMT-LIB, and
/// two terms are equal when Z3 says they're the same term.
macro_rules! opaque_term {
    ($wrapper:ident) => {
        impl OpaqueValue for $wrapper {
            fn type_name(&self) -> &'static str {
                stringify!($wrapper)
            }

            fn as_any(&self) -> &dyn Any {
                self
            }

            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                write!(f, "{}", self.0)
            }

            fn equals(&self, other: &dyn OpaqueValue) -> bool {
                other
                    .as_any()
                    .downcast_ref::<Self>()
                    .is_some_and(|other| self.0 == other.0)
            }

            fn hash(&self, mut state: &mut dyn Hasher) {
                self.0.hash(&mut state);
            }
        }
    };
}

opaque_term!(Z3Int);
opaque_term!(Z3Real);
opaque_term!(Z3Bool);

impl OpaqueValue for Z3Model {
    fn type_name(&self) -> &'static str {
        "Z3Model"
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0.to_string().trim_end())
    }

    /// A model is equal only to itself.
    fn equals(&self, other: &dyn OpaqueValue) -> bool {
        std::ptr::addr_eq(self, other)
    }

    fn hash(&self, mut state: &mut dyn Hasher) {
        "Z3Model".hash(&mut state);
    }
}

fn opaque(value: impl OpaqueValue) -> Value {
    Value::Object(Rc::new(Object::Opaque(Rc::new(value))))
}

fn int_value(term: Int) -> Value {
    opaque(Z3Int(term))
}

fn real_value(term: Real) -> Value {
    opaque(Z3Real(term))
}

fn bool_value(term: Bool) -> Value {
    opaque(Z3Bool(term))
}

/// The opaque value `value` holds, as a `T`. The analyser proved its type,
/// so anything else is an internal error.
fn downcast<T: OpaqueValue>(value: &Value) -> &T {
    if let Value::Object(object) = value
        && let Object::Opaque(opaque) = object.as_ref()
        && let Some(value) = opaque.as_any().downcast_ref::<T>()
    {
        return value;
    }
    unreachable!("internal error: a Z3 native got {value:?}")
}

/// The integer term of an argument that's a `Z3Int` or an `Int`.
fn int_term(value: &Value) -> Int {
    match value {
        Value::Int(int) => Int::from_i64(*int),
        Value::Number(_) => Int::from_str(&value.to_string())
            .unwrap_or_else(|()| unreachable!("internal error: {value} isn't an Int")),
        _ => downcast::<Z3Int>(value).0.clone(),
    }
}

/// The real term of an argument that's a `Z3Real`, a `Z3Int`, an `Int` or a
/// `Number`. A `Number` that's a float is the rational it is exactly, and a
/// complex one is an error.
fn real_term(value: &Value) -> Result<Real, VmError> {
    let rational = |rational: &BigRational| Ok(Real::from_big_rational(rational));
    match value {
        Value::Int(int) => Ok(Real::from_rational(*int, 1)),
        Value::Number(number) => match number.as_ref() {
            AdvancedNumber::Int(int) => rational(&BigRational::from_integer(int.clone())),
            AdvancedNumber::Rational(fraction) => rational(fraction.as_ref()),
            AdvancedNumber::Float(float) => BigRational::from_float(*float)
                .ok_or_else(|| VmError::native(format!("{float} isn't a Z3 real")))
                .and_then(|float| rational(&float)),
            AdvancedNumber::Complex(complex) => Err(VmError::native(format!(
                "{complex} is complex, which a Z3 real can't be"
            ))),
        },
        Value::Object(object)
            if let Object::Opaque(opaque) = object.as_ref()
                && let Some(Z3Int(int)) = opaque.as_any().downcast_ref() =>
        {
            Ok(Real::from_int(int))
        }
        _ => Ok(downcast::<Z3Real>(value).0.clone()),
    }
}

/// The boolean term of an argument that's a `Z3Bool` or a `Bool`.
fn bool_term(value: &Value) -> Bool {
    match value {
        Value::Bool(bool) => Bool::from_bool(*bool),
        _ => downcast::<Z3Bool>(value).0.clone(),
    }
}

/// The name of a variable, which Z3 needs to be non-empty and free of NUL
/// characters.
fn variable_name(name: &Value) -> Result<String, VmError> {
    let name = name.to_string();
    if name.is_empty() || name.contains('\0') {
        return Err(VmError::native(format!(
            "{name:?} can't name a Z3 variable: a name has at least one character and no NUL"
        )));
    }
    Ok(name)
}

/// The terms of a list argument, with `term` making each.
fn list_terms<T>(value: &Value, term: impl Fn(&Value) -> T) -> Vec<T> {
    let Value::Object(object) = value else {
        unreachable!("internal error: a Z3 native got {value:?} for a list")
    };
    let Object::List(values) = object.as_ref() else {
        unreachable!("internal error: a Z3 native got {value:?} for a list")
    };
    values.borrow().iter().map(term).collect()
}

/// The elements of a tuple argument.
fn tuple_elements(value: &Value) -> &[Value] {
    let Value::Object(object) = value else {
        unreachable!("internal error: a Z3 native got {value:?} for a tuple")
    };
    let Object::Tuple(values) = object.as_ref() else {
        unreachable!("internal error: a Z3 native got {value:?} for a tuple")
    };
    values
}

fn declare(
    env: &mut FunctionRegistry<NativeSpec>,
    name: &'static str,
    signature: impl AsRef<str> + 'static,
    documentation: &'static str,
    func: impl Fn(&[Value]) -> Result<Value, VmError> + 'static,
) {
    env.declare_global_fn(NativeSpec::with_signature(
        name,
        documentation,
        signature,
        || NativeFunc::Simple(Box::new(func)),
    ));
}

/// The parameter lists of an operator on two integers at least one of which
/// is a `Z3Int`.
const INT_OPERANDS: [&str; 3] = ["(Z3Int, Z3Int)", "(Z3Int, Int)", "(Int, Z3Int)"];

/// The parameter lists of an operator on two numbers at least one of which
/// is a `Z3Real`: the other may be a `Z3Int`, an `Int` or a `Number`.
const REAL_OPERANDS: [&str; 7] = [
    "(Z3Real, Z3Real)",
    "(Z3Real, Z3Int)",
    "(Z3Int, Z3Real)",
    "(Z3Real, Int)",
    "(Int, Z3Real)",
    "(Z3Real, Number)",
    "(Number, Z3Real)",
];

/// The parameter lists of an operator on two booleans at least one of which
/// is a `Z3Bool`.
const BOOL_OPERANDS: [&str; 3] = ["(Z3Bool, Z3Bool)", "(Z3Bool, Bool)", "(Bool, Z3Bool)"];

pub fn register(env: &mut FunctionRegistry<NativeSpec>) {
    register_variables(env);
    register_int_operators(env);
    register_real_operators(env);
    register_tuple_comparisons(env);
    register_bool_operators(env);
    register_helpers(env);
    register_solving(env);
}

fn register_variables(env: &mut FunctionRegistry<NativeSpec>) {
    declare(
        env,
        "int_var",
        "(String) -> Z3Int",
        "A Z3 integer variable named `name`. Two variables with the same name are the same variable.",
        |args| {
            let [name] = crate::exactly(args);
            Ok(int_value(Int::new_const(variable_name(name)?)))
        },
    );
    declare(
        env,
        "int_vars",
        "(String, Int) -> [Z3Int]",
        "`count` Z3 integer variables, named `prefix0`, `prefix1` and so on.",
        |args| {
            let [prefix, count] = crate::exactly(args);
            let Value::Int(count) = count else {
                unreachable!("internal error: int_vars got {count:?}")
            };
            let prefix = variable_name(prefix)?;
            Ok(Value::list(
                (0..*count)
                    .map(|i| int_value(Int::new_const(format!("{prefix}{i}"))))
                    .collect(),
            ))
        },
    );
    declare(
        env,
        "real_var",
        "(String) -> Z3Real",
        "A Z3 real variable named `name`, which takes exact rational values.",
        |args| {
            let [name] = crate::exactly(args);
            Ok(real_value(Real::new_const(variable_name(name)?)))
        },
    );
    declare(
        env,
        "real_vars",
        "(String, Int) -> [Z3Real]",
        "`count` Z3 real variables, named `prefix0`, `prefix1` and so on.",
        |args| {
            let [prefix, count] = crate::exactly(args);
            let Value::Int(count) = count else {
                unreachable!("internal error: real_vars got {count:?}")
            };
            let prefix = variable_name(prefix)?;
            Ok(Value::list(
                (0..*count)
                    .map(|i| real_value(Real::new_const(format!("{prefix}{i}"))))
                    .collect(),
            ))
        },
    );
    declare(
        env,
        "z3",
        "(Number) -> Z3Real",
        "The Z3 real term of `n`, exactly: `z3(Number(1) / 3)` is a third.",
        |args| {
            let [n] = crate::exactly(args);
            Ok(real_value(real_term(n)?))
        },
    );
    for parameter in ["Z3Int", "Int"] {
        declare(
            env,
            "to_real",
            format!("({parameter}) -> Z3Real"),
            "The Z3 real term of an integer.",
            |args| {
                let [n] = crate::exactly(args);
                Ok(real_value(real_term(n)?))
            },
        );
    }
    declare(
        env,
        "bool_var",
        "(String) -> Z3Bool",
        "A Z3 boolean variable named `name`.",
        |args| {
            let [name] = crate::exactly(args);
            Ok(bool_value(Bool::new_const(variable_name(name)?)))
        },
    );
    declare(
        env,
        "z3",
        "(Int) -> Z3Int",
        "The Z3 integer term of `n`, for a place that wants a `Z3Int`, such as a list of them.",
        |args| {
            let [n] = crate::exactly(args);
            Ok(int_value(int_term(n)))
        },
    );
    declare(
        env,
        "z3",
        "(Bool) -> Z3Bool",
        "The Z3 boolean term of `b`, for a place that wants a `Z3Bool`.",
        |args| {
            let [b] = crate::exactly(args);
            Ok(bool_value(bool_term(b)))
        },
    );
}

fn register_int_operators(env: &mut FunctionRegistry<NativeSpec>) {
    type IntOp = fn(&Int, &Int) -> Int;
    let arithmetic: [(&'static str, IntOp, &'static str); 5] = [
        ("+", |a, b| Int::add(&[a, b]), "The Z3 term of the sum."),
        (
            "-",
            |a, b| Int::sub(&[a, b]),
            "The Z3 term of the difference.",
        ),
        ("*", |a, b| Int::mul(&[a, b]), "The Z3 term of the product."),
        (
            "\\",
            |a, b| a.div(b),
            "The Z3 term of the integer quotient (Euclidean: the remainder is never negative).",
        ),
        (
            "%%",
            |a, b| a.modulo(b),
            "The Z3 term of the Euclidean remainder.",
        ),
    ];
    for (name, op, docs) in arithmetic {
        for operands in INT_OPERANDS {
            declare(
                env,
                name,
                format!("{operands} -> Z3Int"),
                docs,
                move |args| {
                    let [left, right] = crate::exactly(args);
                    Ok(int_value(op(&int_term(left), &int_term(right))))
                },
            );
        }
    }

    declare(
        env,
        "-",
        "(Z3Int) -> Z3Int",
        "The Z3 term of the negation.",
        |args| {
            let [value] = crate::exactly(args);
            Ok(int_value(int_term(value).unary_minus()))
        },
    );

    type Comparison = fn(&Int, &Int) -> Bool;
    let comparisons: [(&'static str, Comparison); 6] = [
        ("==", |a, b| a.eq(b)),
        ("!=", |a, b| a.ne(b)),
        ("<", |a, b| a.lt(b)),
        ("<=", |a, b| a.le(b)),
        (">", |a, b| a.gt(b)),
        (">=", |a, b| a.ge(b)),
    ];
    for (name, op) in comparisons {
        for operands in INT_OPERANDS {
            declare(
                env,
                name,
                format!("{operands} -> Z3Bool"),
                "The Z3 constraint that compares two integer terms.",
                move |args| {
                    let [left, right] = crate::exactly(args);
                    Ok(bool_value(op(&int_term(left), &int_term(right))))
                },
            );
        }
    }
}

fn register_real_operators(env: &mut FunctionRegistry<NativeSpec>) {
    type RealOp = fn(&Real, &Real) -> Real;
    let arithmetic: [(&'static str, RealOp, &'static str); 4] = [
        ("+", |a, b| Real::add(&[a, b]), "The Z3 term of the sum."),
        (
            "-",
            |a, b| Real::sub(&[a, b]),
            "The Z3 term of the difference.",
        ),
        (
            "*",
            |a, b| Real::mul(&[a, b]),
            "The Z3 term of the product.",
        ),
        ("/", |a, b| a.div(b), "The Z3 term of the exact quotient."),
    ];
    for (name, op, docs) in arithmetic {
        for operands in REAL_OPERANDS {
            declare(
                env,
                name,
                format!("{operands} -> Z3Real"),
                docs,
                move |args| {
                    let [left, right] = crate::exactly(args);
                    Ok(real_value(op(&real_term(left)?, &real_term(right)?)))
                },
            );
        }
    }

    declare(
        env,
        "-",
        "(Z3Real) -> Z3Real",
        "The Z3 term of the negation.",
        |args| {
            let [value] = crate::exactly(args);
            Ok(real_value(real_term(value)?.unary_minus()))
        },
    );

    type Comparison = fn(&Real, &Real) -> Bool;
    let comparisons: [(&'static str, Comparison); 6] = [
        ("==", |a, b| a.eq(b)),
        ("!=", |a, b| a.ne(b)),
        ("<", |a, b| a.lt(b)),
        ("<=", |a, b| a.le(b)),
        (">", |a, b| a.gt(b)),
        (">=", |a, b| a.ge(b)),
    ];
    for (name, op) in comparisons {
        for operands in REAL_OPERANDS {
            declare(
                env,
                name,
                format!("{operands} -> Z3Bool"),
                "The Z3 constraint that compares two real terms.",
                move |args| {
                    let [left, right] = crate::exactly(args);
                    Ok(bool_value(op(&real_term(left)?, &real_term(right)?)))
                },
            );
        }
    }
}

/// `==` and `!=` on two tuples of 2 or 3 numbers of one kind of term,
/// `Z3Int` or `Z3Real`, or `Int`s, at least one of them a term: `(x, y) ==
/// (1, 2)` is the constraint that `x == 1` and `y == 2`. The generic `==`
/// would compare the tuples as values and give a `Bool`. Each tuple type is
/// its own overload, as no signature says "a tuple that holds a `Z3Int`".
fn register_tuple_comparisons(env: &mut FunctionRegistry<NativeSpec>) {
    type Equality = fn(&Value, &Value) -> Result<Bool, VmError>;
    let kinds: [(&'static str, Equality); 2] = [
        ("Z3Int", |a, b| Ok(int_term(a).eq(int_term(b)))),
        ("Z3Real", |a, b| Ok(real_term(a)?.eq(real_term(b)?))),
    ];
    for (term, equality) in kinds {
        for size in [2u32, 3] {
            let positions = 2 * size;
            // Bit `i` of `mask` says whether position `i` of the two tuples,
            // laid end to end, is a term rather than an `Int`.
            for mask in 1..(1u32 << positions) {
                let typ = |i: u32| if mask & (1 << i) != 0 { term } else { "Int" };
                let tuple = |start: u32| {
                    let types: Vec<_> = (start..start + size).map(typ).collect();
                    format!("({})", types.join(", "))
                };
                let operands = format!("({}, {})", tuple(0), tuple(size));
                for (name, equal) in [("==", true), ("!=", false)] {
                    declare(
                        env,
                        name,
                        format!("{operands} -> Z3Bool"),
                        if equal {
                            "The Z3 constraint that the tuples are equal at every position."
                        } else {
                            "The Z3 constraint that the tuples differ at some position."
                        },
                        move |args| {
                            let [left, right] = crate::exactly(args);
                            let equalities = tuple_elements(left)
                                .iter()
                                .zip(tuple_elements(right))
                                .map(|(a, b)| equality(a, b))
                                .collect::<Result<Vec<_>, _>>()?;
                            let all_equal = Bool::and(&equalities);
                            Ok(bool_value(if equal { all_equal } else { all_equal.not() }))
                        },
                    );
                }
            }
        }
    }
}

fn register_bool_operators(env: &mut FunctionRegistry<NativeSpec>) {
    type BoolOp = fn(&Bool, &Bool) -> Bool;
    let operators: [(&'static str, BoolOp, &'static str); 5] = [
        (
            "&",
            |a, b| Bool::and(&[a, b]),
            "The Z3 constraint that both hold.",
        ),
        (
            "|",
            |a, b| Bool::or(&[a, b]),
            "The Z3 constraint that either holds.",
        ),
        (
            "~",
            |a, b| a.xor(b),
            "The Z3 constraint that exactly one holds.",
        ),
        (
            "==",
            |a, b| a.eq(b),
            "The Z3 constraint that both or neither hold.",
        ),
        (
            "!=",
            |a, b| a.ne(b),
            "The Z3 constraint that exactly one holds.",
        ),
    ];
    for (name, op, docs) in operators {
        for operands in BOOL_OPERANDS {
            declare(
                env,
                name,
                format!("{operands} -> Z3Bool"),
                docs,
                move |args| {
                    let [left, right] = crate::exactly(args);
                    Ok(bool_value(op(&bool_term(left), &bool_term(right))))
                },
            );
        }
    }

    for name in ["!", "not"] {
        declare(
            env,
            name,
            "(Z3Bool) -> Z3Bool",
            "The Z3 constraint that this one doesn't hold.",
            |args| {
                let [value] = crate::exactly(args);
                Ok(bool_value(bool_term(value).not()))
            },
        );
    }

    for operands in BOOL_OPERANDS {
        declare(
            env,
            "implies",
            format!("{operands} -> Z3Bool"),
            "The Z3 constraint that if the first holds, so does the second.",
            |args| {
                let [left, right] = crate::exactly(args);
                Ok(bool_value(bool_term(left).implies(bool_term(right))))
            },
        );
    }
}

fn register_helpers(env: &mut FunctionRegistry<NativeSpec>) {
    for (name, larger) in [("max", true), ("min", false)] {
        // The term that's `a` where it's the larger (or smaller) and `b`
        // where it isn't.
        let pick = move |a: Int, b: Int| {
            let a_wins = if larger { a.ge(&b) } else { a.le(&b) };
            a_wins.ite(&a, &b)
        };
        for operands in INT_OPERANDS {
            declare(
                env,
                name,
                format!("{operands} -> Z3Int"),
                if larger {
                    "The Z3 term of the larger of two integer terms."
                } else {
                    "The Z3 term of the smaller of two integer terms."
                },
                move |args| {
                    let [left, right] = crate::exactly(args);
                    Ok(int_value(pick(int_term(left), int_term(right))))
                },
            );
        }
        declare(
            env,
            name,
            "([Z3Int]) -> Z3Int",
            if larger {
                "The Z3 term of the largest of the integer terms."
            } else {
                "The Z3 term of the smallest of the integer terms."
            },
            move |args| {
                let [terms] = crate::exactly(args);
                list_terms(terms, int_term)
                    .into_iter()
                    .reduce(pick)
                    .map(int_value)
                    .ok_or_else(|| VmError::native(format!("{name} of an empty list of terms")))
            },
        );

        let pick = move |a: Real, b: Real| {
            let a_wins = if larger { a.ge(&b) } else { a.le(&b) };
            a_wins.ite(&a, &b)
        };
        for operands in REAL_OPERANDS {
            declare(
                env,
                name,
                format!("{operands} -> Z3Real"),
                if larger {
                    "The Z3 term of the larger of two real terms."
                } else {
                    "The Z3 term of the smaller of two real terms."
                },
                move |args| {
                    let [left, right] = crate::exactly(args);
                    Ok(real_value(pick(real_term(left)?, real_term(right)?)))
                },
            );
        }
        declare(
            env,
            name,
            "([Z3Real]) -> Z3Real",
            if larger {
                "The Z3 term of the largest of the real terms."
            } else {
                "The Z3 term of the smallest of the real terms."
            },
            move |args| {
                let [terms] = crate::exactly(args);
                list_terms(terms, real_term)
                    .into_iter()
                    .collect::<Result<Vec<_>, _>>()?
                    .into_iter()
                    .reduce(pick)
                    .map(real_value)
                    .ok_or_else(|| VmError::native(format!("{name} of an empty list of terms")))
            },
        );
    }
    declare(
        env,
        "distinct",
        "([Z3Real]) -> Z3Bool",
        "The Z3 constraint that no two of the terms are equal.",
        |args| {
            let [terms] = crate::exactly(args);
            let terms = list_terms(terms, real_term)
                .into_iter()
                .collect::<Result<Vec<_>, _>>()?;
            Ok(bool_value(Real::distinct(&terms)))
        },
    );
    declare(
        env,
        "sum",
        "([Z3Real]) -> Z3Real",
        "The Z3 term of the sum of the terms, `0` for none.",
        |args| {
            let [terms] = crate::exactly(args);
            let terms = list_terms(terms, real_term)
                .into_iter()
                .collect::<Result<Vec<_>, _>>()?;
            Ok(real_value(if terms.is_empty() {
                Real::from_rational(0, 1)
            } else {
                Real::add(&terms)
            }))
        },
    );
    declare(
        env,
        "abs",
        "(Z3Real) -> Z3Real",
        "The Z3 term of the absolute value.",
        |args| {
            let [value] = crate::exactly(args);
            let term = real_term(value)?;
            Ok(real_value(
                term.lt(Real::from_rational(0, 1))
                    .ite(&term.unary_minus(), &term),
            ))
        },
    );
    for (then, otherwise) in [("Z3Real", "Z3Real"), ("Z3Real", "Int"), ("Int", "Z3Real")] {
        declare(
            env,
            "ite",
            format!("(Z3Bool, {then}, {otherwise}) -> Z3Real"),
            "The Z3 term that's the second argument where the condition holds and the third where it doesn't.",
            |args| {
                let [condition, then, otherwise] = crate::exactly(args);
                Ok(real_value(
                    bool_term(condition).ite(&real_term(then)?, &real_term(otherwise)?),
                ))
            },
        );
    }
    declare(
        env,
        "distinct",
        "([Z3Int]) -> Z3Bool",
        "The Z3 constraint that no two of the terms are equal.",
        |args| {
            let [terms] = crate::exactly(args);
            Ok(bool_value(Int::distinct(&list_terms(terms, int_term))))
        },
    );
    declare(
        env,
        "sum",
        "([Z3Int]) -> Z3Int",
        "The Z3 term of the sum of the terms, `0` for none.",
        |args| {
            let [terms] = crate::exactly(args);
            let terms = list_terms(terms, int_term);
            Ok(int_value(if terms.is_empty() {
                Int::from_i64(0)
            } else {
                Int::add(&terms)
            }))
        },
    );
    declare(
        env,
        "all",
        "([Z3Bool]) -> Z3Bool",
        "The Z3 constraint that every one of the constraints holds.",
        |args| {
            let [terms] = crate::exactly(args);
            Ok(bool_value(Bool::and(&list_terms(terms, bool_term))))
        },
    );
    declare(
        env,
        "any",
        "([Z3Bool]) -> Z3Bool",
        "The Z3 constraint that at least one of the constraints holds.",
        |args| {
            let [terms] = crate::exactly(args);
            Ok(bool_value(Bool::or(&list_terms(terms, bool_term))))
        },
    );
    declare(
        env,
        "abs",
        "(Z3Int) -> Z3Int",
        "The Z3 term of the absolute value.",
        |args| {
            let [value] = crate::exactly(args);
            let term = int_term(value);
            Ok(int_value(
                term.lt(Int::from_i64(0)).ite(&term.unary_minus(), &term),
            ))
        },
    );
    for (then, otherwise) in [
        ("Z3Int", "Z3Int"),
        ("Z3Int", "Int"),
        ("Int", "Z3Int"),
        ("Int", "Int"),
    ] {
        declare(
            env,
            "ite",
            format!("(Z3Bool, {then}, {otherwise}) -> Z3Int"),
            "The Z3 term that's the second argument where the condition holds and the third where it doesn't.",
            |args| {
                let [condition, then, otherwise] = crate::exactly(args);
                Ok(int_value(
                    bool_term(condition).ite(&int_term(then), &int_term(otherwise)),
                ))
            },
        );
    }
}

fn register_solving(env: &mut FunctionRegistry<NativeSpec>) {
    declare(
        env,
        "unsat_core",
        "([Z3Bool]) -> [Int]",
        "The positions in the list of constraints that can't all hold together, and without any one of which the rest can: `[]` if every constraint can hold at once.",
        |args| {
            let [constraints] = crate::exactly(args);
            let core = unsat_core(&list_terms(constraints, bool_term))?;
            Ok(Value::list(
                core.into_iter()
                    .map(|i| Value::Int(i64::try_from(i).expect("a list is shorter than i64::MAX")))
                    .collect(),
            ))
        },
    );
    declare(
        env,
        "solve",
        "([Z3Bool]) -> Option<Z3Model>",
        "Values for the variables that make every constraint hold, or `None` if there are none.",
        |args| {
            let [constraints] = crate::exactly(args);
            let solver = Solver::new();
            for constraint in list_terms(constraints, bool_term) {
                solver.assert(&constraint);
            }
            check(solver.check(), || solver.get_model())
        },
    );

    for (name, maximize, docs) in [
        (
            "minimize",
            false,
            "Values for the variables that make every constraint hold with the objective as small as it can be, or `None` if there are none.",
        ),
        (
            "maximize",
            true,
            "Values for the variables that make every constraint hold with the objective as large as it can be, or `None` if there are none.",
        ),
    ] {
        for objective_type in ["Z3Int", "Z3Real"] {
            declare(
                env,
                name,
                format!("({objective_type}, [Z3Bool]) -> Option<Z3Model>"),
                docs,
                move |args| {
                    let [objective, constraints] = crate::exactly(args);
                    let optimize = Optimize::new();
                    for constraint in list_terms(constraints, bool_term) {
                        optimize.assert(&constraint);
                    }
                    let objective = real_term(objective)?;
                    if maximize {
                        optimize.maximize(&objective);
                    } else {
                        optimize.minimize(&objective);
                    }
                    check(optimize.check(&[]), || optimize.get_model())
                },
            );
        }
    }

    for name in ["eval", "[]"] {
        declare(
            env,
            name,
            "(Z3Model, Z3Int) -> Int",
            "The value of the integer term in the model.",
            |args| {
                let [model, term] = crate::exactly(args);
                let value = downcast::<Z3Model>(model)
                    .0
                    .eval(&int_term(term), true)
                    .ok_or_else(|| VmError::native("Z3 couldn't evaluate the term"))?;
                int_of(&value)
            },
        );
        declare(
            env,
            name,
            "(Z3Model, Z3Real) -> Number",
            "The value of the real term in the model, an exact rational.",
            |args| {
                let [model, term] = crate::exactly(args);
                let value = downcast::<Z3Model>(model)
                    .0
                    .eval(&real_term(term)?, true)
                    .ok_or_else(|| VmError::native("Z3 couldn't evaluate the term"))?;
                rational_of(&value)
            },
        );
        declare(
            env,
            name,
            "(Z3Model, Z3Bool) -> Bool",
            "The value of the boolean term in the model.",
            |args| {
                let [model, term] = crate::exactly(args);
                downcast::<Z3Model>(model)
                    .0
                    .eval(&bool_term(term), true)
                    .and_then(|value| value.as_bool())
                    .map(Value::Bool)
                    .ok_or_else(|| VmError::native("Z3 couldn't evaluate the term"))
            },
        );
    }
}

/// The positions of the `constraints` that can't all hold together, and
/// without any one of which the rest can, in order: none if they can all
/// hold at once. Each constraint is tracked by a fresh boolean that implies
/// it, which Z3's core names; Z3's core is then shrunk by leaving out each
/// constraint in turn and keeping it out if the rest still can't hold.
fn unsat_core(constraints: &[Bool]) -> Result<Vec<usize>, VmError> {
    let solver = Solver::new();
    let trackers: Vec<Bool> = constraints
        .iter()
        .map(|constraint| {
            let tracker = Bool::fresh_const("constraint");
            solver.assert(tracker.implies(constraint));
            tracker
        })
        .collect();
    let undecided = || VmError::native("Z3 couldn't decide the constraints");

    let mut core: Vec<usize> = match solver.check_assumptions(&trackers) {
        SatResult::Sat => return Ok(Vec::new()),
        SatResult::Unknown => return Err(undecided()),
        SatResult::Unsat => solver
            .get_unsat_core()
            .iter()
            .filter_map(|literal| trackers.iter().position(|tracker| tracker == literal))
            .collect(),
    };
    core.sort_unstable();

    let mut i = 0;
    while i < core.len() {
        let rest: Vec<Bool> = core
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, &k)| trackers[k].clone())
            .collect();
        match solver.check_assumptions(&rest) {
            SatResult::Unsat => {
                core.remove(i);
            }
            SatResult::Sat => i += 1,
            SatResult::Unknown => return Err(undecided()),
        }
    }
    Ok(core)
}

/// The model of a check that found one, `None` for one that proved there's
/// none, and an error when Z3 couldn't tell.
fn check(result: SatResult, model: impl FnOnce() -> Option<Model>) -> Result<Value, VmError> {
    match result {
        SatResult::Sat => {
            let model = model().ok_or_else(|| VmError::native("Z3 found no model"))?;
            Ok(Value::option(Some(opaque(Z3Model(model)))))
        }
        SatResult::Unsat => Ok(Value::None),
        SatResult::Unknown => Err(VmError::native("Z3 couldn't decide the constraints")),
    }
}

/// The `Int` of a Z3 numeral, a big one if it doesn't fit 64 bits.
fn int_of(numeral: &Int) -> Result<Value, VmError> {
    if let Some(int) = numeral.as_i64() {
        return Ok(Value::Int(int));
    }
    numeral
        .to_string()
        .parse::<num::BigInt>()
        .map(Value::bigint)
        .map_err(|error| {
            VmError::native(format!(
                "Z3 gave {numeral}, which isn't an integer: {error}"
            ))
        })
}

/// The `Number` of a Z3 real numeral, an exact rational.
fn rational_of(numeral: &Real) -> Result<Value, VmError> {
    let rational = match numeral.as_rational() {
        Some((numerator, denominator)) => BigRational::new(numerator.into(), denominator.into()),
        None => parse_real(&numeral.to_string())
            .ok_or_else(|| VmError::native(format!("Z3 gave {numeral}, which isn't a rational")))?,
    };
    Ok(Value::number(AdvancedNumber::rational(rational)))
}

/// The rational a real numeral as Z3 prints it stands for: `3.0`,
/// `(/ 1.0 2.0)` or `(- (/ 1.0 2.0))`.
fn parse_real(text: &str) -> Option<BigRational> {
    let text = text.trim();
    if let Some(negated) = text
        .strip_prefix("(- ")
        .and_then(|rest| rest.strip_suffix(')'))
    {
        return parse_real(negated).map(|value| -value);
    }
    if let Some(quotient) = text
        .strip_prefix("(/ ")
        .and_then(|rest| rest.strip_suffix(')'))
    {
        let (numerator, denominator) = quotient.split_once(' ')?;
        return Some(parse_real(numerator)? / parse_real(denominator)?);
    }
    let whole = text.strip_suffix(".0").unwrap_or(text);
    whole
        .parse::<num::BigInt>()
        .ok()
        .map(BigRational::from_integer)
}
