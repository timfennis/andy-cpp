//! Symbolic values for Andy C++, solved by Z3: `int_var("x")` is a
//! `SymInt`, `real_var("r")` a `SymReal` (an exact rational), the operators
//! on one build bigger terms (`x + 1 > y` is a `SymBool`), and `solve` asks
//! Z3 for values that make a list of `SymBool`s true.
//!
//! ```ndc
//! let x = int_var("x");
//! let y = int_var("y");
//! let m = solve([x + y == 10, x > 3, y > x]).unwrap;
//! print(m[x], m[y]);
//! ```
//!
//! A term is a tree Andy C++ builds and prints itself ([`term`]). Only
//! solving needs Z3: `solve` starts a `z3` process and speaks SMT-LIB to it
//! ([`solver`]), so the language builds and runs without Z3, and a program
//! that solves says so when it isn't installed.

mod sexp;
mod solver;
mod term;

// What the programs in `tests/` run with, which the unit tests don't use.
#[cfg(test)]
use {ndc_stdlib as _, program_runner as _};

use std::fmt;
use std::hash::{Hash, Hasher};
use std::rc::Rc;

use ndc_core::{NativeRegistry, OpaqueType};
use ndc_vm::error::VmError;
use ndc_vm::value::{AdvancedNumber, NativeFunc, Object, OpaqueValue, Value};
use ndc_vm::{NativeSpec, SignatureText};
use num::{BigInt, BigRational, ToPrimitive};

use solver::{Model, Outcome, Session};
use term::{Literal, Op, Sort, Term};

/// The type of a symbolic integer.
pub static SYM_INT: OpaqueType = OpaqueType::new("SymInt");
/// The type of a symbolic real.
pub static SYM_REAL: OpaqueType = OpaqueType::new("SymReal");
/// The type of a symbolic boolean.
pub static SYM_BOOL: OpaqueType = OpaqueType::new("SymBool");
/// The type of the values Z3 found.
pub static SYM_MODEL: OpaqueType = OpaqueType::new("SymModel");

/// A `SymInt`: a symbolic integer, a term of SMT-LIB's integers, which have
/// no bounds.
#[derive(PartialEq, Eq, Hash)]
struct SymInt(Rc<Term>);

/// A `SymReal`: a symbolic real, a term of SMT-LIB's reals, which are exact
/// rationals: half of 1 is `1/2`, not a float near it.
#[derive(PartialEq, Eq, Hash)]
struct SymReal(Rc<Term>);

/// A `SymBool`: a symbolic boolean, a term of SMT-LIB's booleans: a
/// constraint `solve` can be given.
#[derive(PartialEq, Eq, Hash)]
struct SymBool(Rc<Term>);

/// A `SymModel`: the values Z3 found for the variables of what it solved.
#[derive(PartialEq, Eq, Hash)]
struct SymModel(Model);

/// Makes a wrapper an opaque value that prints as what it wraps and is equal
/// to another with an equal one inside: two terms are equal when they're
/// the same tree.
macro_rules! opaque {
    ($wrapper:ident, $type:ident) => {
        impl OpaqueValue for $wrapper {
            fn opaque_type(&self) -> &'static OpaqueType {
                &$type
            }

            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                write!(f, "{}", self.0)
            }

            fn equals(&self, other: &dyn OpaqueValue) -> bool {
                other.downcast_ref::<Self>() == Some(self)
            }

            fn hash(&self, mut state: &mut dyn Hasher) {
                Hash::hash(self, &mut state);
            }
        }
    };
}

opaque!(SymInt, SYM_INT);
opaque!(SymReal, SYM_REAL);
opaque!(SymBool, SYM_BOOL);
opaque!(SymModel, SYM_MODEL);

fn opaque(value: impl OpaqueValue) -> Value {
    Value::Object(Rc::new(Object::Opaque(Rc::new(value))))
}

fn int_value(term: Rc<Term>) -> Value {
    opaque(SymInt(term))
}

fn real_value(term: Rc<Term>) -> Value {
    opaque(SymReal(term))
}

fn bool_value(term: Rc<Term>) -> Value {
    opaque(SymBool(term))
}

/// The opaque value `value` holds, as a `T`. The analyser proved its type,
/// so anything else is an internal error.
fn downcast<T: OpaqueValue>(value: &Value) -> &T {
    if let Value::Object(object) = value
        && let Object::Opaque(opaque) = object.as_ref()
        && let Some(value) = opaque.downcast_ref::<T>()
    {
        return value;
    }
    unreachable!("internal error: an SMT native got {value:?}")
}

/// The integer term of an argument that's a `SymInt` or an `Int`.
fn int_term(value: &Value) -> Rc<Term> {
    match value {
        Value::Int(int) => Term::int(*int),
        Value::Number(number) => match number.as_ref() {
            AdvancedNumber::Int(int) => Term::int(int.clone()),
            _ => unreachable!("internal error: {value} isn't an Int"),
        },
        _ => downcast::<SymInt>(value).0.clone(),
    }
}

/// The real term of an argument that's a `SymReal`, a `SymInt`, an `Int` or a
/// `Number`. A `Number` that's a float is the rational it is exactly, and a
/// complex one is an error.
fn real_term(value: &Value) -> Result<Rc<Term>, VmError> {
    match value {
        Value::Int(int) => Ok(Term::real(BigRational::from_integer((*int).into()))),
        Value::Number(number) => match number.as_ref() {
            AdvancedNumber::Int(int) => Ok(Term::real(BigRational::from_integer(int.clone()))),
            AdvancedNumber::Rational(fraction) => Ok(Term::real(fraction.as_ref().clone())),
            AdvancedNumber::Float(float) => BigRational::from_float(*float)
                .map(Term::real)
                .ok_or_else(|| VmError::native(format!("{float} can't be a SymReal"))),
            AdvancedNumber::Complex(complex) => Err(VmError::native(format!(
                "{complex} is complex, which a SymReal can't be"
            ))),
        },
        Value::Object(object)
            if let Object::Opaque(opaque) = object.as_ref()
                && let Some(SymInt(int)) = opaque.downcast_ref() =>
        {
            Ok(Term::app(Op::ToReal, vec![int.clone()]))
        }
        _ => Ok(downcast::<SymReal>(value).0.clone()),
    }
}

/// The boolean term of an argument that's a `SymBool` or a `Bool`.
fn bool_term(value: &Value) -> Rc<Term> {
    match value {
        Value::Bool(bool) => Term::bool(*bool),
        _ => downcast::<SymBool>(value).0.clone(),
    }
}

/// The terms of a list argument, with `term` making each.
fn list_terms<T>(value: &Value, term: impl Fn(&Value) -> T) -> Vec<T> {
    let Value::Object(object) = value else {
        unreachable!("internal error: an SMT native got {value:?} for a list")
    };
    let Object::List(values) = object.as_ref() else {
        unreachable!("internal error: an SMT native got {value:?} for a list")
    };
    values.borrow().iter().map(term).collect()
}

/// The real terms of a list argument.
fn real_terms(value: &Value) -> Result<Vec<Rc<Term>>, VmError> {
    list_terms(value, real_term).into_iter().collect()
}

/// The elements of a tuple argument.
fn tuple_elements(value: &Value) -> &[Value] {
    let Value::Object(object) = value else {
        unreachable!("internal error: an SMT native got {value:?} for a tuple")
    };
    let Object::Tuple(values) = object.as_ref() else {
        unreachable!("internal error: an SMT native got {value:?} for a tuple")
    };
    values
}

fn binary(op: Op, left: Rc<Term>, right: Rc<Term>) -> Rc<Term> {
    Term::app(op, vec![left, right])
}

/// `base` to the power `exponent`, an `Int`, as a product: `one` for 0,
/// and otherwise squares of `base` multiplied, each written once, so
/// `x ^ 4` is `(* t0 t0)` with `t0` as `(* x x)`.
fn power(base: Rc<Term>, exponent: &Value, one: Rc<Term>) -> Result<Rc<Term>, VmError> {
    let Value::Int(exponent) = *exponent else {
        unreachable!("internal error: the exponent {exponent} isn't an Int");
    };
    let Ok(mut exponent) = u64::try_from(exponent) else {
        return Err(VmError::native(format!(
            "a term's power needs an exponent of 0 or more, not {exponent}"
        )));
    };
    let mut result: Option<Rc<Term>> = None;
    let mut square = base;
    while exponent > 0 {
        if exponent & 1 == 1 {
            result = Some(match result {
                None => Rc::clone(&square),
                Some(result) => binary(Op::Mul, result, Rc::clone(&square)),
            });
        }
        exponent >>= 1;
        if exponent > 0 {
            square = binary(Op::Mul, Rc::clone(&square), square);
        }
    }
    Ok(result.unwrap_or(one))
}

fn declare(
    env: &mut NativeRegistry<NativeSpec>,
    name: &'static str,
    signature: impl SignatureText,
    documentation: &'static str,
    func: impl Fn(&[Value]) -> Result<Value, VmError> + 'static,
) {
    env.declare_native(NativeSpec::with_signature(
        name,
        documentation,
        signature,
        || NativeFunc::Simple(Box::new(func)),
    ));
}

/// The parameter lists of an operator on two integers at least one of which
/// is a `SymInt`.
const INT_OPERANDS: [&str; 3] = ["(SymInt, SymInt)", "(SymInt, Int)", "(Int, SymInt)"];

/// The parameter lists of an operator on two numbers at least one of which
/// is a `SymReal`: the other may be a `SymInt`, an `Int` or a `Number`.
const REAL_OPERANDS: [&str; 7] = [
    "(SymReal, SymReal)",
    "(SymReal, SymInt)",
    "(SymInt, SymReal)",
    "(SymReal, Int)",
    "(Int, SymReal)",
    "(SymReal, Number)",
    "(Number, SymReal)",
];

/// The parameter lists of an operator on two booleans at least one of which
/// is a `SymBool`.
const BOOL_OPERANDS: [&str; 3] = ["(SymBool, SymBool)", "(SymBool, Bool)", "(Bool, SymBool)"];

/// The comparisons, as operators and as SMT-LIB operations. `!=` is
/// `distinct`.
const COMPARISONS: [(&str, Op); 6] = [
    ("==", Op::Eq),
    ("!=", Op::Distinct),
    ("<", Op::Lt),
    ("<=", Op::Le),
    (">", Op::Gt),
    (">=", Op::Ge),
];

/// The `N` arguments of a native that takes `N`, as an array to take apart.
/// The analyser picks an overload by its number of arguments, so another
/// count is an internal error.
fn exactly<const N: usize>(args: &[Value]) -> &[Value; N] {
    args.try_into().unwrap_or_else(|_| {
        panic!(
            "internal error: a native that takes {N} arguments got {}",
            args.len()
        )
    })
}

/// Declares the symbolic types and the natives that build and solve them.
pub fn register(env: &mut NativeRegistry<NativeSpec>) {
    for opaque in [&SYM_INT, &SYM_REAL, &SYM_BOOL, &SYM_MODEL] {
        env.declare_opaque_type(opaque);
    }
    register_variables(env);
    register_int_operators(env);
    register_real_operators(env);
    register_tuple_comparisons(env);
    register_bool_operators(env);
    register_helpers(env);
    register_solving(env);
}

fn register_variables(env: &mut NativeRegistry<NativeSpec>) {
    for (sort, single, many, single_docs, many_docs) in [
        (
            Sort::Int,
            "int_var",
            "int_vars",
            "A symbolic integer variable named `name`. Two variables with the same name are the same variable.",
            "`count` symbolic integer variables, named `prefix0`, `prefix1` and so on.",
        ),
        (
            Sort::Real,
            "real_var",
            "real_vars",
            "A symbolic real variable named `name`, which takes exact rational values.",
            "`count` symbolic real variables, named `prefix0`, `prefix1` and so on.",
        ),
    ] {
        let wrap = move |term| match sort {
            Sort::Int => int_value(term),
            _ => real_value(term),
        };
        let typ = if sort == Sort::Int {
            "SymInt"
        } else {
            "SymReal"
        };
        declare(
            env,
            single,
            move || format!("(String) -> {typ}"),
            single_docs,
            move |args| {
                let [name] = exactly(args);
                Ok(wrap(Term::var(sort, &name.to_string())))
            },
        );
        declare(
            env,
            many,
            move || format!("(String, Int) -> [{typ}]"),
            many_docs,
            move |args| {
                let [prefix, count] = exactly(args);
                let Value::Int(count) = count else {
                    unreachable!("internal error: {many} got {count:?}")
                };
                let mut vars = Vec::new();
                vars.try_reserve_exact(usize::try_from(*count).unwrap_or(0))
                    .map_err(|_too_many| {
                        VmError::native(format!("can't make a list of {count} variables"))
                    })?;
                vars.extend((0..*count).map(|i| wrap(Term::var(sort, &format!("{prefix}{i}")))));
                Ok(Value::list(vars))
            },
        );
    }
    declare(
        env,
        "bool_var",
        "(String) -> SymBool",
        "A symbolic boolean variable named `name`.",
        |args| {
            let [name] = exactly(args);
            Ok(bool_value(Term::var(Sort::Bool, &name.to_string())))
        },
    );
    declare(
        env,
        "sym",
        "(Number) -> SymReal",
        "The symbolic real term of `n`, exactly: `sym(Number(1) / 3)` is a third.",
        |args| {
            let [n] = exactly(args);
            Ok(real_value(real_term(n)?))
        },
    );
    for parameter in ["SymInt", "Int"] {
        declare(
            env,
            "to_real",
            move || format!("({parameter}) -> SymReal"),
            "The symbolic real term of an integer.",
            |args| {
                let [n] = exactly(args);
                Ok(real_value(real_term(n)?))
            },
        );
    }
    declare(
        env,
        "sym",
        "(Int) -> SymInt",
        "The symbolic integer term of `n`, for a place that wants a `SymInt`, such as a list of them.",
        |args| {
            let [n] = exactly(args);
            Ok(int_value(int_term(n)))
        },
    );
    declare(
        env,
        "sym",
        "(Bool) -> SymBool",
        "The symbolic boolean term of `b`, for a place that wants a `SymBool`.",
        |args| {
            let [b] = exactly(args);
            Ok(bool_value(bool_term(b)))
        },
    );
}

fn register_int_operators(env: &mut NativeRegistry<NativeSpec>) {
    type Build = fn(Rc<Term>, Rc<Term>) -> Rc<Term>;
    let arithmetic: [(&str, Build, &str); 5] = [
        ("+", |l, r| binary(Op::Add, l, r), "The term of the sum."),
        (
            "-",
            |l, r| binary(Op::Sub, l, r),
            "The term of the difference.",
        ),
        (
            "*",
            |l, r| binary(Op::Mul, l, r),
            "The term of the product.",
        ),
        (
            "\\",
            floor_div,
            "The term of the quotient rounded down, as `\\` on Ints: `7 \\ -2` is -4.",
        ),
        (
            "%%",
            |l, r| binary(Op::Mod, l, r),
            "The term of the Euclidean remainder, which is never negative.",
        ),
    ];
    for (name, build, docs) in arithmetic {
        for operands in INT_OPERANDS {
            declare(
                env,
                name,
                move || format!("{operands} -> SymInt"),
                docs,
                move |args| {
                    let [left, right] = exactly(args);
                    Ok(int_value(build(int_term(left), int_term(right))))
                },
            );
        }
    }

    declare(
        env,
        "^",
        "(SymInt, Int) -> SymInt",
        "The term of the power, a product of the term with itself: `x ^ 2` is `x * x`.",
        |args| {
            let [base, exponent] = exactly(args);
            Ok(int_value(power(int_term(base), exponent, Term::int(1))?))
        },
    );

    declare(
        env,
        "-",
        "(SymInt) -> SymInt",
        "The term of the negation.",
        |args| {
            let [value] = exactly(args);
            Ok(int_value(Term::app(Op::Neg, vec![int_term(value)])))
        },
    );

    for (name, op) in COMPARISONS {
        for operands in INT_OPERANDS {
            declare(
                env,
                name,
                move || format!("{operands} -> SymBool"),
                "The constraint that compares two integer terms.",
                move |args| {
                    let [left, right] = exactly(args);
                    Ok(bool_value(binary(op, int_term(left), int_term(right))))
                },
            );
        }
    }
}

fn register_real_operators(env: &mut NativeRegistry<NativeSpec>) {
    let arithmetic = [
        ("+", Op::Add, "The term of the sum."),
        ("-", Op::Sub, "The term of the difference."),
        ("*", Op::Mul, "The term of the product."),
        ("/", Op::Div, "The term of the exact quotient."),
    ];
    for (name, op, docs) in arithmetic {
        for operands in REAL_OPERANDS {
            declare(
                env,
                name,
                move || format!("{operands} -> SymReal"),
                docs,
                move |args| {
                    let [left, right] = exactly(args);
                    Ok(real_value(binary(op, real_term(left)?, real_term(right)?)))
                },
            );
        }
    }

    declare(
        env,
        "^",
        "(SymReal, Int) -> SymReal",
        "The term of the power, a product of the term with itself: `r ^ 2` is `r * r`.",
        |args| {
            let [base, exponent] = exactly(args);
            let one = Term::real(BigRational::from_integer(1.into()));
            Ok(real_value(power(real_term(base)?, exponent, one)?))
        },
    );

    declare(
        env,
        "-",
        "(SymReal) -> SymReal",
        "The term of the negation.",
        |args| {
            let [value] = exactly(args);
            Ok(real_value(Term::app(Op::Neg, vec![real_term(value)?])))
        },
    );

    for (name, op) in COMPARISONS {
        for operands in REAL_OPERANDS {
            declare(
                env,
                name,
                move || format!("{operands} -> SymBool"),
                "The constraint that compares two real terms.",
                move |args| {
                    let [left, right] = exactly(args);
                    Ok(bool_value(binary(op, real_term(left)?, real_term(right)?)))
                },
            );
        }
    }
}

/// `==` and `!=` on two tuples of 2 or 3 numbers, each tuple all terms of
/// one kind, `SymInt` or `SymReal`, or all `Int`s, and at least one of them
/// terms: `(x, y) == (1, 2)` is the constraint that `x == 1` and `y == 2`.
/// The generic `==` would compare the tuples as values and give a `Bool`.
/// Each tuple type is its own overload, as no signature says "a tuple that
/// holds a `SymInt`", so a tuple that mixes terms and `Int`s lifts its `Int`s
/// with `sym`, as `(x, sym(1)) == (sym(2), y)`. The analyser checks every
/// `==` of every program against each overload, so there are only these.
fn register_tuple_comparisons(env: &mut NativeRegistry<NativeSpec>) {
    type Convert = fn(&Value) -> Result<Rc<Term>, VmError>;
    let kinds: [(&'static str, Convert); 2] = [
        ("SymInt", |value| Ok(int_term(value))),
        ("SymReal", real_term),
    ];
    for (term, convert) in kinds {
        for size in [2, 3] {
            let tuple = move |element: &str| format!("({})", vec![element; size].join(", "));
            for (left, right) in [(term, term), (term, "Int"), ("Int", term)] {
                let signature = move || format!("({}, {}) -> SymBool", tuple(left), tuple(right));
                for (name, equal) in [("==", true), ("!=", false)] {
                    declare(
                        env,
                        name,
                        signature,
                        if equal {
                            "The constraint that the tuples are equal at every position."
                        } else {
                            "The constraint that the tuples differ at some position."
                        },
                        move |args| {
                            let [left, right] = exactly(args);
                            let equalities = tuple_elements(left)
                                .iter()
                                .zip(tuple_elements(right))
                                .map(|(a, b)| Ok(binary(Op::Eq, convert(a)?, convert(b)?)))
                                .collect::<Result<Vec<_>, VmError>>()?;
                            let all_equal = Term::and(equalities);
                            Ok(bool_value(if equal {
                                all_equal
                            } else {
                                Term::app(Op::Not, vec![all_equal])
                            }))
                        },
                    );
                }
            }
        }
    }
}

fn register_bool_operators(env: &mut NativeRegistry<NativeSpec>) {
    let operators = [
        ("&", Op::And, "The constraint that both hold."),
        ("|", Op::Or, "The constraint that either holds."),
        ("~", Op::Xor, "The constraint that exactly one holds."),
        ("==", Op::Eq, "The constraint that both or neither hold."),
        ("!=", Op::Distinct, "The constraint that exactly one holds."),
        (
            "implies",
            Op::Implies,
            "The constraint that if the first holds, so does the second.",
        ),
    ];
    for (name, op, docs) in operators {
        for operands in BOOL_OPERANDS {
            declare(
                env,
                name,
                move || format!("{operands} -> SymBool"),
                docs,
                move |args| {
                    let [left, right] = exactly(args);
                    Ok(bool_value(binary(op, bool_term(left), bool_term(right))))
                },
            );
        }
    }

    for name in ["!", "not"] {
        declare(
            env,
            name,
            "(SymBool) -> SymBool",
            "The constraint that this one doesn't hold.",
            |args| {
                let [value] = exactly(args);
                Ok(bool_value(Term::app(Op::Not, vec![bool_term(value)])))
            },
        );
    }
}

fn register_helpers(env: &mut NativeRegistry<NativeSpec>) {
    for (name, larger) in [("max", true), ("min", false)] {
        // The term that's `a` where it's the larger (or smaller) and `b`
        // where it isn't.
        let pick = move |a: Rc<Term>, b: Rc<Term>| {
            let a_wins = binary(if larger { Op::Ge } else { Op::Le }, a.clone(), b.clone());
            Term::app(Op::Ite, vec![a_wins, a, b])
        };
        let (two, many) = if larger {
            (
                "The term of the larger of two terms.",
                "The term of the largest of the terms.",
            )
        } else {
            (
                "The term of the smaller of two terms.",
                "The term of the smallest of the terms.",
            )
        };
        let empty = move || VmError::native(format!("{name} of an empty list of terms"));
        for operands in INT_OPERANDS {
            declare(
                env,
                name,
                move || format!("{operands} -> SymInt"),
                two,
                move |args| {
                    let [left, right] = exactly(args);
                    Ok(int_value(pick(int_term(left), int_term(right))))
                },
            );
        }
        declare(env, name, "([SymInt]) -> SymInt", many, move |args| {
            let [terms] = exactly(args);
            list_terms(terms, int_term)
                .into_iter()
                .reduce(pick)
                .map(int_value)
                .ok_or_else(empty)
        });
        for operands in REAL_OPERANDS {
            declare(
                env,
                name,
                move || format!("{operands} -> SymReal"),
                two,
                move |args| {
                    let [left, right] = exactly(args);
                    Ok(real_value(pick(real_term(left)?, real_term(right)?)))
                },
            );
        }
        declare(env, name, "([SymReal]) -> SymReal", many, move |args| {
            let [terms] = exactly(args);
            real_terms(terms)?
                .into_iter()
                .reduce(pick)
                .map(real_value)
                .ok_or_else(empty)
        });
    }

    declare(
        env,
        "distinct",
        "([SymInt]) -> SymBool",
        "The constraint that no two of the terms are equal.",
        |args| {
            let [terms] = exactly(args);
            Ok(bool_value(Term::distinct(list_terms(terms, int_term))))
        },
    );
    declare(
        env,
        "distinct",
        "([SymReal]) -> SymBool",
        "The constraint that no two of the terms are equal.",
        |args| {
            let [terms] = exactly(args);
            Ok(bool_value(Term::distinct(real_terms(terms)?)))
        },
    );
    declare(
        env,
        "sum",
        "([SymInt]) -> SymInt",
        "The term of the sum of the terms, `0` for none.",
        |args| {
            let [terms] = exactly(args);
            let terms = list_terms(terms, int_term);
            Ok(int_value(sum(terms, Term::int(0))))
        },
    );
    declare(
        env,
        "sum",
        "([SymReal]) -> SymReal",
        "The term of the sum of the terms, `0` for none.",
        |args| {
            let [terms] = exactly(args);
            let zero = Term::real(BigRational::from_integer(0.into()));
            Ok(real_value(sum(real_terms(terms)?, zero)))
        },
    );
    declare(
        env,
        "abs",
        "(SymInt) -> SymInt",
        "The term of the absolute value.",
        |args| {
            let [value] = exactly(args);
            Ok(int_value(abs(int_term(value), Term::int(0))))
        },
    );
    declare(
        env,
        "abs",
        "(SymReal) -> SymReal",
        "The term of the absolute value.",
        |args| {
            let [value] = exactly(args);
            let zero = Term::real(BigRational::from_integer(0.into()));
            Ok(real_value(abs(real_term(value)?, zero)))
        },
    );
    for (then, otherwise) in [
        ("SymInt", "SymInt"),
        ("SymInt", "Int"),
        ("Int", "SymInt"),
        ("Int", "Int"),
    ] {
        declare(
            env,
            "ite",
            move || format!("(SymBool, {then}, {otherwise}) -> SymInt"),
            "The term that's the second argument where the condition holds and the third where it doesn't.",
            |args| {
                let [condition, then, otherwise] = exactly(args);
                Ok(int_value(Term::app(
                    Op::Ite,
                    vec![bool_term(condition), int_term(then), int_term(otherwise)],
                )))
            },
        );
    }
    for (then, otherwise) in [
        ("SymReal", "SymReal"),
        ("SymReal", "Int"),
        ("Int", "SymReal"),
    ] {
        declare(
            env,
            "ite",
            move || format!("(SymBool, {then}, {otherwise}) -> SymReal"),
            "The term that's the second argument where the condition holds and the third where it doesn't.",
            |args| {
                let [condition, then, otherwise] = exactly(args);
                Ok(real_value(Term::app(
                    Op::Ite,
                    vec![
                        bool_term(condition),
                        real_term(then)?,
                        real_term(otherwise)?,
                    ],
                )))
            },
        );
    }
    declare(
        env,
        "all",
        "([SymBool]) -> SymBool",
        "The constraint that every one of the constraints holds.",
        |args| {
            let [terms] = exactly(args);
            Ok(bool_value(Term::and(list_terms(terms, bool_term))))
        },
    );
    declare(
        env,
        "any",
        "([SymBool]) -> SymBool",
        "The constraint that at least one of the constraints holds.",
        |args| {
            let [terms] = exactly(args);
            Ok(bool_value(Term::or(list_terms(terms, bool_term))))
        },
    );
}

/// The sum of `terms`, `zero` for none.
fn sum(mut terms: Vec<Rc<Term>>, zero: Rc<Term>) -> Rc<Term> {
    match terms.len() {
        0 => zero,
        1 => terms.pop().expect("one term"),
        _ => Term::app(Op::Add, terms),
    }
}

/// The term of `left / right` rounded down. SMT-LIB's `div` keeps the
/// remainder from being negative, which rounds down only when `right` is
/// positive: `(div 7 -2)` is -3. When it's negative, `-left` by `-right`
/// rounds the same quotient down: `(div -7 2)` is -4.
fn floor_div(left: Rc<Term>, right: Rc<Term>) -> Rc<Term> {
    let negative = binary(Op::Lt, right.clone(), Term::int(0));
    let flipped = binary(
        Op::IntDiv,
        Term::app(Op::Neg, vec![left.clone()]),
        Term::app(Op::Neg, vec![right.clone()]),
    );
    Term::app(
        Op::Ite,
        vec![negative, flipped, binary(Op::IntDiv, left, right)],
    )
}

/// The absolute value of `term`, which is `zero`'s sort.
fn abs(term: Rc<Term>, zero: Rc<Term>) -> Rc<Term> {
    let negative = binary(Op::Lt, term.clone(), zero);
    let negated = Term::app(Op::Neg, vec![term.clone()]);
    Term::app(Op::Ite, vec![negative, negated, term])
}

fn register_solving(env: &mut NativeRegistry<NativeSpec>) {
    declare(
        env,
        "unsat_core",
        "([SymBool]) -> [Int]",
        "The positions in the list of constraints that can't all hold together, and without any one of which the rest can: `[]` if every constraint can hold at once.",
        |args| {
            let [constraints] = exactly(args);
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
        "([SymBool]) -> Option<SymModel>",
        "Values for the variables that make every constraint hold, or `None` if there are none.",
        |args| {
            let [constraints] = exactly(args);
            solve(&list_terms(constraints, bool_term), None)
        },
    );

    for (name, docs) in [
        (
            "minimize",
            "Values for the variables that make every constraint hold with the objective as small as it can be, or `None` if there are none. An objective that has no smallest value, as `x` under `x < 10` alone, is an error.",
        ),
        (
            "maximize",
            "Values for the variables that make every constraint hold with the objective as large as it can be, or `None` if there are none. An objective that has no largest value, as `x` under `x < 10` alone, is an error.",
        ),
    ] {
        for objective_type in ["SymInt", "SymReal"] {
            declare(
                env,
                name,
                move || format!("({objective_type}, [SymBool]) -> Option<SymModel>"),
                docs,
                move |args| {
                    let [objective, constraints] = exactly(args);
                    let objective = if objective_type == "SymInt" {
                        int_term(objective)
                    } else {
                        real_term(objective)?
                    };
                    solve(
                        &list_terms(constraints, bool_term),
                        Some((name, &objective)),
                    )
                },
            );
        }
    }

    for name in ["eval", "[]"] {
        declare(
            env,
            name,
            "(SymModel, SymInt) -> Int",
            "The value of the integer term in the model.",
            |args| {
                let [model, term] = exactly(args);
                match downcast::<SymModel>(model).0.eval(&int_term(term))? {
                    Literal::Int(int) => int_value_of(&int),
                    other => unreachable!("internal error: an integer term's value is {other}"),
                }
            },
        );
        declare(
            env,
            name,
            "(SymModel, SymReal) -> Number",
            "The value of the real term in the model, an exact rational.",
            |args| {
                let [model, term] = exactly(args);
                match downcast::<SymModel>(model).0.eval(&*real_term(term)?)? {
                    Literal::Real(real) => Ok(Value::number(AdvancedNumber::rational(real))),
                    other => unreachable!("internal error: a real term's value is {other}"),
                }
            },
        );
        declare(
            env,
            name,
            "(SymModel, SymBool) -> Bool",
            "The value of the boolean term in the model.",
            |args| {
                let [model, term] = exactly(args);
                match downcast::<SymModel>(model).0.eval(&bool_term(term))? {
                    Literal::Bool(bool) => Ok(Value::Bool(bool)),
                    other => unreachable!("internal error: a boolean term's value is {other}"),
                }
            },
        );
    }
}

/// A model of the `constraints`, with the `objective` as small or as large
/// as it can be when there is one (`"minimize"` or `"maximize"` and the
/// term), or `None` if they can't all hold. No constraint and no objective
/// need no solver.
fn solve(constraints: &[Rc<Term>], objective: Option<(&str, &Rc<Term>)>) -> Result<Value, VmError> {
    if constraints.is_empty() && objective.is_none() {
        return Ok(Value::option(Some(opaque(SymModel(Model::default())))));
    }
    let mut session = Session::start()?;
    let mut terms = constraints.to_vec();
    terms.extend(objective.map(|(_, objective)| Rc::clone(objective)));
    session.share(&terms)?;
    for constraint in constraints {
        session.assert(constraint)?;
    }
    if let Some((direction, objective)) = objective {
        // The solver says how far it got with each objective as it was
        // given, so it's given a name: written out, a deep one would come
        // back as deep.
        let term = session.term(objective)?;
        let sort = objective.sort().smt_name();
        session.command(&format!("(declare-const objective {sort})"))?;
        session.command(&format!("(assert (= objective {term}))"))?;
        session.command(&format!("({direction} objective)"))?;
    }
    match session.check(&[])? {
        Outcome::Sat => {
            if let Some((direction, objective)) = objective
                && !session.objectives_reached()?
            {
                let best = if direction == "minimize" {
                    "smallest"
                } else {
                    "largest"
                };
                let terms: Vec<&Term> = terms.iter().map(|term| &**term).collect();
                return Err(VmError::native(if term::is_linear(&terms) {
                    format!("{objective} has no {best} value under the constraints")
                } else {
                    format!(
                        "Z3 found no {best} value of {objective}, which may have none: it can't always optimize where terms are multiplied or divided by terms"
                    )
                }));
            }
            Ok(Value::option(Some(opaque(SymModel(session.model()?)))))
        }
        Outcome::Unsat => Ok(Value::None),
    }
}

/// The positions of the `constraints` that can't all hold together, and
/// without any one of which the rest can, in order: none if they can all
/// hold at once. Each constraint is tracked by a boolean `t{i}` that implies
/// it, which Z3's core names; Z3's core is then shrunk by leaving out each
/// constraint in turn and keeping it out if the rest still can't hold.
fn unsat_core(constraints: &[Rc<Term>]) -> Result<Vec<usize>, VmError> {
    if constraints.is_empty() {
        return Ok(Vec::new());
    }
    let mut session = Session::start()?;
    session.command("(set-option :produce-unsat-cores true)")?;
    session.share(constraints)?;
    for (i, constraint) in constraints.iter().enumerate() {
        let constraint = session.term(constraint)?;
        session.command(&format!("(declare-const t{i} Bool)"))?;
        session.command(&format!("(assert (=> t{i} {constraint}))"))?;
    }
    let tracker = |i: &usize| format!("t{i}");
    let all: Vec<usize> = (0..constraints.len()).collect();

    let mut core: Vec<usize> = match session.check(&all.iter().map(tracker).collect::<Vec<_>>())? {
        Outcome::Sat => return Ok(Vec::new()),
        Outcome::Unsat => session
            .unsat_core()?
            .iter()
            .filter_map(|name| name.strip_prefix('t')?.parse().ok())
            .collect(),
    };
    core.sort_unstable();

    let mut i = 0;
    while i < core.len() {
        let rest: Vec<String> = core
            .iter()
            .enumerate()
            .filter(|(j, _)| *j != i)
            .map(|(_, k)| tracker(k))
            .collect();
        match session.check(&rest)? {
            Outcome::Unsat => {
                core.remove(i);
            }
            Outcome::Sat => i += 1,
        }
    }
    Ok(core)
}

/// The `Int` that `int` is, or an error if it doesn't fit 64 bits, as an
/// `Int` operation that overflows is.
fn int_value_of(int: &BigInt) -> Result<Value, VmError> {
    int.to_i64().map(Value::Int).ok_or_else(|| {
        VmError::native(format!(
            "the term's value {int} doesn't fit an Int, which holds 64 bits: read the value of `to_real(term)`, a Number, for an integer of any size"
        ))
    })
}
