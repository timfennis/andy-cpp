//! Terms as a tree Andy C++ builds itself: `x + 1 > y` is
//! `App(Gt, [App(Add, [x, 1]), y])`. A term prints as SMT-LIB, the text a
//! solver reads, and a model gives it a value without a solver.

use std::fmt;
use std::rc::Rc;

use num::traits::Euclid;
use num::{BigInt, BigRational, Signed, Zero};

/// What a term stands for: an integer, a real (an exact rational) or a
/// boolean.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Sort {
    Int,
    Real,
    Bool,
}

impl Sort {
    pub fn smt_name(self) -> &'static str {
        match self {
            Self::Int => "Int",
            Self::Real => "Real",
            Self::Bool => "Bool",
        }
    }
}

/// A variable: its name and its sort. An integer and a real variable with
/// one name are two variables.
#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub struct Var {
    pub sort: Sort,
    pub name: Rc<str>,
}

/// An operation of SMT-LIB's integers, reals and booleans.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Op {
    Add,
    Sub,
    Mul,
    /// Exact division of reals.
    Div,
    /// Euclidean division of integers: the remainder is never negative.
    IntDiv,
    Mod,
    Neg,
    ToReal,
    Eq,
    Distinct,
    Lt,
    Le,
    Gt,
    Ge,
    And,
    Or,
    Xor,
    Not,
    Implies,
    Ite,
}

impl Op {
    fn symbol(self) -> &'static str {
        match self {
            Self::Add => "+",
            Self::Sub | Self::Neg => "-",
            Self::Mul => "*",
            Self::Div => "/",
            Self::IntDiv => "div",
            Self::Mod => "mod",
            Self::ToReal => "to_real",
            Self::Eq => "=",
            Self::Distinct => "distinct",
            Self::Lt => "<",
            Self::Le => "<=",
            Self::Gt => ">",
            Self::Ge => ">=",
            Self::And => "and",
            Self::Or => "or",
            Self::Xor => "xor",
            Self::Not => "not",
            Self::Implies => "=>",
            Self::Ite => "ite",
        }
    }
}

#[derive(PartialEq, Eq, Hash, Debug)]
pub enum Term {
    Var(Var),
    Int(BigInt),
    Real(BigRational),
    Bool(bool),
    App(Op, Vec<Rc<Self>>),
}

/// The value of a term in a model.
#[derive(Clone, PartialEq, Eq, Hash, Debug)]
pub enum Literal {
    Int(BigInt),
    Real(BigRational),
    Bool(bool),
}

impl Literal {
    /// The value a variable that nothing constrains takes.
    pub fn default_of(sort: Sort) -> Self {
        match sort {
            Sort::Int => Self::Int(BigInt::zero()),
            Sort::Real => Self::Real(BigRational::zero()),
            Sort::Bool => Self::Bool(false),
        }
    }
}

impl fmt::Display for Literal {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Int(int) => write!(f, "{int}"),
            Self::Real(real) => write!(f, "{real}"),
            Self::Bool(bool) => write!(f, "{bool}"),
        }
    }
}

impl Term {
    pub fn var(sort: Sort, name: &str) -> Rc<Self> {
        Rc::new(Self::Var(Var {
            sort,
            name: name.into(),
        }))
    }

    pub fn int(int: impl Into<BigInt>) -> Rc<Self> {
        Rc::new(Self::Int(int.into()))
    }

    pub fn real(real: BigRational) -> Rc<Self> {
        Rc::new(Self::Real(real))
    }

    pub fn bool(bool: bool) -> Rc<Self> {
        Rc::new(Self::Bool(bool))
    }

    pub fn app(op: Op, args: Vec<Rc<Self>>) -> Rc<Self> {
        Rc::new(Self::App(op, args))
    }

    /// The conjunction of `terms`: `true` for none, the term itself for one.
    pub fn and(mut terms: Vec<Rc<Self>>) -> Rc<Self> {
        match terms.len() {
            0 => Self::bool(true),
            1 => terms.pop().expect("one term"),
            _ => Self::app(Op::And, terms),
        }
    }

    /// The disjunction of `terms`: `false` for none, the term itself for one.
    pub fn or(mut terms: Vec<Rc<Self>>) -> Rc<Self> {
        match terms.len() {
            0 => Self::bool(false),
            1 => terms.pop().expect("one term"),
            _ => Self::app(Op::Or, terms),
        }
    }

    /// That no two of `terms` are equal: `true` for fewer than two.
    pub fn distinct(terms: Vec<Rc<Self>>) -> Rc<Self> {
        if terms.len() < 2 {
            Self::bool(true)
        } else {
            Self::app(Op::Distinct, terms)
        }
    }

    /// Every variable in the term, once each, in the order they first occur.
    pub fn collect_vars(&self, vars: &mut Vec<Var>) {
        match self {
            Self::Var(var) => {
                if !vars.contains(var) {
                    vars.push(var.clone());
                }
            }
            Self::App(_, args) => {
                for arg in args {
                    arg.collect_vars(vars);
                }
            }
            Self::Int(_) | Self::Real(_) | Self::Bool(_) => {}
        }
    }

    /// Writes the term as SMT-LIB, with `name` writing each variable.
    pub fn write_smt(
        &self,
        f: &mut impl fmt::Write,
        name: &impl Fn(&Var, &mut dyn fmt::Write) -> fmt::Result,
    ) -> fmt::Result {
        match self {
            Self::Var(var) => name(var, f),
            Self::Int(int) if int.is_negative() => write!(f, "(- {})", -int),
            Self::Int(int) => write!(f, "{int}"),
            Self::Real(real) => write_real(f, real),
            Self::Bool(bool) => write!(f, "{bool}"),
            Self::App(op, args) => {
                write!(f, "({}", op.symbol())?;
                for arg in args {
                    write!(f, " ")?;
                    arg.write_smt(f, name)?;
                }
                write!(f, ")")
            }
        }
    }

    /// The value of the term where each variable has the value `value`
    /// gives it.
    pub fn eval(
        &self,
        value: &impl Fn(&Var) -> Result<Literal, String>,
    ) -> Result<Literal, String> {
        use Literal as L;
        let Self::App(op, args) = self else {
            return Ok(match self {
                Self::Var(var) => value(var)?,
                Self::Int(int) => L::Int(int.clone()),
                Self::Real(real) => L::Real(real.clone()),
                Self::Bool(bool) => L::Bool(*bool),
                Self::App(..) => unreachable!(),
            });
        };
        let args = args
            .iter()
            .map(|arg| arg.eval(value))
            .collect::<Result<Vec<_>, _>>()?;
        let sort_error = || -> ! { unreachable!("internal error: {op:?} of {args:?}") };
        let ints = || -> Vec<&BigInt> {
            args.iter()
                .map(|arg| match arg {
                    L::Int(int) => int,
                    _ => sort_error(),
                })
                .collect()
        };
        let reals = || -> Vec<&BigRational> {
            args.iter()
                .map(|arg| match arg {
                    L::Real(real) => real,
                    _ => sort_error(),
                })
                .collect()
        };
        let bools = || -> Vec<bool> {
            args.iter()
                .map(|arg| match arg {
                    L::Bool(bool) => *bool,
                    _ => sort_error(),
                })
                .collect()
        };
        let is_int = matches!(args.first(), Some(L::Int(_)));
        // Folds the numbers left to right with `int` or `real`.
        let fold = |int: fn(BigInt, &BigInt) -> BigInt,
                    real: fn(BigRational, &BigRational) -> BigRational| {
            if is_int {
                let ints = ints();
                L::Int(ints[1..].iter().fold(ints[0].clone(), |a, b| int(a, b)))
            } else {
                let reals = reals();
                L::Real(reals[1..].iter().fold(reals[0].clone(), |a, b| real(a, b)))
            }
        };
        // Compares each pair of neighbours with `holds`.
        let chain = |holds: fn(std::cmp::Ordering) -> bool| {
            L::Bool(if is_int {
                ints().windows(2).all(|w| holds(w[0].cmp(w[1])))
            } else {
                reals().windows(2).all(|w| holds(w[0].cmp(w[1])))
            })
        };
        let division_by_zero = || {
            Err("a model's value divides by zero, which SMT-LIB leaves to the solver".to_string())
        };
        Ok(match op {
            Op::Add => fold(|a, b| a + b, |a, b| a + b),
            Op::Sub => fold(|a, b| a - b, |a, b| a - b),
            Op::Mul => fold(|a, b| a * b, |a, b| a * b),
            Op::Neg => match &args[..] {
                [L::Int(int)] => L::Int(-int),
                [L::Real(real)] => L::Real(-real),
                _ => sort_error(),
            },
            Op::Div => {
                let reals = reals();
                if reals[1].is_zero() {
                    return division_by_zero();
                }
                L::Real(reals[0] / reals[1])
            }
            Op::IntDiv | Op::Mod => {
                let ints = ints();
                if ints[1].is_zero() {
                    return division_by_zero();
                }
                L::Int(if *op == Op::IntDiv {
                    ints[0].div_euclid(ints[1])
                } else {
                    ints[0].rem_euclid(ints[1])
                })
            }
            Op::ToReal => L::Real(BigRational::from_integer(ints()[0].clone())),
            Op::Eq => L::Bool(args.windows(2).all(|w| w[0] == w[1])),
            Op::Distinct => L::Bool(
                args.iter()
                    .enumerate()
                    .all(|(i, a)| args[i + 1..].iter().all(|b| a != b)),
            ),
            Op::Lt => chain(|o| o.is_lt()),
            Op::Le => chain(|o| o.is_le()),
            Op::Gt => chain(|o| o.is_gt()),
            Op::Ge => chain(|o| o.is_ge()),
            Op::And => L::Bool(bools().into_iter().all(|b| b)),
            Op::Or => L::Bool(bools().into_iter().any(|b| b)),
            Op::Xor => L::Bool(bools().into_iter().fold(false, |a, b| a ^ b)),
            Op::Not => L::Bool(!bools()[0]),
            Op::Implies => {
                let bools = bools();
                L::Bool(!bools[0] || bools[1])
            }
            Op::Ite => match &args[..] {
                [L::Bool(condition), then, otherwise] => {
                    if *condition {
                        then.clone()
                    } else {
                        otherwise.clone()
                    }
                }
                _ => sort_error(),
            },
        })
    }
}

/// Writes a variable's name as a symbol: bare when it's letters, digits and
/// `_`, and between `|`s when it isn't.
pub fn write_symbol(f: &mut dyn fmt::Write, name: &str) -> fmt::Result {
    let bare = name.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
        && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_');
    if bare {
        write!(f, "{name}")
    } else {
        write!(f, "|{name}|")
    }
}

/// Writes a real as SMT-LIB writes one: `2.0`, `(/ 1.0 3.0)`, `(- 2.0)`.
fn write_real(f: &mut impl fmt::Write, real: &BigRational) -> fmt::Result {
    if real.is_negative() {
        write!(f, "(- ")?;
        write_real(f, &-real)?;
        return write!(f, ")");
    }
    if real.is_integer() {
        write!(f, "{}.0", real.numer())
    } else {
        write!(f, "(/ {}.0 {}.0)", real.numer(), real.denom())
    }
}

impl fmt::Display for Term {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.write_smt(f, &|var: &Var, f: &mut dyn fmt::Write| {
            write_symbol(f, &var.name)
        })
    }
}
