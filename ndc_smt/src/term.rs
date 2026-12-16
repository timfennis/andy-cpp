//! Terms as a tree Andy C++ builds itself: `x + 1 > y` is
//! `App(Gt, [App(Add, [x, 1]), y])`. A term prints as SMT-LIB, the text a
//! solver reads, and a model gives it a value without a solver.

use std::fmt;
use std::hash::{Hash, Hasher};
use std::rc::Rc;

use ndc_core::collections::{HashMap, HashSet, WideHasher};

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

/// Where the sort of an application comes from.
enum OpSort {
    /// It's always this sort, as a comparison's is `Bool`.
    Fixed(Sort),
    /// It's the sort of the argument at this position, as a sum's is.
    Of(usize),
}

impl Op {
    fn sort(self) -> OpSort {
        match self {
            Self::Eq
            | Self::Distinct
            | Self::Lt
            | Self::Le
            | Self::Gt
            | Self::Ge
            | Self::And
            | Self::Or
            | Self::Xor
            | Self::Not
            | Self::Implies => OpSort::Fixed(Sort::Bool),
            Self::Div | Self::ToReal => OpSort::Fixed(Sort::Real),
            Self::IntDiv | Self::Mod => OpSort::Fixed(Sort::Int),
            Self::Add | Self::Sub | Self::Mul | Self::Neg => OpSort::Of(0),
            Self::Ite => OpSort::Of(1),
        }
    }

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

/// A term. A part may be used many times, as `t` is in `t * t`, and a term
/// may be as deep as a program makes it: every walk over one, through
/// [`Term::parts`] or [`Term::eval`]'s own stack, takes neither a deeper
/// stack for a deeper term nor more time for a part used more often.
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

/// Where a part of a term is, which tells two parts apart however alike
/// they are.
fn address(term: &Term) -> *const Term {
    std::ptr::from_ref(term)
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

    /// The parts of the term, each once however often it's used, each
    /// after its own parts, and the term itself last: `t * t` with `t = x +
    /// 1` is `x`, `1`, `t` and `t * t`.
    fn parts(&self) -> Vec<&Self> {
        parts_of(&[self], &HashMap::default())
    }

    /// The sort of the term's values.
    pub fn sort(&self) -> Sort {
        let mut term = self;
        loop {
            match term {
                Self::Var(var) => return var.sort,
                Self::Int(_) => return Sort::Int,
                Self::Real(_) => return Sort::Real,
                Self::Bool(_) => return Sort::Bool,
                Self::App(op, args) => match op.sort() {
                    OpSort::Fixed(sort) => return sort,
                    OpSort::Of(i) => term = &args[i],
                },
            }
        }
    }

    /// Every variable in the term, once each, in the order they first occur,
    /// but for those only inside its parts that have `names`.
    pub fn vars<'a>(&'a self, names: &HashMap<*const Self, String>) -> Vec<&'a Var> {
        let mut seen = HashSet::default();
        parts_of(&[self], names)
            .into_iter()
            .filter_map(|part| match part {
                Self::Var(var) if seen.insert(var) => Some(var),
                _ => None,
            })
            .collect()
    }

    /// Writes the term as SMT-LIB, with `name` writing each variable and
    /// its parts that have `names` written as those. Another part used more
    /// than once, as `t` in `t * t`, is written once, in a `let`, under a
    /// name no variable has: `(let ((t0 (+ x 1))) (* t0 t0))`.
    pub fn write_smt(
        &self,
        f: &mut impl fmt::Write,
        name: &impl Fn(&Var, &mut dyn fmt::Write) -> fmt::Result,
        names: &HashMap<*const Self, String>,
    ) -> fmt::Result {
        let shared = shared_parts(&[self], names);
        if shared.is_empty() {
            return self.write_part(f, name, names);
        }
        // What the variables and named parts are written as, which a `let`
        // can't be named.
        let mut taken: HashSet<String> = names.values().cloned().collect();
        for var in self.vars(names) {
            let mut written = String::new();
            name(var, &mut written)?;
            taken.insert(written);
        }
        let mut free = (0..)
            .map(|i| format!("t{i}"))
            .filter(|t| !taken.contains(t));
        // Each is named after the parts it's made of.
        let mut names = names.clone();
        for (part, _) in &shared {
            let let_name = free.next().expect("there are always free names");
            write!(f, "(let (({let_name} ")?;
            part.write_part(f, name, &names)?;
            write!(f, ")) ")?;
            names.insert(address(part), let_name);
        }
        self.write_part(f, name, &names)?;
        for _ in 0..shared.len() {
            write!(f, ")")?;
        }
        Ok(())
    }

    /// Writes the term, and its parts that have `names` as those names, the
    /// term itself too if it has one.
    fn write_part(
        &self,
        f: &mut impl fmt::Write,
        name: &impl Fn(&Var, &mut dyn fmt::Write) -> fmt::Result,
        names: &HashMap<*const Self, String>,
    ) -> fmt::Result {
        enum Step<'a> {
            Part(&'a Term),
            Space,
            Close,
        }
        let mut steps = vec![Step::Part(self)];
        while let Some(step) = steps.pop() {
            let part = match step {
                Step::Part(part) => part,
                Step::Space => {
                    write!(f, " ")?;
                    continue;
                }
                Step::Close => {
                    write!(f, ")")?;
                    continue;
                }
            };
            if let Some(part_name) = names.get(&address(part)) {
                write!(f, "{part_name}")?;
                continue;
            }
            match part {
                Self::Var(var) => name(var, f)?,
                Self::Int(int) if int.is_negative() => write!(f, "(- {})", -int)?,
                Self::Int(int) => write!(f, "{int}")?,
                Self::Real(real) => write_real(f, real)?,
                Self::Bool(bool) => write!(f, "{bool}")?,
                Self::App(op, args) => {
                    write!(f, "({}", op.symbol())?;
                    steps.push(Step::Close);
                    for arg in args.iter().rev() {
                        steps.push(Step::Part(arg));
                        steps.push(Step::Space);
                    }
                }
            }
        }
        Ok(())
    }

    /// The value of the term where each variable has the value `value`
    /// gives it. Only the parts that decide it are evaluated, as SMT-LIB
    /// gives them their values: `ite(y == 0, 0, x \ y)` where `y` is 0
    /// never divides by it, nor does `(y != 0) & (x \ y > 1)`.
    pub fn eval(
        &self,
        value: &impl Fn(&Var) -> Result<Literal, String>,
    ) -> Result<Literal, String> {
        let mut values: HashMap<*const Self, Literal> = HashMap::default();
        // A part to evaluate, and the position of its first argument that may
        // not have a value yet.
        let mut stack = vec![(self, 0)];
        while let Some((part, from)) = stack.pop() {
            if values.contains_key(&address(part)) {
                continue;
            }
            let literal = match part {
                Self::Var(var) => value(var)?,
                Self::Int(int) => Literal::Int(int.clone()),
                Self::Real(real) => Literal::Real(real.clone()),
                Self::Bool(bool) => Literal::Bool(*bool),
                Self::App(op, args) => match step(*op, args, from, &values)? {
                    Step::Value(literal) => literal,
                    Step::Need(i) => {
                        stack.push((part, i));
                        stack.push((&*args[i], 0));
                        continue;
                    }
                },
            };
            values.insert(address(part), literal);
        }
        Ok(values
            .remove(&address(self))
            .expect("a term has a value once its walk is done"))
    }
}

/// The parts of the `roots`, each once however often it's used, each after
/// its own parts, and each root after its parts. A part that has `names`
/// is left out, with its own parts, as it's written by its name, even a
/// root.
fn parts_of<'a>(roots: &[&'a Term], names: &HashMap<*const Term, String>) -> Vec<&'a Term> {
    let mut parts = Vec::new();
    let mut seen = HashSet::default();
    // A part, and whether its own parts are listed already.
    let mut stack: Vec<(&Term, bool)> = roots.iter().rev().map(|&root| (root, false)).collect();
    while let Some((part, ready)) = stack.pop() {
        if ready {
            parts.push(part);
            continue;
        }
        if !seen.insert(address(part)) || names.contains_key(&address(part)) {
            continue;
        }
        stack.push((part, true));
        if let Term::App(_, args) = part {
            stack.extend(args.iter().rev().map(|arg| (&**arg, false)));
        }
    }
    parts
}

/// The applications among the parts of the `roots` that are used more than
/// once, a root counting as a use, with their sorts, each after the parts
/// it's made of: what to write once and name. A part that has `names`
/// already, and what's inside it, isn't one.
pub fn shared_parts<'a>(
    roots: &[&'a Term],
    names: &HashMap<*const Term, String>,
) -> Vec<(&'a Term, Sort)> {
    let parts = parts_of(roots, names);
    let mut uses: HashMap<*const Term, usize> = HashMap::default();
    for &root in roots {
        *uses.entry(address(root)).or_default() += 1;
    }
    for part in &parts {
        if let Term::App(_, args) = part {
            for arg in args {
                *uses.entry(Rc::as_ptr(arg)).or_default() += 1;
            }
        }
    }
    let mut sorts: HashMap<*const Term, Sort> = HashMap::default();
    let mut shared = Vec::new();
    for part in parts {
        let sort = match part {
            Term::App(op, args) => match op.sort() {
                OpSort::Fixed(sort) => sort,
                OpSort::Of(i) => sorts
                    .get(&Rc::as_ptr(&args[i]))
                    .copied()
                    .unwrap_or_else(|| args[i].sort()),
            },
            other => other.sort(),
        };
        sorts.insert(address(part), sort);
        if matches!(part, Term::App(..)) && uses[&address(part)] > 1 {
            shared.push((part, sort));
        }
    }
    shared
}

/// Whether the `terms` are linear: no product of two terms with variables
/// in them, and no division by one. Z3 decides and optimizes linear
/// arithmetic completely, but not the rest.
pub fn is_linear(terms: &[&Term]) -> bool {
    let mut has_vars: HashMap<*const Term, bool> = HashMap::default();
    for part in parts_of(terms, &HashMap::default()) {
        let var_args =
            |args: &[Rc<Term>]| args.iter().filter(|arg| has_vars[&Rc::as_ptr(arg)]).count();
        let vars = match part {
            Term::Var(_) => true,
            Term::Int(_) | Term::Real(_) | Term::Bool(_) => false,
            Term::App(op, args) => {
                let nonlinear = match op {
                    Op::Mul => var_args(args) > 1,
                    Op::Div | Op::IntDiv | Op::Mod => has_vars[&Rc::as_ptr(&args[1])],
                    _ => false,
                };
                if nonlinear {
                    return false;
                }
                var_args(args) > 0
            }
        };
        has_vars.insert(address(part), vars);
    }
    true
}

/// What evaluating an application takes next.
enum Step {
    /// Its value.
    Value(Literal),
    /// The value of its argument at this position first.
    Need(usize),
}

/// The next step of evaluating `op` of `args`, where `values` has the
/// values found so far and every argument before position `from` that's
/// needed has one. `ite` needs its condition and then only the branch it
/// picks, and `and`, `or` and `=>` stop at the argument that settles them;
/// every other operation needs all of its arguments.
fn step(
    op: Op,
    args: &[Rc<Term>],
    from: usize,
    values: &HashMap<*const Term, Literal>,
) -> Result<Step, String> {
    let value = |i: usize| values.get(&Rc::as_ptr(&args[i]));
    let bool = |i: usize| match value(i) {
        Some(Literal::Bool(bool)) => Some(*bool),
        Some(other) => unreachable!("internal error: {op:?} of {other}"),
        None => None,
    };
    // The value of the first argument from `from` on that's `settles`, or
    // of all of them when none is.
    let until = |settles: bool| {
        for i in from..args.len() {
            match bool(i) {
                None => return Step::Need(i),
                Some(b) if b == settles => return Step::Value(Literal::Bool(settles)),
                Some(_) => {}
            }
        }
        Step::Value(Literal::Bool(!settles))
    };
    Ok(match op {
        Op::Ite => match bool(0) {
            None => Step::Need(0),
            Some(condition) => {
                let picked = if condition { 1 } else { 2 };
                value(picked).map_or(Step::Need(picked), |literal| Step::Value(literal.clone()))
            }
        },
        Op::And => until(false),
        Op::Or => until(true),
        Op::Implies => match bool(0) {
            None => Step::Need(0),
            Some(false) => Step::Value(Literal::Bool(true)),
            Some(true) => bool(1).map_or(Step::Need(1), |b| Step::Value(Literal::Bool(b))),
        },
        _ => match (from..args.len()).find(|&i| value(i).is_none()) {
            Some(i) => Step::Need(i),
            None => Step::Value(apply(
                op,
                &args
                    .iter()
                    .map(|arg| values[&Rc::as_ptr(arg)].clone())
                    .collect::<Vec<_>>(),
            )?),
        },
    })
}

/// The value of `op` on the values `args`.
fn apply(op: Op, args: &[Literal]) -> Result<Literal, String> {
    use Literal as L;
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
    let division_by_zero =
        || Err("a model's value divides by zero, which SMT-LIB leaves to the solver".to_string());
    Ok(match op {
        Op::Add => fold(|a, b| a + b, |a, b| a + b),
        Op::Sub => fold(|a, b| a - b, |a, b| a - b),
        Op::Mul => fold(|a, b| a * b, |a, b| a * b),
        Op::Neg => match args {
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
            L::Int(if op == Op::IntDiv {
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
        Op::Xor => L::Bool(bools().into_iter().fold(false, |a, b| a ^ b)),
        Op::Not => L::Bool(!bools()[0]),
        // `step` evaluates these, looking only at the arguments that decide them.
        Op::And | Op::Or | Op::Implies | Op::Ite => {
            unreachable!("internal error: {op:?} is evaluated a step at a time")
        }
    })
}

/// Two terms are equal when they're the same tree, whichever parts they
/// share.
impl PartialEq for Term {
    fn eq(&self, other: &Self) -> bool {
        let mut pairs = vec![(self, other)];
        let mut compared = HashSet::default();
        while let Some((a, b)) = pairs.pop() {
            if std::ptr::eq(a, b) || !compared.insert((address(a), address(b))) {
                continue;
            }
            let same = match (a, b) {
                (Self::Var(x), Self::Var(y)) => x == y,
                (Self::Int(x), Self::Int(y)) => x == y,
                (Self::Real(x), Self::Real(y)) => x == y,
                (Self::Bool(x), Self::Bool(y)) => x == y,
                (Self::App(x, xs), Self::App(y, ys)) => {
                    pairs.extend(xs.iter().zip(ys).map(|(x, y)| (&**x, &**y)));
                    x == y && xs.len() == ys.len()
                }
                _ => false,
            };
            if !same {
                return false;
            }
        }
        true
    }
}

impl Eq for Term {}

/// The hash of the tree, made of the hashes of its parts, each made once.
/// Each is 128 bits from a [`WideHasher`], as a `pure fn`'s cache keeps a
/// term's hash in place of the term: a part's hash is all its parent sees
/// of it.
impl Hash for Term {
    fn hash<H: Hasher>(&self, state: &mut H) {
        let mut hashes: HashMap<*const Self, u128> = HashMap::default();
        for part in self.parts() {
            let mut hasher = WideHasher::default();
            std::mem::discriminant(part).hash(&mut hasher);
            match part {
                Self::Var(var) => var.hash(&mut hasher),
                Self::Int(int) => int.hash(&mut hasher),
                Self::Real(real) => real.hash(&mut hasher),
                Self::Bool(bool) => bool.hash(&mut hasher),
                Self::App(op, args) => {
                    op.hash(&mut hasher);
                    for arg in args {
                        hasher.write_u128(hashes[&Rc::as_ptr(arg)]);
                    }
                }
            }
            hashes.insert(address(part), hasher.finish128());
        }
        state.write_u128(hashes[&address(self)]);
    }
}

/// Drops the parts nothing else holds one by one, so a deep term doesn't
/// take a deep stack to drop.
impl Drop for Term {
    fn drop(&mut self) {
        let Self::App(_, args) = self else {
            return;
        };
        let mut pending = std::mem::take(args);
        while let Some(arg) = pending.pop() {
            if let Ok(mut part) = Rc::try_unwrap(arg)
                && let Self::App(_, args) = &mut part
            {
                pending.append(args);
            }
        }
    }
}

impl fmt::Debug for Term {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{self}")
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
        self.write_smt(
            f,
            &|var: &Var, f: &mut dyn fmt::Write| write_symbol(f, &var.name),
            &HashMap::default(),
        )
    }
}

#[cfg(test)]
mod tests {
    use super::{Op, Sort, Term, is_linear};

    /// Whether Z3 optimizes a term completely decides which error an
    /// objective it doesn't reach gets, and what Z3 manages beyond linear
    /// terms differs from one version to the next, so this is tested here
    /// rather than with a program.
    #[test]
    fn a_product_or_division_of_terms_with_variables_is_not_linear() {
        let x = Term::var(Sort::Int, "x");
        let y = Term::var(Sort::Int, "y");
        let linear = [
            Term::app(Op::Add, vec![x.clone(), y.clone()]),
            Term::app(Op::Mul, vec![Term::int(3), x.clone()]),
            Term::app(Op::IntDiv, vec![x.clone(), Term::int(2)]),
            Term::app(
                Op::Mul,
                vec![
                    Term::app(Op::Add, vec![Term::int(1), Term::int(2)]),
                    x.clone(),
                ],
            ),
        ];
        for term in &linear {
            assert!(is_linear(&[term]), "{term}");
        }
        let x_squared = Term::app(Op::Mul, vec![x.clone(), x.clone()]);
        let nonlinear = [
            Term::app(Op::Mul, vec![x.clone(), y.clone()]),
            Term::app(Op::IntDiv, vec![Term::int(2), x.clone()]),
            Term::app(Op::Mod, vec![y.clone(), x.clone()]),
            Term::app(Op::Add, vec![x_squared, y.clone()]),
        ];
        for term in &nonlinear {
            assert!(!is_linear(&[term]), "{term}");
        }
    }
}
