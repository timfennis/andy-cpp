//! A conversation with a `z3` process in SMT-LIB: the terms go in as
//! `(assert ...)`, `(check-sat)` comes back `sat` or `unsat`, and
//! `(get-value ...)` gives the values of a model. Nothing links to Z3, so
//! Andy C++ builds without it, and a program needs it only when it solves.
//!
//! The variables are named `v0`, `v1` and so on in what the solver reads,
//! whatever a program called them, so no name can clash with SMT-LIB's own.

use std::fmt;
use std::hash::{Hash, Hasher};
use std::io::{self, BufReader, BufWriter, Write};
use std::process::{Child, ChildStdin, ChildStdout, Command, Stdio};
use std::rc::Rc;

use ndc_core::collections::HashMap;
use ndc_vm::error::VmError;

use super::sexp::{self, Sexp};
use super::term::{self, Literal, Sort, Term, Var, write_symbol};

/// The program that solves.
const SOLVER: &str = "z3";

/// Values for variables: the answer to constraints that can all hold.
#[derive(Debug, Default)]
pub struct Model {
    values: Vec<(Var, ModelValue)>,
    /// Where each variable's value is in `values`.
    positions: HashMap<Var, usize>,
}

impl PartialEq for Model {
    fn eq(&self, other: &Self) -> bool {
        self.values == other.values
    }
}

impl Eq for Model {}

impl Hash for Model {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.values.hash(state);
    }
}

#[derive(PartialEq, Eq, Hash, Debug)]
enum ModelValue {
    Known(Literal),
    /// A value Andy C++ can't hold, such as the square root of 2, as Z3
    /// wrote it: an error only for a term that needs it.
    Foreign(String),
}

impl fmt::Display for ModelValue {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Known(literal) => write!(f, "{literal}"),
            Self::Foreign(text) => write!(f, "{text}"),
        }
    }
}

impl Model {
    /// The value of `term` in the model. A variable the model doesn't have,
    /// as one that wasn't in what was solved, takes `0`, `0.0` or `false`.
    pub fn eval(&self, term: &Term) -> Result<Literal, VmError> {
        term.eval(
            &|var| match self.positions.get(var).map(|&i| &self.values[i].1) {
                None => Ok(Literal::default_of(var.sort)),
                Some(ModelValue::Known(literal)) => Ok(literal.clone()),
                Some(ModelValue::Foreign(text)) => Err(format!(
                    "Z3 gave {} the value {text}, which isn't a {} Andy C++ can hold",
                    var.name,
                    match var.sort {
                        Sort::Int => "integer",
                        Sort::Real => "rational",
                        Sort::Bool => "boolean",
                    }
                )),
            },
        )
        .map_err(VmError::native)
    }
}

impl fmt::Display for Model {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{{")?;
        for (i, (var, value)) in self.values.iter().enumerate() {
            if i > 0 {
                write!(f, ", ")?;
            }
            write_symbol(f, &var.name)?;
            write!(f, ": {value}")?;
        }
        write!(f, "}}")
    }
}

pub enum Outcome {
    Sat,
    Unsat,
}

pub struct Session {
    child: Child,
    input: BufWriter<ChildStdin>,
    output: BufReader<ChildStdout>,
    /// Every variable declared so far: `vars[i]` is `v{i}`.
    vars: Vec<Var>,
    names: HashMap<Var, usize>,
    /// The parts of terms named so far, by where they are, and their
    /// names.
    defined: HashMap<*const Term, String>,
    /// The terms the defined parts are in, kept so that where each part is
    /// still tells it apart.
    kept: Vec<Rc<Term>>,
}

impl Session {
    /// Starts the solver, which has to be on `PATH`.
    pub fn start() -> Result<Self, VmError> {
        let mut child = Command::new(SOLVER)
            .arg("-in")
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .map_err(|error| {
                VmError::native(if error.kind() == io::ErrorKind::NotFound {
                    format!(
                        "solving needs Z3, and there's no `{SOLVER}` program on PATH: install Z3 to solve constraints"
                    )
                } else {
                    format!("couldn't start `{SOLVER}`: {error}")
                })
            })?;
        let input = BufWriter::new(child.stdin.take().expect("stdin is piped"));
        let output = BufReader::new(child.stdout.take().expect("stdout is piped"));
        Ok(Self {
            child,
            input,
            output,
            vars: Vec::new(),
            names: HashMap::default(),
            defined: HashMap::default(),
            kept: Vec::new(),
        })
    }

    /// Sends a command that has no answer.
    pub fn command(&mut self, command: &str) -> Result<(), VmError> {
        writeln!(self.input, "{command}").map_err(|error| lost(&error))
    }

    /// Names the parts the `terms` share, each once, so that each term
    /// written after it names them: constraints that share parts, as sums
    /// of the first few of many variables do, take as long to send and
    /// solve as their parts, not as each written out on its own. A name is
    /// a constant asserted equal to its part: Z3 expands a `define-fun`
    /// into every assertion that uses it.
    pub fn share(&mut self, terms: &[Rc<Term>]) -> Result<(), VmError> {
        let roots: Vec<&Term> = terms.iter().map(|term| &**term).collect();
        for (part, sort) in term::shared_parts(&roots, &self.defined) {
            let body = self.term(part)?;
            let name = format!("s{}", self.defined.len());
            self.command(&format!("(declare-const {name} {})", sort.smt_name()))?;
            self.command(&format!("(assert (= {name} {body}))"))?;
            self.defined.insert(std::ptr::from_ref(part), name);
        }
        self.kept.extend(terms.iter().cloned());
        Ok(())
    }

    /// The term as the solver reads it, declaring its variables that aren't
    /// yet.
    pub fn term(&mut self, term: &Term) -> Result<String, VmError> {
        for var in term.vars(&self.defined) {
            if !self.names.contains_key(var) {
                let index = self.vars.len();
                self.command(&format!("(declare-const v{index} {})", var.sort.smt_name()))?;
                self.names.insert(var.clone(), index);
                self.vars.push(var.clone());
            }
        }
        let mut text = String::new();
        term.write_smt(
            &mut text,
            &|var: &Var, f: &mut dyn fmt::Write| write!(f, "v{}", self.names[var]),
            &self.defined,
        )
        .expect("writing to a String can't fail");
        Ok(text)
    }

    pub fn assert(&mut self, term: &Term) -> Result<(), VmError> {
        let term = self.term(term)?;
        self.command(&format!("(assert {term})"))
    }

    /// Whether what's asserted can hold, with each of the `assumptions`,
    /// boolean constants, true as well.
    pub fn check(&mut self, assumptions: &[String]) -> Result<Outcome, VmError> {
        if assumptions.is_empty() {
            self.command("(check-sat)")?;
        } else {
            self.command(&format!("(check-sat-assuming ({}))", assumptions.join(" ")))?;
        }
        match self.answer()?.atom() {
            Some("sat") => Ok(Outcome::Sat),
            Some("unsat") => Ok(Outcome::Unsat),
            Some("unknown") => {
                self.command("(get-info :reason-unknown)")?;
                let reason = self.answer()?;
                Err(VmError::native(format!(
                    "Z3 couldn't decide the constraints: {reason}"
                )))
            }
            _ => Err(VmError::native("Z3 gave an answer that isn't sat or unsat")),
        }
    }

    /// The values of the last check that was sat, for every variable
    /// declared.
    pub fn model(&mut self) -> Result<Model, VmError> {
        if self.vars.is_empty() {
            return Ok(Model::default());
        }
        let names: Vec<String> = (0..self.vars.len()).map(|i| format!("v{i}")).collect();
        self.command(&format!("(get-value ({}))", names.join(" ")))?;
        let Sexp::List(pairs) = self.answer()? else {
            return Err(VmError::native("Z3 gave a model that isn't a list"));
        };
        if pairs.len() != self.vars.len() {
            return Err(VmError::native("Z3 gave a model for other variables"));
        }
        let values = self
            .vars
            .iter()
            .zip(&pairs)
            .map(|(var, pair)| {
                let Sexp::List(pair) = pair else {
                    return Err(VmError::native(format!("Z3 gave {pair} for a value")));
                };
                let [_, value] = &pair[..] else {
                    return Err(VmError::native("Z3 gave a value that isn't a pair"));
                };
                let literal = match var.sort {
                    Sort::Int => value.int().map(Literal::Int),
                    Sort::Real => value.rational().map(Literal::Real),
                    Sort::Bool => match value.atom() {
                        Some("true") => Some(Literal::Bool(true)),
                        Some("false") => Some(Literal::Bool(false)),
                        _ => None,
                    },
                };
                let value = literal
                    .map_or_else(|| ModelValue::Foreign(value.to_string()), ModelValue::Known);
                Ok((var.clone(), value))
            })
            .collect::<Result<Vec<_>, _>>()?;
        let positions = values
            .iter()
            .enumerate()
            .map(|(i, (var, _))| (var.clone(), i))
            .collect();
        Ok(Model { values, positions })
    }

    /// Whether the objectives of the last check that was sat reached their
    /// best value. One that has none gives a model too: an `x < 10` to
    /// maximize comes back as `10 - epsilon`, and an `x` with no lower
    /// bound to minimize as `-oo`.
    pub fn objectives_reached(&mut self) -> Result<bool, VmError> {
        fn is_unreached(sexp: &Sexp) -> bool {
            match sexp {
                Sexp::Atom(atom) => atom == "oo" || atom == "epsilon",
                Sexp::String(_) => false,
                Sexp::List(items) => items.iter().any(is_unreached),
            }
        }
        self.command("(get-objectives)")?;
        Ok(!is_unreached(&self.answer()?))
    }

    /// The assumptions of the last check that was unsat that the solver
    /// found it unsat with.
    pub fn unsat_core(&mut self) -> Result<Vec<String>, VmError> {
        self.command("(get-unsat-core)")?;
        let Sexp::List(names) = self.answer()? else {
            return Err(VmError::native("Z3 gave an unsat core that isn't a list"));
        };
        names
            .iter()
            .map(|name| {
                name.atom()
                    .map(str::to_string)
                    .ok_or_else(|| VmError::native(format!("Z3 gave {name} in an unsat core")))
            })
            .collect()
    }

    /// The solver's answer to the last command, after it has all of them.
    fn answer(&mut self) -> Result<Sexp, VmError> {
        self.input.flush().map_err(|error| lost(&error))?;
        let answer = sexp::read(&mut self.output)
            .map_err(|error| lost(&error))?
            .ok_or_else(|| VmError::native("Z3 stopped without answering"))?;
        if let Sexp::List(items) = &answer
            && let [error, message] = &items[..]
            && error.atom() == Some("error")
        {
            return Err(VmError::native(format!("Z3 rejected a command: {message}")));
        }
        Ok(answer)
    }
}

impl Drop for Session {
    fn drop(&mut self) {
        let _ = self.child.kill();
        let _ = self.child.wait();
    }
}

fn lost(error: &io::Error) -> VmError {
    VmError::native(format!("lost the connection to Z3: {error}"))
}
