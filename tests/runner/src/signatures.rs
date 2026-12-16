//! Calls every native a library registers with sample values of the types
//! its signature takes, and fails on a runtime error about types: the type
//! checker trusts the signatures, so a native that takes less than its
//! signature says lets a program pass the checker and then fail as it runs.
//! Errors about values, as a division by zero or an index out of bounds, are
//! what values can do.

use ndc_core::NativeRegistry;
use ndc_interpreter::{Builtins, Interpreter, InterpreterError, NativeSpec, StaticType, TypeCtor};
use std::cell::Cell;
use std::panic::{AssertUnwindSafe, catch_unwind};

/// Natives the check doesn't call: they print, read files or input, stop the
/// program, or take any number of arguments.
const SKIPPED: &[&str] = &[
    "print",
    "dbg",
    "read_file",
    "read_stdin",
    "panic",
    "docs",
    "[any]",
];

/// What a runtime error about a value's type says, as opposed to one about
/// its value: the natives' own words, and, with [`is_about_a_type`], the
/// argument errors the stdlib's macros and operators make.
const TYPE_ERRORS: &[&str] = &[
    "cannot compare",
    "cannot convert",
    "cannot unpack",
    "mismatched types",
    "expected the function to return",
];

/// Whether `message` is about a value's type rather than its value. Besides
/// [`TYPE_ERRORS`], an argument a native didn't take says what it expected
/// and what it got: `arg 1: expected List, got Int` from the macros,
/// `expected (Int, Int), got (Int, String)` from the operators, `expected 2
/// arguments, got 3`. An error about a value says what's wrong with it
/// instead: `arg 2: expected a non-negative integer, but the value was
/// negative`.
fn is_about_a_type(message: &str) -> bool {
    TYPE_ERRORS.iter().any(|error| message.contains(error))
        || (message.contains("expected ") && message.contains(", got "))
}

/// The types each type parameter is tried as.
fn choices() -> Vec<StaticType> {
    vec![
        StaticType::int(),
        StaticType::string(),
        StaticType::float(),
        StaticType::bool(),
        StaticType::list(StaticType::int()),
    ]
}

/// Writes values for the check: the library's own for its types, and the
/// check's for the built-in ones.
struct Samples<'a> {
    own: &'a dyn Fn(&StaticType) -> Option<Vec<String>>,
}

impl Samples<'_> {
    /// Source for a few values of type `typ`, or none when it has none the
    /// check can write.
    fn of(&self, typ: &StaticType, depth: usize) -> Vec<String> {
        if let Some(own) = (self.own)(typ) {
            return own;
        }
        let block = |name: &str, body: String| format!("{{ let {name}: {typ} = {body}; {name} }}");
        match typ {
            StaticType::Named(TypeCtor::Int, _) => vec!["3".into(), "0".into(), "-2".into()],
            StaticType::Named(TypeCtor::Range, _) => vec!["(0..3)".into(), "(2..=1)".into()],
            StaticType::Named(TypeCtor::RangeFrom, _) => vec!["(1..)".into()],
            StaticType::Named(TypeCtor::Float, _) => vec!["1.5".into(), "-0.5".into()],
            StaticType::Named(TypeCtor::Number, _) => vec!["Number(3)".into(), "(1n / 3n)".into()],
            StaticType::Named(TypeCtor::String, _) => {
                vec!["\"ab\"".into(), "\"12\"".into(), "\"\"".into()]
            }
            StaticType::Named(TypeCtor::Bool, _) => vec!["true".into()],
            StaticType::Any => vec![
                "{ let a: Any = 3; a }".into(),
                "{ let a: Any = \"s\"; a }".into(),
                "{ let a: Any = [1, 2]; a }".into(),
            ],
            _ if depth > 2 => Vec::new(),
            StaticType::Named(TypeCtor::List, element) => {
                let elements = first(self.of(&element[0], depth + 1), 2);
                let mut out = vec![block("l", "[]".into())];
                if !elements.is_empty() {
                    out.push(block("l", format!("[{}]", elements.join(", "))));
                }
                out
            }
            StaticType::Named(TypeCtor::Option, inner) => {
                let mut out = vec![block("o", "None".into())];
                out.extend(
                    first(self.of(&inner[0], depth + 1), 1)
                        .into_iter()
                        .map(|v| format!("Some({v})")),
                );
                out
            }
            StaticType::Tuple(elements) if elements.is_empty() => vec!["()".into()],
            StaticType::Tuple(elements) => {
                let parts = elements
                    .iter()
                    .map(|element| first(self.of(element, depth + 1), 1).pop())
                    .collect::<Option<Vec<_>>>();
                parts.map_or_else(Vec::new, |parts| {
                    let comma = if parts.len() == 1 { "," } else { "" };
                    vec![format!("({}{comma})", parts.join(", "))]
                })
            }
            StaticType::Named(TypeCtor::Map, pair) => {
                let (key, value) = (&pair[0], &pair[1]);
                let mut out = vec![block("m", "%{}".into())];
                if let (Some(k), Some(v)) = (
                    first(self.of(key, depth + 1), 1).pop(),
                    first(self.of(value, depth + 1), 1).pop(),
                ) {
                    out.push(block("m", format!("%{{{k}: {v}}}")));
                }
                out
            }
            StaticType::Named(TypeCtor::Deque, element) => {
                let pushes = first(self.of(&element[0], depth + 1), 2)
                    .into_iter()
                    .map(|v| format!("d.push_back({v}); "))
                    .collect::<String>();
                vec![format!("{{ let d: {typ} = Deque(); {pushes}d }}")]
            }
            StaticType::Named(TypeCtor::MinHeap | TypeCtor::MaxHeap, element) => {
                let make = if matches!(typ, StaticType::Named(TypeCtor::MinHeap, _)) {
                    "MinHeap"
                } else {
                    "MaxHeap"
                };
                let pushes = first(self.of(&element[0], depth + 1), 2)
                    .into_iter()
                    .map(|v| format!("h.push({v}); "))
                    .collect::<String>();
                vec![format!("{{ let h: {typ} = {make}(); {pushes}h }}")]
            }
            StaticType::Named(TypeCtor::Lazy, element) => {
                let mut out: Vec<String> = first(self.of(&element[0], depth + 1), 1)
                    .into_iter()
                    .map(|v| format!("repeat({v}).take(2)"))
                    .collect();
                out.push(format!("{{ let l: {typ} = [].lazy; l }}"));
                out
            }
            StaticType::Named(TypeCtor::Iterable, element) => {
                let mut out = Vec::new();
                for container in [
                    StaticType::list(element[0].clone()),
                    StaticType::deque(element[0].clone()),
                    StaticType::min_heap(element[0].clone()),
                ] {
                    out.extend(self.of(&container, depth).pop());
                }
                match &element[0] {
                    StaticType::Named(TypeCtor::Int, _) => out.push("(0..3)".into()),
                    StaticType::Named(TypeCtor::String, _) => out.push("\"abc\"".into()),
                    _ => {}
                }
                out
            }
            StaticType::Function {
                parameters: Some(parameters),
                return_type,
            } => first(self.of(return_type, depth + 1), 1)
                .into_iter()
                .map(|result| {
                    let names = (0..parameters.len())
                        .map(|i| format!("p{i}"))
                        .collect::<Vec<_>>()
                        .join(", ");
                    format!("fn({names}) => {result}")
                })
                .collect(),
            _ => Vec::new(),
        }
    }
}

fn first(mut values: Vec<String>, count: usize) -> Vec<String> {
    values.truncate(count);
    values
}

/// `typ` with each type parameter named in `names` as the type at the same
/// place in `types`, or, for one spread into a tuple as `..R` is, a pair of
/// them: `(A, ..R)` with Ints is `(Int, Int, Int)`.
fn instantiate(typ: &StaticType, names: &[Box<str>], types: &[StaticType]) -> StaticType {
    let chosen = |name: &str| {
        names
            .iter()
            .position(|named| named.as_ref() == name)
            .map(|index| types[index].clone())
    };
    typ.replace(&|part| match part {
        StaticType::Spread(spread) => match spread.as_ref() {
            StaticType::Generic(name) => chosen(name)
                .map(|typ| StaticType::Spread(Box::new(StaticType::Tuple(vec![typ.clone(), typ])))),
            _ => None,
        },
        StaticType::Generic(name) => chosen(name),
        _ => None,
    })
}

/// A call of the native `name` with these arguments, written the way the
/// language writes it.
fn call(name: &str, arguments: &[String]) -> Option<String> {
    const BINARY: &[&str] = &[
        "in", "!=", "%", "%%", "&", "*", "+", "++", "-", "/", "<", "<<", "<=", "<=>", "<>", "==",
        ">", ">=", ">=<", ">>", "\\", "^", "|", "~",
    ];
    const ASSIGNING: &[&str] = &["&=", "++=", "-=", "|=", "~="];
    Some(match (name, arguments) {
        (op, [left, right]) if BINARY.contains(&op) => format!("(({left}) {op} ({right}))"),
        ("!" | "-" | "~", [operand]) => format!("({name}({operand}))"),
        ("[]", [value, index]) => format!("(({value})[{index}])"),
        ("[]=", [value, index, new]) => format!("{{ let t = {value}; t[{index}] = {new}; t }}"),
        (op, [target, value]) if ASSIGNING.contains(&op) => {
            format!("{{ let t = {target}; t {op} {value}; t }}")
        }
        _ if name
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '?') =>
        {
            format!("{name}({})", arguments.join(", "))
        }
        _ => return None,
    })
}

/// Combinations of one value from each of `pools` that use every value of
/// every pool: the `i`th takes each pool's `i`th value, from the start again
/// in a pool that has fewer. `take(Iterable<T>, Int)` gets a list, a deque,
/// a heap, an iterator and a range, each with one of the Ints. A native
/// without parameters, as `randi()`, gets the one call without arguments.
fn covering(pools: &[Vec<String>]) -> Vec<Vec<String>> {
    let longest = pools.iter().map(Vec::len).max().unwrap_or(1);
    (0..longest)
        .map(|index| {
            pools
                .iter()
                .map(|pool| pool[index % pool.len()].clone())
                .collect()
        })
        .collect()
}

/// Whether `message`, an error from a call whose signature is `signature`,
/// is one this test allows: one about a value, or one from a signature with
/// an `Any` in it, which is checked as the program runs.
fn is_allowed(signature: &StaticType, message: &str) -> bool {
    !is_about_a_type(message) || signature.contains(&|part| *part == StaticType::Any)
}

/// Calls every native that `library` registers, after the natives `base`
/// registers, with values of the types its signature takes, and returns how
/// many calls it made. `samples` writes values of the library's own types
/// as source, `int_var("x")` for a `SymInt`, and none for the types it
/// doesn't know; values of the built-in types the check writes itself.
///
/// # Panics
///
/// When a call fails with an error about a type or panics.
pub fn check_signatures(
    base: impl Fn(&mut NativeRegistry<NativeSpec>),
    library: impl Fn(&mut NativeRegistry<NativeSpec>),
    samples: impl Fn(&StaticType) -> Option<Vec<String>>,
) -> usize {
    // The library's natives are the ones after `base`'s.
    let first_slot = Cell::new(0);
    let make_interpreter = || {
        let mut interpreter = Interpreter::one_shot();
        interpreter.configure(|env| {
            base(env);
            first_slot.set(env.iter().count());
            library(env);
        });
        interpreter
    };
    let samples = Samples { own: &samples };

    let mut interpreter = make_interpreter();
    let table = interpreter.natives();
    let natives = (first_slot.get()..table.len())
        .filter(|&slot| !SKIPPED.contains(&table.name(slot)))
        .map(|slot| {
            (
                table.name(slot).to_string(),
                table.static_type(slot).clone(),
            )
        })
        .collect::<Vec<_>>();

    let mut failures = Vec::new();
    let mut calls = 0;
    for (name, signature) in &natives {
        let StaticType::Function {
            parameters: Some(parameters),
            ..
        } = signature
        else {
            continue;
        };
        let names = signature.type_parameters();
        // Each type parameter as each choice, and, for two or more, each as
        // a different one, which `<>(A, B)` takes.
        let choices = choices();
        let instances = if names.is_empty() {
            vec![Vec::new()]
        } else {
            let mut instances = choices
                .iter()
                .map(|choice| vec![choice.clone(); names.len()])
                .collect::<Vec<_>>();
            if names.len() > 1 {
                instances.extend((1..choices.len()).map(|shift| {
                    (0..names.len())
                        .map(|index| choices[(index * shift + shift) % choices.len()].clone())
                        .collect()
                }));
            }
            instances
        };
        for types in instances {
            let pools = parameters
                .iter()
                .map(|parameter| samples.of(&instantiate(parameter, &names, &types), 0))
                .collect::<Vec<_>>();
            if pools.iter().any(Vec::is_empty) {
                continue;
            }
            for arguments in covering(&pools) {
                let Some(expression) = call(name, &arguments) else {
                    continue;
                };
                let program = format!("let result = {expression};");
                calls += 1;
                match catch_unwind(AssertUnwindSafe(|| interpreter.eval(&program))) {
                    Err(_) => {
                        failures.push(format!("{name}: panicked on `{program}`"));
                        interpreter = make_interpreter();
                    }
                    Ok(Err(InterpreterError::Vm(error)))
                        if !is_allowed(signature, &error.message) =>
                    {
                        failures.push(format!(
                            "{name} {signature}: {} on `{program}`",
                            error.message
                        ));
                    }
                    Ok(_) => {}
                }
            }
        }
    }
    assert!(
        failures.is_empty(),
        "{} of {calls} calls failed with a type error:\n{}",
        failures.len(),
        failures.join("\n")
    );
    calls
}

#[cfg(test)]
mod tests {
    use super::{covering, is_about_a_type};

    #[test]
    fn an_error_about_a_type_is_told_from_one_about_a_value() {
        for about_a_type in [
            "arg 1: expected List, got Int",
            "expected (Int, Int), got (Int, String)",
            "expected 2 arguments, got 3",
            "cannot compare Int and String",
            "cannot convert List to Int",
            "expected the function to return Bool but it returned Int",
            "mismatched types: expected Bool, found Int",
        ] {
            assert!(is_about_a_type(about_a_type), "{about_a_type}");
        }
        for about_a_value in [
            "arg 2: expected a non-negative integer, but the value was negative",
            "expected an exact integer Number",
            "division by zero",
            "index out of bounds",
            "comparator must return a real number, got a complex number",
            "empty input to max",
        ] {
            assert!(!is_about_a_type(about_a_value), "{about_a_value}");
        }
    }

    #[test]
    fn a_native_without_parameters_is_called_once() {
        assert_eq!(covering(&[]), vec![Vec::<String>::new()]);
        assert_eq!(
            covering(&[vec!["1".into(), "2".into()], vec!["a".into()]]),
            vec![
                vec!["1".to_string(), "a".to_string()],
                vec!["2".to_string(), "a".to_string()]
            ]
        );
    }
}
