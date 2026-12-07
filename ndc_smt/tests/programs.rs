//! Runs each program in `tests/programs` with the standard library and this
//! crate's natives, and checks what it prints and the error it stops with,
//! from its `// expect-output:` and `// expect-error:` lines, as the
//! programs of `tests/functional` do. They need `z3` on PATH.
#![allow(unused_crate_dependencies)]

use ndc_interpreter::Interpreter;
use std::fs;
use std::path::{Path, PathBuf};

fn programs_dir() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/programs")
}

/// Runs `tests/programs/{name}.ndc` and checks it.
fn run(name: &str) {
    let source = fs::read_to_string(programs_dir().join(format!("{name}.ndc")))
        .unwrap_or_else(|error| panic!("can't read {name}.ndc: {error}"));
    let expected_error = source
        .lines()
        .find_map(|line| line.trim().strip_prefix("// expect-error:"))
        .map(str::trim);
    let expected_output = source
        .lines()
        .filter_map(|line| line.trim().strip_prefix("// expect-output:"))
        .map(str::trim)
        .collect::<Vec<_>>()
        .join("\n");

    let mut interpreter = Interpreter::capturing();
    interpreter.configure(ndc_stdlib::register);
    interpreter.configure(ndc_smt::register);
    match (interpreter.eval(&source), expected_error) {
        (Ok(_), None) => {}
        (Ok(_), Some(expected)) => panic!("{name}: expected an error with {expected:?}"),
        (Err(error), None) => panic!("{name}: unexpected error: {error}"),
        (Err(error), Some(expected)) => {
            // The debug form holds every analysis error; the displayed one
            // shows a runtime error's message as printed.
            let text = format!("{error}\n{error:?}");
            assert!(
                text.contains(expected),
                "{name}: expected an error with {expected:?}, got {error}"
            );
        }
    }

    if !expected_output.is_empty() {
        let output = interpreter
            .get_output()
            .expect("a capturing interpreter has output");
        let output = String::from_utf8(output).expect("the output is UTF-8");
        assert_eq!(output.trim_end(), expected_output, "{name}: wrong output");
    }
}

/// A test for each program, named after its file.
macro_rules! programs {
    ($($name:ident),* $(,)?) => {
        const PROGRAMS: &[&str] = &[$(stringify!($name)),*];
        $(
            #[test]
            fn $name() {
                run(stringify!($name));
            }
        )*
    };
}

programs!(
    any_name,
    big_ints,
    bools,
    condition_is_not_symbool,
    irrational_value,
    max_of_no_terms,
    min_max,
    model_evaluates_terms,
    model_prints,
    optimize,
    reals,
    send_more_money,
    solve,
    terms_print,
    tuple_equality,
    unsat,
    unsat_core,
);

/// Every program in `tests/programs` has a test above.
#[test]
fn every_program_is_listed() {
    let mut found: Vec<String> = fs::read_dir(programs_dir())
        .expect("tests/programs exists")
        .filter_map(|entry| {
            let path = entry.ok()?.path();
            (path.extension()? == "ndc").then(|| path.file_stem()?.to_str().map(String::from))?
        })
        .collect();
    found.sort();
    let mut listed: Vec<&str> = PROGRAMS.to_vec();
    listed.sort_unstable();
    assert_eq!(found, listed, "list each program in `programs!`");
}
