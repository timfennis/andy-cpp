use ndc_interpreter::{InputSource, Interpreter};
use std::fs;
use std::path::Path;

include!(concat!(env!("OUT_DIR"), "/generated_tests.rs"));

fn run_ndc_test(path: &Path) -> Result<(), std::io::Error> {
    let contents = fs::read_to_string(path)?;

    let expect_error = contents
        .lines()
        .find_map(|line| line.trim().strip_prefix("// expect-error:"))
        .map_or_default(|s| s.trim().to_string());

    let expect_output = contents
        .lines()
        .filter_map(|line| line.trim().strip_prefix("// expect-output:"))
        .map(|s| s.trim())
        .collect::<Vec<_>>()
        .join("\n");

    // Each `// stdin:` line is a line of the program's standard input.
    let stdin = contents
        .lines()
        .filter_map(|line| line.trim().strip_prefix("// stdin:"))
        .map(|s| format!("{}\n", s.strip_prefix(' ').unwrap_or(s)))
        .collect::<String>();

    let mut interpreter = Interpreter::capturing().with_input(InputSource::Buffer(stdin));
    interpreter.configure(ndc_stdlib::register);
    interpreter.configure(ndc_smt::register);
    let interpreter_result = interpreter.eval(&contents);

    let program_had_error = interpreter_result.is_err();
    // The debug form holds every analysis error; the displayed one shows a
    // runtime error's message as printed, without escaped quotes.
    let displayed_error = interpreter_result
        .as_ref()
        .err()
        .map_or_default(ToString::to_string);
    let actual_error = interpreter_result.map_or_else(|err| format!("{err:?}"), |v| v.to_string());

    assert!(
        !expect_error.is_empty() || !program_had_error,
        "Unexpected error when running program: {actual_error}"
    );

    if !expect_error.is_empty()
        && !actual_error.trim().contains(expect_error.trim())
        && !displayed_error.contains(expect_error.trim())
    {
        panic!(
            "\n\tThere was a problem running {path:?}\n\tExpected error:\t{}\n\tActual error:\t{}\n",
            expect_error.trim(),
            actual_error.trim()
        );
    }

    if !expect_output.is_empty() {
        let output = interpreter
            .get_output()
            .expect("interpreter must have output in test context");
        let output = String::from_utf8(output).expect("test output must be valid UTF-8");

        if output.trim_end() != expect_output.trim_end() {
            panic!(
                "\n\tThere was a problem running {path:?}\n\tActual output: {}\n\tdid not match\n\tExpected output: {}\n",
                output.trim_end(),
                expect_output.trim_end()
            );
        }
    }

    Ok(())
}
