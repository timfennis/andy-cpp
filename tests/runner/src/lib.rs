//! Runs `.ndc` programs as tests and checks them against the directives in
//! their comments:
//!
//! ```ndc
//! // expect-output: 42      ← what it prints
//! // expect-error: divide   ← a substring of the error it stops with
//! // stdin: 1 2 3           ← a line of its standard input
//! ```
//!
//! A crate's build script calls [`generate_tests`] for a directory of
//! programs, and a test file includes what it writes after defining
//! `run_program`, which calls [`run`] with the natives the programs need.
//! [`check_signatures`] checks that a library's natives take what their
//! signatures say.

#[cfg(feature = "run")]
mod signatures;

#[cfg(feature = "run")]
pub use signatures::check_signatures;

use std::fs;
use std::io::Write;
use std::path::Path;

/// Writes a `#[test]` for each `.ndc` file under `manifest_dir/programs`, in
/// its subdirectories too, to `output`: `programs/001_math/002_add.ndc` is
/// `test_001_math_002_add`, which calls `run_program` with the file's path.
///
/// # Panics
///
/// When the directory can't be read or `output` written.
pub fn generate_tests(manifest_dir: &Path, programs: &str, output: &Path) {
    let mut file = fs::File::create(output).expect("the generated tests can be written");
    let dir = manifest_dir.join(programs);
    generate(&mut file, programs, &dir, &dir);
}

fn generate(output: &mut impl Write, programs: &str, base: &Path, dir: &Path) {
    let mut entries: Vec<_> = fs::read_dir(dir)
        .expect("the programs directory can be read")
        .filter_map(Result::ok)
        .collect();
    entries.sort_by_key(fs::DirEntry::path);

    for entry in entries {
        let path = entry.path();
        if path.is_dir() {
            generate(output, programs, base, &path);
        } else if path.extension().is_some_and(|e| e == "ndc") {
            let relative = path.strip_prefix(base).expect("the program is under base");
            let stem = relative
                .with_extension("")
                .to_string_lossy()
                .replace(['/', '\\', '-', ' '], "_");
            let relative = relative.to_string_lossy();
            writeln!(
                output,
                "#[test]\nfn test_{stem}() {{\n    run_program(&::std::path::Path::new(env!(\"CARGO_MANIFEST_DIR\")).join(\"{programs}/{relative}\"));\n}}",
            )
            .expect("the generated tests can be written");
        }
    }
}

/// Runs the program at `path` with the natives `register` registers and
/// checks what it prints and the error it stops with.
///
/// # Panics
///
/// When the program doesn't do what its directives say.
#[cfg(feature = "run")]
pub fn run(
    path: &Path,
    register: impl FnOnce(&mut ndc_core::NativeRegistry<ndc_interpreter::NativeSpec>),
) {
    use ndc_interpreter::{InputSource, Interpreter};

    let contents = fs::read_to_string(path)
        .unwrap_or_else(|error| panic!("can't read {}: {error}", path.display()));

    let expect_error = contents
        .lines()
        .find_map(|line| line.trim().strip_prefix("// expect-error:"))
        .map_or_default(|s| s.trim().to_string());

    let expect_output = contents
        .lines()
        .filter_map(|line| line.trim().strip_prefix("// expect-output:"))
        .map(str::trim)
        .collect::<Vec<_>>()
        .join("\n");

    // Each `// stdin:` line is a line of the program's standard input.
    let stdin = contents
        .lines()
        .filter_map(|line| line.trim().strip_prefix("// stdin:"))
        .map(|s| format!("{}\n", s.strip_prefix(' ').unwrap_or(s)))
        .collect::<String>();

    let mut interpreter = Interpreter::capturing().with_input(InputSource::Buffer(stdin));
    interpreter.configure(register);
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
}
