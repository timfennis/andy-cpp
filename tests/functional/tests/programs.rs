//! The programs under `programs/`, with the standard library.

use std::path::Path;

// What other tests here use.
use {ndc_interpreter as _, ndc_smt as _};

fn run_program(path: &Path) {
    program_runner::run(path, ndc_stdlib::register);
}

include!(concat!(env!("OUT_DIR"), "/generated_tests.rs"));
