//! The programs under `tests/programs/`, with the standard library and this
//! crate's natives. They need `z3` on PATH.
#![allow(unused_crate_dependencies)]

use std::path::Path;

fn run_program(path: &Path) {
    program_runner::run(path, |env| {
        ndc_stdlib::register(env);
        ndc_smt::register(env);
    });
}

include!(concat!(env!("OUT_DIR"), "/generated_tests.rs"));
