use std::env;
use std::path::Path;

fn main() {
    program_runner::generate_tests(
        Path::new(&env::var("CARGO_MANIFEST_DIR").unwrap()),
        "tests/programs",
        &Path::new(&env::var("OUT_DIR").unwrap()).join("generated_tests.rs"),
    );
    println!("cargo:rerun-if-changed=tests/programs");
}
