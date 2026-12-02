//! What `ndc` prints when it panics.
//!
//! The analyser proves what the VM and the natives rely on, such as that a
//! condition is a `Bool`, so they don't check it again: a value that breaks
//! such a guarantee panics with `unreachable!`. A panic is a bug in Andy C++,
//! never in the program it ran, so `ndc` says so before Rust's own report:
//!
//! ```text
//! error: internal error: Andy C++ crashed. This is a bug in the interpreter, not in your program.
//! Please report it, with the program that caused it, at https://github.com/timfennis/andy-cpp/issues
//!
//! thread 'main' panicked at ndc_vm/src/vm.rs:757:30:
//! internal error: entered unreachable code: internal error: a condition is a Bool
//! note: run with `RUST_BACKTRACE=1` environment variable to display a backtrace
//! ```

/// Where to report a crash.
const ISSUES: &str = "https://github.com/timfennis/andy-cpp/issues";

/// Makes every panic from here on start with a note that it's a bug in Andy
/// C++ and where to report it, followed by Rust's usual report: the message,
/// where it panicked, and a backtrace when `RUST_BACKTRACE` asks for one.
pub fn report_panics_as_internal_errors() {
    let report = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |info| {
        eprintln!(
            "error: internal error: Andy C++ crashed. This is a bug in the interpreter, not in your program."
        );
        eprintln!("Please report it, with the program that caused it, at {ISSUES}");
        report(info);
    }));
}
