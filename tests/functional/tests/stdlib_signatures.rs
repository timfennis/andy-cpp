//! Checks that the standard library's natives take what their signatures
//! say, and that each in-place operator has its operator.

use ndc_interpreter::{Builtins, Interpreter};

#[test]
fn every_native_takes_what_its_signature_says() {
    let calls = program_runner::check_signatures(|_| {}, ndc_stdlib::register, |_| None);
    assert!(calls > 1000, "only {calls} calls were made");
}

/// `a op= b` is analysed as `a = op(a, b)`, which picks the in-place `op=`
/// along with `op`, so an in-place native needs its operator.
#[test]
fn every_in_place_operator_has_its_operator() {
    let mut interpreter = Interpreter::one_shot();
    interpreter.configure(ndc_stdlib::register);
    let table = interpreter.natives();
    let names = (0..table.len())
        .map(|slot| table.name(slot).to_string())
        .collect::<Vec<_>>();
    let comparisons = ["==", "!=", "<=", ">=", "[]="];
    for name in &names {
        if let Some(operator) = name.strip_suffix('=')
            && !comparisons.contains(&name.as_str())
        {
            assert!(
                names.iter().any(|other| other == operator),
                "`{name}` has no `{operator}`"
            );
        }
    }
}
