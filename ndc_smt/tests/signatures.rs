//! Checks that this crate's natives take what their signatures say, with
//! the standard library registered before them, as `ndc` does. The `SymModel`
//! samples need `z3` on PATH.
#![allow(unused_crate_dependencies)]

use ndc_core::{StaticType, TypeCtor};
use ndc_smt::{SYM_BOOL, SYM_INT, SYM_MODEL, SYM_REAL};

#[test]
fn every_native_takes_what_its_signature_says() {
    let calls = program_runner::check_signatures(ndc_stdlib::register, ndc_smt::register, samples);
    assert!(calls > 300, "only {calls} calls were made");
}

/// Source for values of the types this crate declares.
fn samples(typ: &StaticType) -> Option<Vec<String>> {
    let StaticType::Named(TypeCtor::Opaque(opaque), _) = typ else {
        return None;
    };
    let samples: &[&str] = if **opaque == SYM_INT {
        &["int_var(\"x\")", "(int_var(\"y\") + 2)"]
    } else if **opaque == SYM_REAL {
        &["real_var(\"r\")", "sym(Number(1) / 2)"]
    } else if **opaque == SYM_BOOL {
        &["bool_var(\"b\")", "(int_var(\"x\") > 0)"]
    } else if **opaque == SYM_MODEL {
        &["solve([int_var(\"x\") > 0]).unwrap"]
    } else {
        return None;
    };
    Some(samples.iter().map(ToString::to_string).collect())
}
