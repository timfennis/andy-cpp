//! The functions that make a range from another: `step_by` and `reversed`.

use crate::exactly;
use ndc_core::FunctionRegistry;
use ndc_vm::NativeSpec;
use ndc_vm::error::VmError;
use ndc_vm::value::{NativeFunc, Object, Value};

pub fn register(env: &mut FunctionRegistry<NativeSpec>) {
    let doc = "Every `step`th number of the range, from its first: `(0..10).step_by(3)` gives 0, 3, 6 and 9. The step is at least 1; `reversed` counts down.";
    for signature in ["(Range, Int) -> Range", "(RangeFrom, Int) -> RangeFrom"] {
        env.declare_global_fn(NativeSpec::with_signature(
            "step_by",
            doc,
            signature,
            || {
                NativeFunc::Simple(Box::new(|args: &[Value]| {
                    let [range, step] = exactly(args);
                    step_by(range, step)
                }))
            },
        ));
    }

    env.declare_global_fn(NativeSpec::with_signature(
        "reversed",
        "The numbers of the range in the opposite order: `reversed(0..4)` gives 3, 2, 1 and 0.",
        "(Range) -> Range",
        || {
            NativeFunc::Simple(Box::new(|args: &[Value]| {
                let [range] = exactly(args);
                Ok(Value::range(range_of(range).reversed()))
            }))
        },
    ));
}

fn step_by(range: &Value, step: &Value) -> Result<Value, VmError> {
    let &Value::Int(step) = step else {
        unreachable!("the signature of step_by promised an Int step");
    };
    let Ok(step @ 1..) = u64::try_from(step) else {
        return Err(VmError::native(format!(
            "step_by takes a step of at least 1, not {step}: use reversed to count down"
        )));
    };
    let Value::Object(object) = range else {
        unreachable!("the signature of step_by promised a range");
    };
    match object.as_ref() {
        Object::Range(range) => Ok(Value::range(range.step_by(step))),
        Object::RangeFrom(range) => range.step_by(step).map(Value::range_from).ok_or_else(|| {
            VmError::native(format!(
                "a step of {} times {step} is more than a range can take",
                range.step()
            ))
        }),
        _ => unreachable!("the signature of step_by promised a range"),
    }
}

fn range_of(value: &Value) -> &ndc_vm::value::Range {
    match value {
        Value::Object(object) if let Object::Range(range) = object.as_ref() => range,
        _ => unreachable!("the signature promised a range"),
    }
}
