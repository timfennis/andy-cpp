use ndc_macros::export_module;
use ndc_vm::value::{Object, Value};

#[export_module]
mod inner {
    use std::rc::Rc;

    /// Returns the documentation string for a function, or an empty string if none is available.
    #[function(signature = "<R>(fn(*) -> R) -> String")]
    pub fn docs(value: Value) -> String {
        match &value {
            Value::Object(obj) if let Object::Function(f) = obj.as_ref() => {
                f.documentation().unwrap_or("").to_string()
            }
            _ => unreachable!(
                "the signature of docs promised a function, but it got {}",
                value.static_type()
            ),
        }
    }

    /// Returns the reference count for the value, if the value is not reference counted it will return 0.
    ///
    /// Note: this function does increase the ref count by 1
    #[function(signature = "<A>(A) -> Int")]
    pub fn ref_count(value: Value) -> usize {
        match value {
            Value::Object(rc) => Rc::strong_count(&rc),
            _ => 0,
        }
    }

    /// Creates a new instance of `Some`
    #[function(name = "Some", signature = "<T>(T) -> Option<T>")]
    pub fn some(value: Value) -> Value {
        Value::option(Some(value))
    }

    /// Creates a new instance of `None`
    #[function(signature = "<T>() -> Option<T>")]
    pub fn none() -> Value {
        Value::None
    }

    /// Returns true if the option is `Some`: `Some(1).is_some()` is true, and `None.is_some()` false.
    #[function(signature = "<T>(Option<T>) -> Bool")]
    pub fn is_some(value: Value) -> bool {
        matches!(
            value,
            Value::Object(ref obj)
                if matches!(obj.as_ref(), Object::Some(_))
        )
    }

    /// Returns true if the option is `None`: `None.is_none()` is true, and `Some(1).is_none()` false.
    #[function(signature = "<T>(Option<T>) -> Bool")]
    pub fn is_none(value: Value) -> bool {
        matches!(value, Value::None)
    }

    /// Extracts the value from an Option or errors if it's None
    #[function(signature = "<T>(Option<T>) -> T")]
    pub fn unwrap(value: Value) -> anyhow::Result<Value> {
        contents(&value).ok_or_else(|| anyhow::anyhow!("option was none"))
    }

    /// Extracts the value from an Option, returning `default` when it is `None`.
    #[function(signature = "<T>(Option<T>, T) -> T")]
    pub fn unwrap_or(value: Value, default: Value) -> Value {
        contents(&value).unwrap_or(default)
    }

    /// Returns a shallow copy of the given value.
    #[function(signature = "<T>(T) -> T")]
    pub fn clone(value: Value) -> Value {
        value.shallow_clone()
    }

    /// Returns a deep copy of the given value, duplicating all nested structures.
    ///
    /// Each nested value is copied once, so the copy has the original's shape:
    /// `deepcopy([xs, xs])` holds one new copy of `xs` twice, and a value that
    /// holds itself copies to a new value that holds itself.
    #[function(signature = "<T>(T) -> T")]
    pub fn deepcopy(value: Value) -> Value {
        value.deep_copy()
    }
}

/// What `option`, an `Option` as the signature of the native that takes it
/// says, holds: `Some(1)` holds `1`, `None` nothing.
fn contents(option: &Value) -> Option<Value> {
    match option {
        Value::None => None,
        Value::Object(object) if let Object::Some(inner) = object.as_ref() => Some(inner.clone()),
        _ => unreachable!(
            "the signature promised an Option, but it got {}",
            option.static_type()
        ),
    }
}
