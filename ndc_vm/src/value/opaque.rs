use ndc_core::OpaqueType;
use std::any::Any;
use std::fmt;
use std::hash::Hasher;

/// A value of an [`OpaqueType`] a native library declares, which the VM
/// holds without knowing what it is, such as a solver's term. Only the
/// natives that take its type look inside, by downcasting it to what it is.
/// It never changes once made and holds no values of the program, so it's
/// shared freely.
pub trait OpaqueValue: Any {
    /// Its type, which the native library declared with
    /// [`ndc_core::FunctionRegistry::declare_opaque_type`].
    fn opaque_type(&self) -> &'static OpaqueType;

    /// Writes it as `print` shows it.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result;

    /// Whether it equals `other`, which may be of another type.
    fn equals(&self, other: &dyn OpaqueValue) -> bool;

    /// Feeds it to `state`, so that values that are [`Self::equals`] hash the same.
    fn hash(&self, state: &mut dyn Hasher);
}

impl dyn OpaqueValue {
    /// This value as a `T`, if it's one.
    pub fn downcast_ref<T: OpaqueValue>(&self) -> Option<&T> {
        (self as &dyn Any).downcast_ref()
    }
}
