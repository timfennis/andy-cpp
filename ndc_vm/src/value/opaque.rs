use std::any::Any;
use std::fmt;
use std::hash::Hasher;

/// A value a native library defines, which the VM holds without knowing
/// what it is, such as a solver's term. Its type is the [`ndc_core::TypeCtor::Opaque`]
/// named [`Self::type_name`], and only the natives that take that type look
/// inside, through [`Self::as_any`]. It never changes once made, so it can be
/// shared freely.
pub trait OpaqueValue: Any {
    /// The name of its type, which the native library declared with
    /// [`ndc_core::FunctionRegistry::declare_opaque_type`].
    fn type_name(&self) -> &'static str;

    /// This value, for a native to downcast to what it is.
    fn as_any(&self) -> &dyn Any;

    /// Writes it as `print` shows it.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result;

    /// Whether it equals `other`, which may be of another type.
    fn equals(&self, other: &dyn OpaqueValue) -> bool;

    /// Feeds it to `state`, so that values that are [`Self::equals`] hash the same.
    fn hash(&self, state: &mut dyn Hasher);
}
