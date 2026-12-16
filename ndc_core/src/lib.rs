mod builtins;
pub mod collections;
mod intrinsic;
mod node_id;
mod opaque_type;
mod signature;
pub mod static_type;
pub mod r#struct;
mod type_constructor;

pub use builtins::Builtins;
pub use intrinsic::{Intrinsic, IntrinsicFunction, TUPLE_INDEX};
pub use node_id::NodeId;
pub use opaque_type::{OpaqueType, OpaqueTypes};
pub use static_type::{StaticType, TypeVar};
use std::slice::Iter;
pub use type_constructor::{NamedType, StaticTypeConstructionError, TypeCtor};

/// What native libraries declare: the natives a program can call,
/// implemented in Rust, in the order they're declared, which is the order
/// of their global slots, and the opaque types their signatures and
/// programs may name.
pub struct NativeRegistry<T> {
    natives: Vec<T>,
    opaque_types: Vec<&'static OpaqueType>,
}

impl<T> Default for NativeRegistry<T> {
    fn default() -> Self {
        Self {
            natives: vec![],
            opaque_types: vec![],
        }
    }
}

impl<T> NativeRegistry<T> {
    /// Declares `native`, in the global slot after the natives declared so
    /// far.
    pub fn declare_native(&mut self, native: T) {
        self.natives.push(native);
    }

    /// Declares `opaque`, a type whose values only natives make and look
    /// inside: after declaring `OpaqueType::new("Matrix")`, signatures and
    /// programs can say `Matrix`.
    pub fn declare_opaque_type(&mut self, opaque: &'static OpaqueType) {
        self.opaque_types.push(opaque);
    }

    /// The opaque types, in declaration order.
    #[must_use]
    pub fn opaque_types(&self) -> &[&'static OpaqueType] {
        &self.opaque_types
    }

    /// The natives, in registration order.
    pub fn iter(&'_ self) -> Iter<'_, T> {
        self.natives.iter()
    }

    /// The natives, in registration order.
    #[must_use]
    pub fn into_vec(self) -> Vec<T> {
        self.natives
    }
}

/// The name of the native that indexes a tuple or an `Any`, which the
/// analyser picks itself rather than as an overload of `[]`: no signature
/// says what a tuple's element at an index is, and as an overload it would
/// take a map indexed with a key of the wrong type. No identifier is spelled
/// like it.
pub const ANY_INDEX: &str = "[any]";
