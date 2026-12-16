use crate::collections::{FixedState, HashMap};
use std::fmt;
use std::hash::{Hash, Hasher};

/// A type a native library defines, which the language knows only by its
/// name: after a library declares
///
/// ```
/// # use ndc_core::OpaqueType;
/// static MATRIX: OpaqueType = OpaqueType::new("Matrix");
/// ```
///
/// with [`crate::FunctionRegistry::declare_opaque_type`], signatures and
/// programs can say `Matrix`, and its natives make the values and look
/// inside them. A value of one never changes once it's made and holds no
/// values of the program, so the VM shares it as it shares a range.
///
/// Two opaque types are the same when their names are: a name is declared
/// once.
pub struct OpaqueType {
    name: &'static str,
}

impl OpaqueType {
    /// The opaque type named `name`.
    #[must_use]
    pub const fn new(name: &'static str) -> Self {
        Self { name }
    }

    /// Its name, which programs and signatures write.
    #[must_use]
    pub const fn name(&self) -> &'static str {
        self.name
    }
}

impl PartialEq for OpaqueType {
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name
    }
}

impl Eq for OpaqueType {}

impl Hash for OpaqueType {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.name.hash(state);
    }
}

impl fmt::Debug for OpaqueType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "OpaqueType({})", self.name)
    }
}

/// The opaque types the natives declare, which signatures and programs may
/// name, each once, in the order they were declared. A type is found by
/// name without going through the others, so a signature costs the same
/// however many there are.
#[derive(Debug)]
pub struct OpaqueTypes {
    types: Vec<&'static OpaqueType>,
    by_name: HashMap<&'static str, &'static OpaqueType>,
}

impl Default for OpaqueTypes {
    fn default() -> Self {
        Self::new()
    }
}

impl OpaqueTypes {
    /// None.
    #[must_use]
    pub const fn new() -> Self {
        Self {
            types: Vec::new(),
            by_name: HashMap::with_hasher(FixedState),
        }
    }

    /// Adds `opaque`, and returns whether its name is new.
    pub fn declare(&mut self, opaque: &'static OpaqueType) -> bool {
        if self.by_name.contains_key(opaque.name) {
            return false;
        }
        self.by_name.insert(opaque.name, opaque);
        self.types.push(opaque);
        true
    }

    /// The declared type named `name`, if there's one.
    #[must_use]
    pub fn get(&self, name: &str) -> Option<&'static OpaqueType> {
        self.by_name.get(name).copied()
    }

    /// The names, in the order they were declared.
    pub fn names(&self) -> impl Iterator<Item = &'static str> + '_ {
        self.types.iter().map(|opaque| opaque.name)
    }
}
