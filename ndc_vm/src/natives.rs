//! The natives a program can call, each built the first time something asks
//! for it: a program that only prints builds `print` and none of the others.

use crate::native_op::NativeOp;
use crate::value::{NativeFunc, NativeFunction};
use ndc_core::{
    Builtins, FunctionRegistry, Intrinsic, IntrinsicFunction, NamedType, OpaqueTypes, StaticType,
};
use std::borrow::Cow;
use std::cell::{Cell, OnceCell};
use std::rc::Rc;

/// Makes a native's type, given the opaque types the natives declare, which
/// its signature may name.
type MakeType = Box<dyn FnOnce(&OpaqueTypes) -> StaticType>;
type MakeFunc = Box<dyn FnOnce() -> NativeFunc>;

/// A native as it's registered: its name and documentation, and how to make
/// its type and its function, which [`Natives`] does when first asked.
pub struct NativeSpec {
    pub name: &'static str,
    pub documentation: Option<Cow<'static, str>>,
    pub static_type: MakeType,
    pub func: MakeFunc,
    /// The op the native does, if it's one, which the compiler writes as an
    /// instruction where a call resolves to the native. Only
    /// [`NativeSpec::operator`] sets it, with the op's own code as `func`,
    /// so the instruction and the native can't disagree.
    op: Option<NativeOp>,
}

impl NativeSpec {
    /// A native whose type `static_type` makes and whose function `func`
    /// makes.
    pub fn new(
        name: &'static str,
        documentation: impl Into<Cow<'static, str>>,
        static_type: impl FnOnce() -> StaticType + 'static,
        func: impl FnOnce() -> NativeFunc + 'static,
    ) -> Self {
        Self::maybe_documented(name, Some(documentation.into()), static_type, func)
    }

    /// The native with the type `make_type` makes, given the opaque types.
    fn with_type_maker(
        name: &'static str,
        documentation: Option<Cow<'static, str>>,
        make_type: impl FnOnce(&OpaqueTypes) -> StaticType + 'static,
        func: impl FnOnce() -> NativeFunc + 'static,
    ) -> Self {
        Self {
            name,
            documentation,
            static_type: Box::new(make_type),
            func: Box::new(func),
            op: None,
        }
    }

    /// [`Self::new`] for a native that may have no documentation.
    pub fn maybe_documented(
        name: &'static str,
        documentation: Option<Cow<'static, str>>,
        static_type: impl FnOnce() -> StaticType + 'static,
        func: impl FnOnce() -> NativeFunc + 'static,
    ) -> Self {
        Self::with_type_maker(name, documentation, move |_| static_type(), func)
    }

    /// A native whose type `static_type` makes that does `op`: the compiler
    /// writes the instruction where a call resolves to it, and called as a
    /// value it runs the same code.
    pub fn operator(
        name: &'static str,
        documentation: impl Into<Cow<'static, str>>,
        static_type: impl FnOnce() -> StaticType + 'static,
        op: NativeOp,
    ) -> Self {
        Self::operator_with_type_maker(name, documentation, move |_| static_type(), op)
    }

    fn operator_with_type_maker(
        name: &'static str,
        documentation: impl Into<Cow<'static, str>>,
        make_type: impl FnOnce(&OpaqueTypes) -> StaticType + 'static,
        op: NativeOp,
    ) -> Self {
        Self {
            op: Some(op),
            ..Self::with_type_maker(name, Some(documentation.into()), make_type, move || {
                NativeFunc::Simple(Box::new(move |args| op.apply(args)))
            })
        }
    }

    /// [`Self::operator`] for a native whose type is `signature`, such as
    /// `<A, B>(A, B) -> Bool`.
    pub fn operator_with_signature(
        name: &'static str,
        documentation: impl Into<Cow<'static, str>>,
        signature: impl SignatureText,
        op: NativeOp,
    ) -> Self {
        Self::operator_with_type_maker(name, documentation, parse_signature(name, signature), op)
    }

    /// A native whose type is `signature`, such as `<T>([T], T) -> T`,
    /// parsed when it's first asked for. It may name the opaque types any
    /// registry declares.
    pub fn with_signature(
        name: &'static str,
        documentation: impl Into<Cow<'static, str>>,
        signature: impl SignatureText,
        func: impl FnOnce() -> NativeFunc + 'static,
    ) -> Self {
        Self::with_type_maker(
            name,
            Some(documentation.into()),
            parse_signature(name, signature),
            func,
        )
    }
}

/// The text of a native's signature, such as `<T>([T], T) -> T`, which is
/// read the first time the native's type is asked for. A closure that makes
/// the text is one too, for a signature put together in a loop: `move ||
/// format!("({from}) -> Int")` puts nothing together for a native no program
/// uses.
pub trait SignatureText: 'static {
    /// The text, made now if it's made by a closure.
    fn text(self) -> Cow<'static, str>;
}

impl SignatureText for &'static str {
    fn text(self) -> Cow<'static, str> {
        Cow::Borrowed(self)
    }
}

impl SignatureText for String {
    fn text(self) -> Cow<'static, str> {
        Cow::Owned(self)
    }
}

impl<F: FnOnce() -> String + 'static> SignatureText for F {
    fn text(self) -> Cow<'static, str> {
        Cow::Owned(self())
    }
}

/// What makes the type `signature` of the native `name`, parsing it when
/// it's first asked for.
fn parse_signature(
    name: &'static str,
    signature: impl SignatureText,
) -> impl FnOnce(&OpaqueTypes) -> StaticType {
    move |opaque| {
        StaticType::signature_with_opaque_types(&signature.text(), opaque)
            .unwrap_or_else(|error| panic!("internal error: invalid signature of {name}: {error}"))
    }
}

/// A registered native, and what has been made of it so far.
struct Native {
    name: &'static str,
    documentation: Option<Cow<'static, str>>,
    make_type: Cell<Option<MakeType>>,
    make_func: Cell<Option<MakeFunc>>,
    static_type: OnceCell<StaticType>,
    /// The type parameters of its type, made with it.
    type_parameters: OnceCell<Vec<StaticType>>,
    function: OnceCell<Rc<NativeFunction>>,
}

/// The natives, in global slot order, followed by the language's intrinsics.
/// A native's type and function are made the first time they're asked for,
/// and kept.
pub struct Natives {
    natives: Vec<Native>,
    /// The opaque types the registries declared, which the natives'
    /// signatures and the program may name.
    opaque_types: OpaqueTypes,
    intrinsics: Vec<IntrinsicFunction>,
    /// The op each native does, if it's one, in global slot order: the
    /// compiler writes a call resolved to one as the op's instruction.
    ops: Rc<[Option<NativeOp>]>,
}

impl Default for Natives {
    /// No natives, and the intrinsics.
    fn default() -> Self {
        Self {
            natives: Vec::new(),
            opaque_types: OpaqueTypes::new(),
            intrinsics: IntrinsicFunction::all(),
            ops: Rc::new([]),
        }
    }
}

impl Natives {
    /// Adds the natives and opaque types of `registry` after the ones
    /// already here. An opaque type may be declared once, and not with the
    /// name of a built-in type.
    pub fn extend(&mut self, registry: FunctionRegistry<NativeSpec>) {
        for &opaque in registry.opaque_types() {
            let name = opaque.name();
            assert!(
                NamedType::builtin(name).is_none(),
                "internal error: the opaque type {name} has the name of a built-in type"
            );
            assert!(
                self.opaque_types.declare(opaque),
                "internal error: the opaque type {name} is declared twice"
            );
        }
        let specs = registry.into_vec();
        self.ops = self
            .ops
            .iter()
            .copied()
            .chain(specs.iter().map(|spec| spec.op))
            .collect();
        self.natives.extend(specs.into_iter().map(|spec| Native {
            name: spec.name,
            documentation: spec.documentation,
            make_type: Cell::new(Some(spec.static_type)),
            make_func: Cell::new(Some(spec.func)),
            static_type: OnceCell::new(),
            type_parameters: OnceCell::new(),
            function: OnceCell::new(),
        }));
    }

    /// How many natives there are, not counting the intrinsics.
    #[must_use]
    pub fn len(&self) -> usize {
        self.natives.len()
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.natives.is_empty()
    }

    #[must_use]
    pub fn documentation(&self, slot: usize) -> Option<&str> {
        self.natives[slot].documentation.as_deref()
    }

    /// The native in `slot`, made the first time it's asked for.
    #[must_use]
    pub fn function(&self, slot: usize) -> &Rc<NativeFunction> {
        let native = &self.natives[slot];
        native.function.get_or_init(|| {
            let make = native
                .make_func
                .take()
                .expect("internal error: a native's function is made once");
            Rc::new(NativeFunction {
                name: native.name.to_string(),
                documentation: native.documentation.as_deref().map(str::to_string),
                static_type: self.native_type(native).clone(),
                func: make(),
            })
        })
    }

    /// The op each native does, if it's one, in global slot order.
    #[must_use]
    pub fn ops(&self) -> Rc<[Option<NativeOp>]> {
        Rc::clone(&self.ops)
    }

    /// The language's intrinsics, whose global slots follow the natives'.
    #[must_use]
    pub fn intrinsics(&self) -> &[IntrinsicFunction] {
        &self.intrinsics
    }

    /// The type of `native`, made the first time it's asked for.
    fn native_type<'a>(&self, native: &'a Native) -> &'a StaticType {
        native.static_type.get_or_init(|| {
            let make = native
                .make_type
                .take()
                .expect("internal error: a native's type is made once");
            make(&self.opaque_types)
        })
    }
}

/// A native's slot is its position among the natives, and the intrinsics'
/// slots follow them.
impl Builtins for Natives {
    fn count(&self) -> usize {
        self.natives.len() + self.intrinsics.len()
    }

    fn name(&self, slot: usize) -> &str {
        match slot.checked_sub(self.natives.len()) {
            None => self.natives[slot].name,
            Some(index) => &self.intrinsics[index].name,
        }
    }

    fn static_type(&self, slot: usize) -> &StaticType {
        match slot.checked_sub(self.natives.len()) {
            None => self.native_type(&self.natives[slot]),
            Some(index) => &self.intrinsics[index].static_type,
        }
    }

    fn type_parameters(&self, slot: usize) -> Cow<'_, [StaticType]> {
        match self.natives.get(slot) {
            Some(native) => Cow::Borrowed(
                native
                    .type_parameters
                    .get_or_init(|| self.native_type(native).declared_type_parameters()),
            ),
            None => Cow::Owned(self.static_type(slot).declared_type_parameters()),
        }
    }

    fn intrinsic(&self, slot: usize) -> Option<Intrinsic> {
        let index = slot.checked_sub(self.natives.len())?;
        Some(self.intrinsics[index].intrinsic)
    }

    fn opaque_types(&self) -> &OpaqueTypes {
        &self.opaque_types
    }
}
