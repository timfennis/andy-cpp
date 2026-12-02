pub mod chunk;
pub mod compiler;
pub mod disassemble;
pub mod duration;
pub mod error;
pub mod hash_map;
pub mod instr;
mod io;
pub mod iterator;
pub mod lazy;
pub mod memo;
mod native_op;
mod natives;
#[cfg(feature = "trace")]
#[allow(clippy::print_stderr)]
pub mod tracer;
pub mod value;
mod vm;

pub use io::{InputSource, OutputSink};
pub use native_op::{AGGREGATES_OF_ANY_SIZE, NativeOp, integer_overflow};
pub use natives::{NativeSpec, Natives};
pub use vm::*;

pub use compiler::CompileError;
pub use error::{Help, VmError};
pub use iterator::ValueIter;
pub use lazy::{Lazy, LazyCursor, Step};
pub use value::*;

#[cfg(test)]
mod test {
    use crate::{Object, Value};
    use ndc_core::StaticType;
    use std::cell::RefCell;
    use std::rc::Rc;

    #[test]
    fn a_value_is_16_bytes() {
        assert_eq!(size_of::<Value>(), 16)
    }

    /// Every tuple, list, map and function value is an `Rc<Object>`, so a
    /// bigger variant makes each of their allocations bigger: a function
    /// held whole in a map's default made it 72 bytes, and a program making
    /// many tuples ran 5% more instructions.
    #[test]
    fn an_object_is_56_bytes() {
        assert_eq!(size_of::<Object>(), 56)
    }

    /// Every native returns a `Result` of a value or an error, so a bigger
    /// error makes the VM's loop run more instructions.
    #[test]
    fn an_error_is_56_bytes() {
        assert_eq!(size_of::<crate::VmError>(), 56)
    }

    /// A struct's constructor, getter, and setter must each display
    /// distinctly, so `ndc disassemble` output tells them apart.
    #[test]
    fn struct_accessors_display_distinctly() {
        use crate::value::Function;
        use ndc_core::r#struct::StructRegistry;

        let mut registry = StructRegistry::default();
        let id = registry.register("Point", vec![("x".to_string(), StaticType::Int)]);
        let info = Rc::clone(&registry[id]);

        let constructor = Function::struct_constructor(Rc::clone(&info));
        let getter = Function::struct_getter(Rc::clone(&info), 0);
        let setter = Function::struct_setter(info, 0);

        assert_eq!(constructor.to_string(), "<fn Point>");
        assert_eq!(getter.to_string(), "<fn Point.x>");
        assert_eq!(setter.to_string(), "<fn Point.x=>");
    }

    #[test]
    fn a_cyclic_values_diagnostic_type_falls_back_to_any() {
        let list = Rc::new(Object::List(RefCell::new(Vec::new())));
        let value = Value::Object(Rc::clone(&list));
        let Object::List(elements) = list.as_ref() else {
            unreachable!();
        };
        elements
            .borrow_mut()
            .extend(std::iter::repeat_n(value.clone(), 8));

        assert_eq!(
            value.diagnostic_type(),
            StaticType::List(Box::new(StaticType::Any))
        );

        // Break the reference cycle so the test does not leak its allocations.
        elements.borrow_mut().clear();
    }
}
