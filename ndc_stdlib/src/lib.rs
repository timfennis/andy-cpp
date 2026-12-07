use ndc_core::FunctionRegistry;
use ndc_vm::NativeSpec;

pub mod aoc;
pub mod cmp;
pub mod deque;
pub mod file;
pub mod hash_map;
pub mod heap;
pub mod index;
pub mod lazy;
pub mod list;
pub mod math;
pub mod range;
pub mod sequence;
pub mod string;
pub mod value;
pub mod vector;

#[cfg(feature = "crypto")]
pub mod crypto;
#[cfg(feature = "rand")]
pub mod rand;
#[cfg(feature = "regex")]
pub mod regex;
#[cfg(feature = "serde")]
pub mod serde;
#[cfg(feature = "z3")]
pub mod z3;

pub fn register(env: &mut FunctionRegistry<NativeSpec>) {
    aoc::register(env);
    cmp::register(env);
    #[cfg(feature = "crypto")]
    crypto::register(env);
    deque::register(env);
    file::register(env);
    file::register_io(env);
    hash_map::register(env);
    heap::register(env);
    index::register(env);
    lazy::register(env);
    list::ops::register(env);
    list::register(env);
    math::register(env);
    #[cfg(feature = "rand")]
    rand::register(env);
    #[cfg(feature = "regex")]
    regex::register(env);
    range::register(env);
    sequence::extra::register(env);
    sequence::register(env);
    #[cfg(feature = "serde")]
    serde::register(env);
    string::register(env);
    value::register(env);
    vector::register(env);
    #[cfg(feature = "z3")]
    z3::register(env);
}

/// The `N` arguments of a native that takes `N`, as an array to take apart:
/// `let [left, right] = exactly(args);`. The analyser picks an overload by
/// its number of arguments, a checked function checks the count, and a
/// map's default function takes none, so another count is an internal
/// error, which panics.
pub(crate) fn exactly<const N: usize>(args: &[ndc_vm::value::Value]) -> &[ndc_vm::value::Value; N] {
    args.try_into().unwrap_or_else(|_| {
        panic!(
            "internal error: a native that takes {N} arguments got {}",
            args.len()
        )
    })
}

/// Every native `register` declares, made: for tests that look at their
/// types and documentation.
#[cfg(test)]
pub(crate) fn built(
    register: fn(&mut FunctionRegistry<NativeSpec>),
) -> Vec<std::rc::Rc<ndc_vm::NativeFunction>> {
    let mut registry = FunctionRegistry::default();
    register(&mut registry);
    let mut natives = ndc_vm::Natives::default();
    natives.extend(registry);
    (0..natives.len())
        .map(|slot| std::rc::Rc::clone(natives.function(slot)))
        .collect()
}

#[cfg(test)]
mod tests {
    use super::*;
    use ndc_core::{StaticType, TypeCtor};

    /// A call that fits two overloads in one scope must find one of them
    /// more specific, so it never has to choose between generic overloads.
    #[test]
    fn no_two_overloads_tie() {
        let registry = built(register);
        let natives = registry
            .iter()
            .map(|function| (function.name.clone(), function.static_type.clone()))
            .collect::<Vec<_>>();
        assert_eq!(ndc_analyser::tied_natives(&natives), Vec::<String>::new());
    }

    /// `Iterable<T>` takes any kind of sequence, which only a parameter can
    /// do, or what a function passed for one returns, as `flat_map`'s
    /// callback does. What a function returns is one kind of sequence.
    #[test]
    fn an_iterable_is_only_a_parameter() {
        let iterable = |typ: &StaticType| {
            typ.contains(&|part| matches!(part, StaticType::Named(TypeCtor::Iterable, _)))
        };
        let registry = built(register);
        for function in registry.iter() {
            let StaticType::Function {
                parameters,
                return_type,
            } = &function.static_type
            else {
                continue;
            };
            assert!(
                !iterable(return_type),
                "{} returns an Iterable",
                function.name
            );
            for parameter in parameters.iter().flatten() {
                let nested = match parameter {
                    StaticType::Named(TypeCtor::Iterable, element) => iterable(&element[0]),
                    StaticType::Function {
                        parameters,
                        return_type,
                    } => {
                        parameters.iter().flatten().any(iterable)
                            || matches!(&**return_type, StaticType::Named(TypeCtor::Iterable, element) if iterable(&element[0]))
                            || (!matches!(&**return_type, StaticType::Named(TypeCtor::Iterable, _))
                                && iterable(return_type))
                    }
                    other => iterable(other),
                };
                assert!(
                    !nested,
                    "{} takes an Iterable inside another type",
                    function.name
                );
            }
        }
    }
}
