//! The names of types. A type a program writes by its name, such as `Int`
//! or `Option<Int>`, is a [`TypeCtor`] applied to the type arguments written
//! after the name, and a type name names either such a constructor or a
//! whole type: see [`NamedType`].

use crate::r#struct::StructId;
use crate::{OpaqueType, OpaqueTypes, StaticType};
use std::fmt;

/// What makes a named type from its type arguments: `Int` is `Int` applied
/// to none, `Option<String>` is `Option` applied to `String`, `[Int]` is
/// `List` applied to `Int` and `%{String: Int}` is `Map` applied to `String`
/// and `Int`. A struct the program declares is one too. Two named types are
/// the same when their constructors and their type arguments are.
#[derive(Debug, Clone, Eq, PartialEq, Hash)]
pub enum TypeCtor {
    Bool,
    Number,
    Float,
    Int,
    String,
    /// A range with an end, `a..b` or `a..=b`: a value that iterates as its
    /// `Int`s, every time it's iterated.
    Range,
    /// A range without an end, `a..`.
    RangeFrom,
    Option,
    /// What a value of a kind of sequence iterates as, which only a parameter
    /// is: `[Int]` passes for an `Iterable<Int>`.
    Iterable,
    /// `[T]`.
    List,
    /// A lazy sequence: what `lazy(xs)` makes, and the functions that take
    /// one give. It describes how to make its elements, which a `for` loop
    /// or a function that takes a `Lazy` does each time it reads it. It
    /// isn't an `Iterable<T>`: a function that takes one may not be able to
    /// run the functions the sequence calls.
    Lazy,
    MinHeap,
    MaxHeap,
    Deque,
    /// `%{K: V}`, and `%{K}`, a set, which is a `%{K: ()}` and iterates as
    /// its keys.
    Map,
    /// A struct the program declares, as `Point`, which takes no type
    /// arguments.
    Struct {
        id: StructId,
        name: Box<str>,
    },
    /// A type a native library declares, which takes no type arguments.
    /// Its values are `Object::Opaque`, and only its natives look inside.
    Opaque(&'static OpaqueType),
}

impl TypeCtor {
    /// How many type arguments it takes: none for `Int`, one for `Option`,
    /// two for a map's key and value.
    #[must_use]
    pub fn arity(&self) -> usize {
        match self {
            Self::Bool
            | Self::Number
            | Self::Float
            | Self::Int
            | Self::String
            | Self::Range
            | Self::RangeFrom
            | Self::Struct { .. }
            | Self::Opaque(_) => 0,
            Self::Option
            | Self::Iterable
            | Self::List
            | Self::Lazy
            | Self::MinHeap
            | Self::MaxHeap
            | Self::Deque => 1,
            Self::Map => 2,
        }
    }

    /// Its name: `Option`. A program writes a list as `[T]` and a map as
    /// `%{K: V}` instead.
    #[must_use]
    pub fn name(&self) -> &str {
        match self {
            Self::Bool => "Bool",
            Self::Number => "Number",
            Self::Float => "Float",
            Self::Int => "Int",
            Self::String => "String",
            Self::Range => "Range",
            Self::RangeFrom => "RangeFrom",
            Self::Option => "Option",
            Self::Iterable => "Iterable",
            Self::List => "List",
            Self::Lazy => "Lazy",
            Self::MinHeap => "MinHeap",
            Self::MaxHeap => "MaxHeap",
            Self::Deque => "Deque",
            Self::Map => "Map",
            Self::Struct { name, .. } => name,
            Self::Opaque(opaque) => opaque.name(),
        }
    }
}

/// What a type name names: a constructor, which makes a type of the type
/// arguments written after the name, as `Option` does in `Option<Int>`, or a
/// type, which takes none, as `Any` does, and `T` in `fn f<T>(x: T)`.
#[derive(Debug, Clone, Eq, PartialEq)]
pub enum NamedType {
    Constructor(TypeCtor),
    Type(StaticType),
}

impl NamedType {
    /// The type names every program has, and what each names, in the order
    /// the name resolver declares them. `Rational` isn't one, as a program
    /// can't name it.
    pub const BUILTIN: &'static [(&'static str, Self)] = &[
        ("Any", Self::Type(StaticType::Any)),
        ("Never", Self::Type(StaticType::Never)),
        ("Bool", Self::Constructor(TypeCtor::Bool)),
        ("Number", Self::Constructor(TypeCtor::Number)),
        ("Float", Self::Constructor(TypeCtor::Float)),
        ("Int", Self::Constructor(TypeCtor::Int)),
        ("String", Self::Constructor(TypeCtor::String)),
        ("Option", Self::Constructor(TypeCtor::Option)),
        ("Iterable", Self::Constructor(TypeCtor::Iterable)),
        ("Range", Self::Constructor(TypeCtor::Range)),
        ("RangeFrom", Self::Constructor(TypeCtor::RangeFrom)),
        ("Lazy", Self::Constructor(TypeCtor::Lazy)),
        ("MinHeap", Self::Constructor(TypeCtor::MinHeap)),
        ("MaxHeap", Self::Constructor(TypeCtor::MaxHeap)),
        ("Deque", Self::Constructor(TypeCtor::Deque)),
    ];

    /// The type names every program has, in the order the name resolver
    /// declares them.
    pub fn builtin_names() -> impl Iterator<Item = &'static str> {
        Self::BUILTIN.iter().map(|(name, _)| *name)
    }

    /// What the built-in type name `name` names, if it's one.
    #[must_use]
    pub fn builtin(name: &str) -> Option<&'static Self> {
        Self::BUILTIN
            .iter()
            .find(|(builtin, _)| *builtin == name)
            .map(|(_, named)| named)
    }

    /// What `name` names if it's a built-in type name or one of the
    /// `opaque` types the natives declare.
    #[must_use]
    pub fn builtin_or_opaque(name: &str, opaque: &OpaqueTypes) -> Option<Self> {
        Self::builtin(name).cloned().or_else(|| {
            opaque
                .get(name)
                .map(|opaque| Self::Constructor(TypeCtor::Opaque(opaque)))
        })
    }

    /// The type `name`, which names this, names with the type arguments
    /// `args`, which must be as many as it takes: `Option` with `Int` is
    /// `Option<Int>`, while `Option` with none, or `Int` with any, is an
    /// error.
    pub fn apply(
        &self,
        name: &str,
        args: Vec<StaticType>,
    ) -> Result<StaticType, StaticTypeConstructionError> {
        let arity = match self {
            Self::Constructor(ctor) => ctor.arity(),
            Self::Type(_) => 0,
        };
        if args.len() != arity {
            return Err(if arity == 0 {
                StaticTypeConstructionError::new(
                    format!("type `{name}` does not take generic arguments"),
                    format!("Remove the generic arguments from `{name}`."),
                )
            } else {
                StaticTypeConstructionError::new(
                    format!("type `{name}` expects exactly {arity} generic arguments"),
                    format!("Use `{name}<...>` with {arity} type arguments."),
                )
            });
        }
        Ok(match self {
            Self::Constructor(ctor) => StaticType::Named(ctor.clone(), args.into_boxed_slice()),
            Self::Type(typ) => typ.clone(),
        })
    }
}

/// Why a type name and its type arguments name no type: `Option<Int, Int>`
/// gives `Option` too many.
#[derive(Debug, Clone, Eq, PartialEq)]
pub struct StaticTypeConstructionError {
    message: String,
    help_text: String,
}

impl StaticTypeConstructionError {
    fn new<M: Into<String>, H: Into<String>>(message: M, help_text: H) -> Self {
        Self {
            message: message.into(),
            help_text: help_text.into(),
        }
    }

    /// The error for `name`, which names no type.
    pub(crate) fn unknown(name: &str) -> Self {
        match name {
            "Iterator" => Self::new(
                "unknown type `Iterator`",
                "`enumerate`, `take` and the like give a list, and `xs.lazy` gives a `Lazy<T>`, which makes its elements as it's read.",
            ),
            _ => Self::new(
                format!("unknown type `{name}`"),
                "Use a valid type name in this annotation.",
            ),
        }
    }

    pub fn help_text(&self) -> &str {
        &self.help_text
    }
}

impl fmt::Display for StaticTypeConstructionError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.message.fmt(f)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_name_makes_its_type_of_as_many_type_arguments_as_it_takes() {
        let option = NamedType::builtin("Option").expect("Option is built in");
        assert_eq!(
            option.apply("Option", vec![StaticType::int()]),
            Ok(StaticType::option(StaticType::int()))
        );
        assert!(option.apply("Option", vec![]).is_err());
        let int = NamedType::builtin("Int").expect("Int is built in");
        assert_eq!(int.apply("Int", vec![]), Ok(StaticType::int()));
        assert!(int.apply("Int", vec![StaticType::int()]).is_err());
        let any = NamedType::builtin("Any").expect("Any is built in");
        assert_eq!(any.apply("Any", vec![]), Ok(StaticType::Any));
        assert!(any.apply("Any", vec![StaticType::int()]).is_err());
    }

    #[test]
    fn a_number_a_program_cannot_name_has_no_type_name() {
        assert!(NamedType::builtin("Rational").is_none());
        assert!(NamedType::builtin("Complex").is_none());
    }

    #[test]
    fn each_built_in_constructor_is_named_by_its_name() {
        for (name, named) in NamedType::BUILTIN {
            if let NamedType::Constructor(ctor) = named {
                assert_eq!(ctor.name(), *name);
            }
        }
    }
}
