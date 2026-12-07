//! The types a program can name, such as `Int` and `Option`, each with how
//! the type it names is made from the type arguments written after it.

use crate::StaticType;
use std::borrow::Cow;
use std::fmt;

/// A type's name and how to make the type it names from the type arguments
/// written after it: `Int` takes none and is [`StaticType::Int`], and
/// `Option` takes one, so `Option<String>` is an [`StaticType::Option`] of a
/// [`StaticType::String`].
#[derive(Debug, Clone)]
pub struct TypeConstructor {
    name: &'static str,
    make: Make,
}

/// How a [`TypeConstructor`] makes its type.
#[derive(Debug, Clone)]
enum Make {
    /// It takes no type arguments and is this type, as `Int` is.
    Type(StaticType),
    /// It takes one type argument and is this around it, as `Option` is in
    /// `Option<Int>`.
    Around(fn(Box<StaticType>) -> StaticType),
}

/// The types every program can name, in the order the name resolver
/// declares them.
const BUILTIN: &[TypeConstructor] = &[
    TypeConstructor::plain("Any", StaticType::Any),
    TypeConstructor::plain("Never", StaticType::Never),
    TypeConstructor::plain("Bool", StaticType::Bool),
    TypeConstructor::plain("Number", StaticType::Number),
    TypeConstructor::plain("Float", StaticType::Float),
    TypeConstructor::plain("Int", StaticType::Int),
    TypeConstructor::plain("String", StaticType::String),
    TypeConstructor::around("Option", StaticType::Option),
    TypeConstructor::around("Iterable", StaticType::Iterable),
    TypeConstructor::plain("Range", StaticType::Range),
    TypeConstructor::plain("RangeFrom", StaticType::RangeFrom),
    TypeConstructor::around("Lazy", StaticType::Lazy),
    TypeConstructor::around("MinHeap", StaticType::MinHeap),
    TypeConstructor::around("MaxHeap", StaticType::MaxHeap),
    TypeConstructor::around("Deque", StaticType::Deque),
];

impl TypeConstructor {
    /// `name`, which takes no type arguments and names `typ`.
    const fn plain(name: &'static str, typ: StaticType) -> Self {
        Self {
            name,
            make: Make::Type(typ),
        }
    }

    /// `name`, which takes one type argument and names what `make` makes
    /// around it.
    const fn around(name: &'static str, make: fn(Box<StaticType>) -> StaticType) -> Self {
        Self {
            name,
            make: Make::Around(make),
        }
    }

    /// The name a program writes it as: `Option`.
    pub fn name(&self) -> &'static str {
        self.name
    }

    /// How many type arguments it takes: 0 for `Int`, 1 for `Option`.
    pub fn arity(&self) -> usize {
        match self.make {
            Make::Type(_) => 0,
            Make::Around(_) => 1,
        }
    }

    /// The type it names with the type arguments `args`, which must be as
    /// many as it takes: `Option` with `[Int]` is `Option<Int>`, while
    /// `Option` with none is an error.
    pub fn apply(&self, args: Vec<StaticType>) -> Result<StaticType, StaticTypeConstructionError> {
        let name = self.name;
        match &self.make {
            Make::Type(typ) if args.is_empty() => Ok(typ.clone()),
            Make::Type(_) => Err(StaticTypeConstructionError::new(
                format!("type `{name}` does not take generic arguments"),
                format!("Remove the generic arguments from `{name}`."),
            )),
            Make::Around(make) => {
                if let Ok([arg]) = <[StaticType; 1]>::try_from(args) {
                    return Ok(make(Box::new(arg)));
                }
                let arity = self.arity();
                Err(StaticTypeConstructionError::new(
                    format!("type `{name}` expects exactly {arity} generic arguments"),
                    format!("Use `{name}<...>` with {arity} type arguments."),
                ))
            }
        }
    }
}

/// The types a program can name, by name. The built-in ones are `Int`,
/// `Option`, `Deque` and the others of [`Self::builtin`]; `Rational` isn't
/// one, as a program can't name it.
#[derive(Debug, Clone)]
pub struct TypeConstructors {
    constructors: Cow<'static, [TypeConstructor]>,
}

impl TypeConstructors {
    /// The types every program can name: `Int`, `Option` and the like.
    pub fn builtin() -> Self {
        Self {
            constructors: Cow::Borrowed(BUILTIN),
        }
    }

    /// The type named `name`, if there is one.
    pub fn get(&self, name: &str) -> Option<&TypeConstructor> {
        self.constructors
            .iter()
            .find(|constructor| constructor.name == name)
    }

    /// Every type, in the order they're listed in.
    pub fn iter(&self) -> impl Iterator<Item = &TypeConstructor> {
        self.constructors.iter()
    }

    /// The name of every type, in the order they're listed in.
    pub fn names(&self) -> impl Iterator<Item = &'static str> {
        self.iter().map(TypeConstructor::name)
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

    /// The error for `name`, which no type has.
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
    fn a_name_makes_its_type_from_as_many_type_arguments_as_it_takes() {
        let types = TypeConstructors::builtin();
        let option = types.get("Option").expect("Option is built in");
        assert_eq!(option.arity(), 1);
        assert_eq!(
            option.apply(vec![StaticType::Int]),
            Ok(StaticType::Option(Box::new(StaticType::Int)))
        );
        assert!(option.apply(vec![]).is_err());
        let int = types.get("Int").expect("Int is built in");
        assert_eq!(int.apply(vec![]), Ok(StaticType::Int));
        assert!(int.apply(vec![StaticType::Int]).is_err());
    }
}
