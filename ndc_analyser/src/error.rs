use crate::types::Unshared;
use itertools::Itertools;
use ndc_core::{StaticType, StaticTypeConstructionError, TypeCtor};
use ndc_lexer::Span;
use ndc_resolver::NameResolutionError;

#[derive(thiserror::Error, Debug, PartialEq, Eq)]
#[error("{text}")]
pub struct AnalysisError {
    text: String,
    span: Span,
    /// What it says at `span`, if anything more than that it's there.
    label: Option<String>,
    help_text: Option<String>,
    /// Other places that explain the error, each with what it says there.
    notes: Vec<(Span, String)>,
}

impl From<NameResolutionError> for AnalysisError {
    fn from(error: NameResolutionError) -> Self {
        Self {
            help_text: error.help_text(),
            ..Self::new(error.to_string(), error.span())
        }
    }
}

impl AnalysisError {
    /// An error that says `text` at `span`, with no help or notes.
    fn new(text: impl Into<String>, span: Span) -> Self {
        Self {
            text: text.into(),
            span,
            label: None,
            help_text: None,
            notes: Vec::new(),
        }
    }

    pub fn span(&self) -> Span {
        self.span
    }

    /// What the error says at its span, as `this is a Float`, if anything
    /// more than that it's there.
    pub fn label(&self) -> Option<&str> {
        self.label.as_deref()
    }

    /// Advice on how to fix the error, rendered as a separate note under the
    /// snippet rather than crammed into the message.
    pub fn help_text(&self) -> Option<&str> {
        self.help_text.as_deref()
    }

    /// Other places that explain the error, each with what it says there.
    pub fn notes(&self) -> &[(Span, String)] {
        &self.notes
    }

    /// This error, found in a generic function's body while checking a call
    /// of it, as the call's error. `calls` are the calls it came through,
    /// outermost first, each with the function it calls: in
    /// `fn yy(l) => l.len(); yy(5)`, the call `yy(5)` gets the error that
    /// there's no `len(Int)`, with a note at `l.len()`.
    pub(crate) fn through_calls<'a>(
        mut self,
        calls: impl IntoIterator<Item = (&'a str, Span)>,
    ) -> Self {
        let calls = calls.into_iter().collect::<Vec<_>>();
        let Some(&(outermost_function, outermost)) = calls.first() else {
            return self;
        };
        let mut notes = calls
            .windows(2)
            .map(|pair| {
                let [(caller, _), (callee, call)] = pair else {
                    unreachable!("windows of two");
                };
                (*call, format!("`{caller}` calls `{callee}` here"))
            })
            .collect::<Vec<_>>();
        let (innermost, _) = calls[calls.len() - 1];
        let label = self
            .label
            .replace(format!("in this call of `{outermost_function}`"))
            .unwrap_or_else(|| format!("`{innermost}` needs this"));
        notes.push((self.span, label));
        notes.append(&mut self.notes);
        self.notes = notes;
        self.span = outermost;
        self
    }

    /// Whether `other` says what this error says, where it says it, but for
    /// its notes.
    pub(crate) fn says_the_same_at_the_same_place(&self, other: &Self) -> bool {
        self.text == other.text
            && self.span == other.span
            && self.label == other.label
            && self.help_text == other.help_text
    }

    /// Adds the notes of `other` that this error doesn't have yet.
    pub(crate) fn add_notes_of(&mut self, other: Self) {
        for note in other.notes {
            if !self.notes.contains(&note) {
                self.notes.push(note);
            }
        }
    }

    /// What a function that returns a set, where a function returning any
    /// kind of sequence is expected, is told.
    pub(crate) const SET_RETURNED_AS_SEQUENCE: &str = "a function that returns a set doesn't give its elements here: return `.keys()`, a list of them";

    /// What a function value that would be given a set where it takes any
    /// kind of sequence is told.
    pub(crate) const SET_PASSED_TO_FUNCTION_VALUE: &str = "a function passed as a value doesn't get a set's elements: pass it `.keys()`, a list of them";

    /// This error with a note at `span` saying `note`.
    pub(crate) fn with_note(mut self, span: Span, note: &str) -> Self {
        self.notes.push((span, note.to_string()));
        self
    }

    /// This error with `help` as its help.
    pub(crate) fn with_help(self, help: impl Into<String>) -> Self {
        Self {
            help_text: Some(help.into()),
            ..self
        }
    }

    pub(crate) fn invalid_type_annotation(err: &StaticTypeConstructionError, span: Span) -> Self {
        Self::new(err.to_string(), span).with_help(err.help_text())
    }

    /// `name::<…>` given `given` type arguments, where the functions `name`
    /// can mean take `counts` of them: `[0]` when none takes any.
    pub(crate) fn wrong_type_argument_count(
        name: &str,
        counts: &[usize],
        given: usize,
        span: Span,
    ) -> Self {
        let plural = |count: usize| if count == 1 { "" } else { "s" };
        let takes = match counts {
            [] | [0] => "takes no type arguments".to_string(),
            [count] => format!("takes {count} type argument{}", plural(*count)),
            [fewer @ .., most] => format!(
                "takes {} or {most} type arguments",
                fewer.iter().map(ToString::to_string).join(", ")
            ),
        };
        let text = format!(
            "`{name}` {takes}, but {given} {} given",
            if given == 1 { "was" } else { "were" }
        );
        let error = Self::new(text, span);
        if counts.iter().all(|&count| count == 0) {
            error.with_help(format!("call it without them: `{name}(…)`"))
        } else {
            error
        }
    }

    /// A function declared in a function or a block, which has one type,
    /// declaring type parameters, as `fn g<T>` in `fn f() { fn g<T>(x: T) {} }`.
    pub(crate) fn type_parameters_of_a_local_function(name: &str, span: Span) -> Self {
        Self::new(
            format!("only a function declared at the top level can have type parameters, and `{name}` isn't"),
            span,
        )
        .with_help(format!(
            "declare `{name}` outside of any function or block, or leave out its type parameters"
        ))
    }

    /// A named function declared inside an expression rather than as a
    /// statement, as `fn f` in `false and fn f() { true }` or in
    /// `print(fn f() { 1 })`.
    pub(crate) fn function_declared_in_an_expression(name: &str, span: Span) -> Self {
        Self::new(
            format!("only a statement can declare a named function, and `{name}` is declared inside an expression"),
            span,
        )
        .with_help(format!(
            "declare `{name}` on a line of its own before the code that uses it, or write an anonymous function here, as in `fn(x) => x + 1`"
        ))
    }

    /// The type parameter `name` of `function`, which its body settled as
    /// `typ`, or left unused, so it's no type parameter.
    pub(crate) fn type_parameter_is_not_generic(
        function: &str,
        name: &str,
        typ: &StaticType,
        span: Span,
    ) -> Self {
        if *typ == StaticType::Unknown {
            return Self::new(
                format!("the type parameter `{name}` of `{function}` is never used"),
                span,
            )
            .with_help(format!(
                "use `{name}` in the type of a parameter or of what `{function}` returns, or leave it out"
            ));
        }
        Self::new(
            format!("the type parameter `{name}` of `{function}` is always `{typ}`"),
            span,
        )
        .with_help(format!(
            "a type parameter stands for any type the caller picks; write `{typ}` instead of `{name}` if that's the only one it can be"
        ))
    }

    /// Two type parameters of `function`, `first` and `second`, that its
    /// body made the same.
    pub(crate) fn type_parameters_are_the_same(
        function: &str,
        first: &str,
        second: &str,
        span: Span,
    ) -> Self {
        Self::new(
            format!("the type parameters `{first}` and `{second}` of `{function}` are always the same type"),
            span,
        )
        .with_help(format!("use `{first}` for both"))
    }

    /// `cast(x)` or `cast?(x)` without the type it casts to.
    pub(crate) fn cast_without_a_target(name: &str, span: Span) -> Self {
        Self::new(
            format!("`{name}` needs the type it casts to as a type argument"),
            span,
        )
        .with_help(format!("write `{name}::<T>(x)`, as in `{name}::<Int>(x)`"))
    }

    /// A call of `cast` or `cast?` with other than one type argument and one
    /// value, as `cast::<Int>(1, 2)`.
    pub(crate) fn cast_takes_a_type_and_a_value(name: &str, span: Span) -> Self {
        Self::new(
            format!("`{name}` takes one type argument and one value"),
            span,
        )
        .with_help(format!("write `{name}::<T>(x)`, as in `{name}::<Int>(x)`"))
    }

    /// `name::<…>` in `name`'s own body with type arguments other than its
    /// own type parameters, as `f::<Int>` in `fn f<T>(x: T)`, which would
    /// need a version of `f` for them while `f` is still being worked out.
    pub(crate) fn recursive_type_arguments(name: &str, parameters: &[String], span: Span) -> Self {
        Self::new(
            format!("a use of `{name}` in its own body passes its own type parameters on"),
            span,
        )
        .with_help(format!("write `{name}::<{}>`", parameters.join(", ")))
    }

    /// A pattern of `names` names for a tuple of `values` values, the value
    /// or the annotation of `let (a, b): (Int, Int, Int) = …`.
    pub(crate) fn tuple_arity_mismatch(names: usize, values: usize, span: Span) -> Self {
        Self::new(
            format!(
                "mismatched tuple arity: {names} names can't take apart a tuple of {values} values"
            ),
            span,
        )
    }

    pub(crate) fn mismatched_types(found: &StaticType, expected: &StaticType, span: Span) -> Self {
        Self {
            help_text: if *found == StaticType::Any {
                Some(cast_out_of_any(&expected.to_string()))
            } else {
                has_unknown(std::slice::from_ref(found)).then(annotate_the_unknown)
            },
            ..Self::new(
                format!("mismatched types: found {found} but expected {expected}"),
                span,
            )
        }
    }

    /// A value of type `found` assigned to the variable `name`, which holds
    /// values of type `expected`, as in `let x = 0; x = "a"`: the error is
    /// at the value, with a note where `name` is declared, which decided
    /// its type.
    pub(crate) fn assigned_to_variable(
        name: &str,
        found: &StaticType,
        expected: &StaticType,
        span: Span,
        declared_at: Option<Span>,
    ) -> Self {
        let error = Self {
            text: format!(
                "can't assign {} to `{name}`, which holds {}",
                with_article(found),
                with_article(expected)
            ),
            label: Some(format!("this is {}", with_article(found))),
            ..Self::mismatched_types(found, expected, span)
        };
        match declared_at {
            Some(declared_at) => error.with_note(
                declared_at,
                &format!("`{name}` is declared as {} here", with_article(expected)),
            ),
            None => error,
        }
    }

    /// A value of type `found` that a function returns, where it's
    /// annotated at `annotation` to return values of type `expected`, as in
    /// `fn f() -> Int { "a" }`: the error is at the value, with a note at
    /// the annotation. `function` is the function's name, if it has one.
    pub(crate) fn returned_from_function(
        function: Option<&str>,
        found: &StaticType,
        expected: &StaticType,
        span: Span,
        annotation: Span,
    ) -> Self {
        let (text, note) = match function {
            Some(name) => (
                format!(
                    "can't return {} from `{name}`, which returns {}",
                    with_article(found),
                    with_article(expected)
                ),
                format!(
                    "`{name}` is declared to return {} here",
                    with_article(expected)
                ),
            ),
            None => (
                format!(
                    "can't return {} from a function that returns {}",
                    with_article(found),
                    with_article(expected)
                ),
                format!(
                    "the function is declared to return {} here",
                    with_article(expected)
                ),
            ),
        };
        Self {
            text,
            label: Some(format!("this is {}", with_article(found))),
            ..Self::mismatched_types(found, expected, span)
        }
        .with_note(annotation, &note)
    }

    /// Two values that have to be of one type and aren't, as the elements
    /// of `[1, "a"]` or the branches of `if c { 1 } else { "a" }`, with a
    /// label at each.
    pub(crate) fn values_share_no_type(unshared: &Unshared) -> Self {
        let Unshared {
            first: (first, first_span),
            second: (second, second_span),
            span,
            ..
        } = unshared;
        let text = format!("values of different types: {first} and {second}");
        let error = if first_span == second_span {
            Self::new(text, *span)
        } else {
            Self {
                label: Some(format!("this is {}", with_article(second))),
                ..Self::new(text, *second_span)
            }
            .with_note(*first_span, &format!("this is {}", with_article(first)))
        };
        let convert = match (first, second) {
            (StaticType::Named(TypeCtor::Int, _), StaticType::Named(TypeCtor::Float, _))
            | (StaticType::Named(TypeCtor::Float, _), StaticType::Named(TypeCtor::Int, _)) => {
                Some("float(x)")
            }
            (StaticType::Named(TypeCtor::String, _), _)
            | (_, StaticType::Named(TypeCtor::String, _)) => Some("string(x)"),
            _ => None,
        };
        let same = match convert {
            Some(convert) => format!("Convert one so both have the same type, as with `{convert}`"),
            None => "Give both the same type".to_string(),
        };
        error.with_help(format!(
            "{same}. To keep both types, declare the type `Any` where they meet: `let x: Any = …`, `-> Any` or `[Any]`"
        ))
    }

    /// A set where a function iterates it, as one `flat_map`'s function
    /// returns: only a loop, or a function given the set as an argument,
    /// goes over its elements.
    pub(crate) fn set_not_iterated_here(span: Span) -> Self {
        Self::new("a set can't be used as a sequence here", span).with_help(
            "only a `for` loop, or a call that passes the set itself, as in `s.sum()`, goes over its elements; `.keys()` gives them as a list",
        )
    }

    /// A map default that's a function taking arguments, as in
    /// `%{:fn(x: Int) => x + 1}`: a missing key calls the default with none.
    pub(crate) fn map_default_takes_arguments(function: &StaticType, span: Span) -> Self {
        Self {
            label: Some(format!("this is {}", with_article(function))),
            ..Self::new(
                "a map's default function is called without arguments, but this one takes some",
                span,
            )
        }
        .with_help(
            "a function default makes the value of each missing key and takes no arguments, as `fn() => []` in `%{:fn() => []}`",
        )
    }

    pub(crate) fn not_iterable(typ: &StaticType, span: Span) -> Self {
        Self {
            help_text: (*typ == StaticType::Any).then(|| cast_out_of_any("[Int]")),
            ..Self::new(format!("{typ} is not iterable"), span)
        }
    }

    /// A call in the body of the generic function `function` that could be
    /// the function itself or another overload of its name, while its
    /// return type isn't written.
    pub(crate) fn overloaded_recursion_needs_return_type(function: &str, span: Span) -> Self {
        Self::new(
            format!(
                "`{function}` calls itself here, where another `{function}` could be meant too, so its return type has to be written"
            ),
            span,
        )
        .with_help(format!(
            "Which `{function}` this call is depends on types that are only known when `{function}` is called, so what `{function}` returns can't be worked out from its body. Write what it returns, as in `fn {function}(...) -> Int`, or the types of its parameters, so the call is decided in the body"
        ))
    }

    /// A function whose result would have a type that contains itself.
    pub(crate) fn return_type_contains_itself(function: &str, span: Span) -> Self {
        Self::new(
            format!(
                "What `{function}` returns would have a type that contains itself, as it returns itself or a value built from what it returns"
            ),
            span,
        )
        .with_help(format!(
            "Only an `Any` can hold it, which has to be written: `fn {function}(...) -> Any`"
        ))
    }

    pub(crate) fn recursion_changes_types(function: &str, span: Span) -> Self {
        Self::new(
            format!(
                "`{function}` calls itself with types bigger than the ones it was given, so each call could need a version of `{function}` for bigger types"
            ),
            span,
        )
        .with_help(
            "A recursive call has to pass the types the function was called with. Annotate the parameter with `Any` to let them change as the program runs",
        )
    }

    /// A generic function's name used as a value where nothing says which
    /// types it takes, as `inc` in `let f: Any = inc` with
    /// `fn inc(x) => x + 1`, whose type is `fn(A) -> B`: "say which types it
    /// takes, as in `cast::<fn(A) -> B>(inc)` with types in place of `A` and
    /// `B`",
    /// which lists the type parameters of `typ` alphabetically.
    pub(crate) fn generic_function_value(function: &str, typ: &StaticType, span: Span) -> Self {
        let mut names = typ.type_parameters();
        names.sort();
        let parameters = names
            .iter()
            .map(|name| format!("`{name}`"))
            .collect::<Vec<_>>();
        let in_place = match &parameters[..] {
            [] => String::new(),
            [only] => format!(" with a type in place of {only}"),
            [rest @ .., last] => format!(" with types in place of {} and {last}", rest.join(", ")),
        };
        Self::new(
            format!(
                "`{function}` is generic, and its value here doesn't say which types it takes"
            ),
            span,
        )
        .with_help(format!(
            "A generic function's value is its version for one set of types, which must be known. Say which types it takes, as in `cast::<{typ}>({function})`{in_place}"
        ))
    }

    /// A use of a generic function whose types make `parameter` of the
    /// `pure fn` `function`, which is or is in it, take `typ`, which holds
    /// `part`: a function, a lazy sequence, a heap or an `Any`. `function` is `None` for
    /// a lambda.
    pub(crate) fn pure_fn_given_more_than_data(
        function: Option<&str>,
        parameter: &str,
        typ: &StaticType,
        part: &StaticType,
        span: Span,
    ) -> Self {
        let function = function.map_or_else(
            || "A `pure fn`".to_string(),
            |name| format!("`{name}` is a `pure fn`, which"),
        );
        Self::new(
            format!(
                "{function} only takes data, but here its parameter `{parameter}` would have type `{typ}`"
            ),
            span,
        )
        .with_help(Self::pure_fn_takes_data(part))
    }

    /// A parameter of a `pure fn` whose type `typ` holds `part`: a
    /// function, a lazy sequence, a heap or an `Any`. `function` is `None`
    /// for a lambda.
    pub(crate) fn pure_fn_parameter_takes_more_than_data(
        function: Option<&str>,
        parameter: &str,
        typ: &StaticType,
        part: &StaticType,
        span: Span,
    ) -> Self {
        let function = function.map_or_else(
            || "This `pure fn`".to_string(),
            |name| format!("`{name}` is a `pure fn`, which"),
        );
        Self::new(
            format!("{function} only takes data, but its parameter `{parameter}` has type `{typ}`"),
            span,
        )
        .with_help(Self::pure_fn_takes_data(part))
    }

    /// Why a `pure fn` can't take a value with `part` in it.
    fn pure_fn_takes_data(part: &StaticType) -> String {
        let why = match part {
            StaticType::Function { .. } => {
                "`==` says two functions are equal only when they're the same one."
            }
            StaticType::Named(TypeCtor::Lazy, _) => {
                "`==` says two lazy sequences are equal only when they're the same one."
            }
            StaticType::Named(TypeCtor::MinHeap | TypeCtor::MaxHeap, _) => {
                "`==` says two heaps are equal only when they're the same one."
            }
            _ => "An `Any` could hold a function, a lazy sequence or a heap.",
        };
        format!(
            "A `pure fn` gives a call the result of an earlier one with equal arguments, so it only takes values `==` compares by what they hold. {why}"
        )
    }

    pub(crate) fn type_too_large(function: &str, limit: usize, span: Span) -> Self {
        Self::new(
            format!("The type of `{function}` has more than {limit} parts, too many to work with"),
            span,
        )
        .with_help(
            "Each call through it makes a bigger type. Annotate a parameter or the return type with `Any` to stop it growing",
        )
    }

    pub(crate) fn tuple_index_out_of_bounds(index: i64, length: usize, span: Span) -> Self {
        Self::new(
            format!("Index {index} is out of bounds for a tuple of {length} elements"),
            span,
        )
    }

    pub(crate) fn iterable_in_an_annotation(span: Span) -> Self {
        Self::new("`Iterable<T>` can't be written in a type annotation", span).with_help(
            "A parameter without an annotation takes any kind of sequence. Say which kind a value is, as in `[Int]`",
        )
    }

    /// A cast to a type parameter that nothing settled where the function
    /// is called, as `T` in `print(f(x))` with `fn f<T>(x) => cast::<T>(x)`.
    pub(crate) fn cast_target_not_settled(span: Span) -> Self {
        Self::new(
            "nothing says what type this cast checks for".to_string(),
            span,
        )
        .with_help(
            "give the call of the function it's in its type arguments, as in `f::<Int>(x)`, or say what type its result is"
                .to_string(),
        )
    }

    pub(crate) fn impossible_cast(found: &StaticType, target: &StaticType, span: Span) -> Self {
        Self::new(format!("invalid cast: {found} can never be {target}"), span)
    }

    pub(crate) fn function_redefinition(
        name: &str,
        parameters: Option<&[StaticType]>,
        span: Span,
    ) -> Self {
        let parameters_desc = match parameters {
            Some(types) => format!("({})", types.iter().join(", ")),
            None => "variadic parameters".to_string(),
        };
        Self::new(
            format!(
                "Illegal redefinition of function '{name}' with parameters {parameters_desc} in the same scope"
            ),
            span,
        )
        .with_help(
            "Overloads in one scope need different parameter types, so annotate a parameter's type to tell them apart",
        )
    }

    /// A call that several overloads take, none more specific than the
    /// others: `f(1, 2)` with `f(a: Int, b)` and `f(a, b: Int)`.
    pub(crate) fn ambiguous_call(
        name: &str,
        arguments: &[StaticType],
        overloads: &[String],
        span: Span,
    ) -> Self {
        Self::new(
            format!(
                "The call {name}({}) is ambiguous: {} all take it, and none is more specific than the others",
                arguments.iter().join(", "),
                overloads.join(", "),
            ),
            span,
        )
        .with_help(
            "Annotate the parameters of one of them so it's more specific, or cast an argument so only one takes it",
        )
    }

    pub(crate) fn tied_overloads(
        name: &str,
        parameters: &[String],
        earlier: &[String],
        span: Span,
    ) -> Self {
        Self::new(
            format!(
                "A call could fit both {name}({}) and {name}({}), declared earlier in the same scope, and neither is more specific",
                parameters.join(", "),
                earlier.join(", "),
            ),
            span,
        )
        .with_help(
            "A parameter without a type annotation (`_` here) takes any argument the body can work with. Annotate the parameters so that one overload is more specific, or so that they take different arguments",
        )
    }

    pub(crate) fn unable_to_index_into(typ: &StaticType, span: Span) -> Self {
        Self::new(format!("Unable to index into {typ}"), span)
    }

    pub(crate) fn unable_to_unpack_type(typ: &StaticType, span: Span) -> Self {
        Self {
            help_text: (*typ == StaticType::Any).then(|| {
                "An `Any` could hold anything. Cast it to say what it holds, as in `cast::<(Int, Int)>(value)`"
                    .to_string()
            }),
            ..Self::new(format!("Invalid unpacking of {typ}"), span)
        }
    }

    /// `hides_functions` says whether the variable hides functions with its
    /// name further out, which the help then explains.
    pub(crate) fn variable_rejects_arguments(
        name: &str,
        variable_type: &StaticType,
        types: &[StaticType],
        hides_functions: bool,
        span: Span,
    ) -> Self {
        let text = match variable_type {
            StaticType::Function { .. } => format!(
                "The variable '{name}' holds a function that doesn't accept the arguments '{}'",
                types.iter().join(", ")
            ),
            other => format!("The variable '{name}' is {other}, which can't be called"),
        };
        let help_text = if hides_functions {
            Some(format!(
                "A variable hides the functions named '{name}' further out: it doesn't join their overloads"
            ))
        } else if *variable_type == StaticType::Any {
            Some(cast_out_of_any("fn(Int) -> Int"))
        } else if let StaticType::Function {
            parameters: Some(parameters),
            ..
        } = variable_type
        {
            let takes = parameters.iter().join(", ");
            Some(if has_unknown(parameters) {
                format!(
                    "'{name}' takes ({takes}): nothing said what its parameters are when it was made, as on a REPL line of its own. Annotate them, as in `fn(x: Int) => …`"
                )
            } else {
                format!(
                    "A function stored in a variable has one type: '{name}' takes ({takes}). One declared as `fn {name}(…)` takes the types each call gives it"
                )
            })
        } else {
            None
        };
        Self {
            help_text,
            ..Self::new(text, span)
        }
    }

    pub(crate) fn function_not_found(ident: &str, types: &[StaticType], span: Span) -> Self {
        Self::new(
            format!(
                "No function called '{ident}' found that matches the arguments '{}'",
                types.iter().join(", ")
            ),
            span,
        )
    }

    /// This error with help saying what the overloads of `name` take, given
    /// as `(Int, String)` each, if any.
    pub(crate) fn with_overloads(self, name: &str, overloads: &[String]) -> Self {
        match overloads {
            [] => self,
            [only] => self.with_help(format!("`{name}` takes {only}")),
            several => self.with_help(format!(
                "The overloads of `{name}` take {}",
                several.join(", ")
            )),
        }
    }

    /// Same as [`Self::function_not_found`], for a call with an argument of
    /// type `Any` that only overloads taking something else could take:
    /// `a + 1` with `a: Any`.
    pub(crate) fn function_not_found_for_any(
        ident: &str,
        types: &[StaticType],
        span: Span,
    ) -> Self {
        Self::function_not_found(ident, types, span).with_help(cast_out_of_any("Int"))
    }

    /// Same as [`Self::function_not_found`], for a call given what an empty
    /// literal holds when nothing says what, which only a type parameter or
    /// an `Any` takes.
    pub(crate) fn function_not_found_for_unknown(
        ident: &str,
        types: &[StaticType],
        span: Span,
    ) -> Self {
        Self::function_not_found(ident, types, span).with_help(annotate_the_unknown())
    }

    /// Same as [`Self::function_not_found`], for a call an overload would
    /// accept if the arguments were known more precisely.
    pub(crate) fn function_not_found_suggest_cast(
        ident: &str,
        types: &[StaticType],
        span: Span,
    ) -> Self {
        Self::function_not_found(ident, types, span).with_help(concat!(
            "An overload would accept a narrower argument type. ",
            "Cast to say what the value holds, as in `cast::<[Int]>(value.clone())`: ",
            "a container is cast as a copy while something else still holds it.",
        ))
    }

    /// `example` is one of the overloads' types, to show how to say which
    /// one is meant.
    pub(crate) fn ambiguous_function_value(
        name: &str,
        expected: &StaticType,
        example: &StaticType,
        span: Span,
    ) -> Self {
        let text = if *expected == StaticType::Any {
            format!("'{name}' has several overloads, and nothing here says which one is meant")
        } else {
            format!(
                "'{name}' has several overloads that are a {expected}, and nothing here says which one is meant"
            )
        };
        Self::new(text, span).with_help(format!(
            "Say which one with a function type, as in `let f: {example} = {name}`"
        ))
    }

    pub(crate) fn no_overload_fits(name: &str, expected: &StaticType, span: Span) -> Self {
        Self::new(format!("No overload of '{name}' is a {expected}"), span)
    }

    pub(crate) fn break_outside_loop(span: Span) -> Self {
        Self::new("unexpected break statement outside of loop", span)
    }

    pub(crate) fn continue_outside_loop(span: Span) -> Self {
        Self::new("unexpected continue statement outside of loop", span)
    }

    pub(crate) fn return_outside_function(span: Span) -> Self {
        Self::new("unexpected return statement outside of function body", span)
    }

    pub(crate) fn callee_rejects_arguments(
        callee: &StaticType,
        types: &[StaticType],
        span: Span,
    ) -> Self {
        Self::new(
            format!(
                "A function of type {callee} doesn't accept the arguments '{}'",
                types.iter().join(", ")
            ),
            span,
        )
    }

    /// A call of the callee at `span`, which isn't a function, as `0` in
    /// `f(0 (a, b))`, which is missing a `,`.
    pub(crate) fn not_callable(typ: &StaticType, span: Span) -> Self {
        let help = if *typ == StaticType::Any {
            cast_out_of_any("fn(Int) -> Int")
        } else {
            "Parentheses after a value call it. Is a `,` or an operator missing before the `(`?"
                .to_string()
        };
        Self {
            label: Some(format!("this is {}", with_article(typ))),
            ..Self::new(
                format!("{typ} isn't a function, so it can't be called"),
                span,
            )
        }
        .with_help(help)
    }
}

/// `typ` with `a` or `an` before it, as in `an Int` or `a [String]`, but
/// for `()`, which takes none.
fn with_article(typ: &StaticType) -> String {
    let typ = typ.to_string();
    if typ == "()" {
        typ
    } else if typ.starts_with(['A', 'E', 'I', 'O', 'U']) {
        format!("an {typ}")
    } else {
        format!("a {typ}")
    }
}

/// Whether any of `types` has [`StaticType::Unknown`] in it.
pub(crate) fn has_unknown(types: &[StaticType]) -> bool {
    types
        .iter()
        .any(|typ| typ.contains(&|part| *part == StaticType::Unknown))
}

fn annotate_the_unknown() -> String {
    concat!(
        "`Unknown` is the type of what nothing in the program says the type of, such as a parameter ",
        "of a function that's never called or what an empty `[]`, `%{}` or `None` holds. ",
        "Only a type parameter or an `Any` takes it. ",
        "Annotate it, as in `fn(x: Int) => x + 1` or `let xs: [Int] = []`",
    )
    .to_string()
}

/// Help for a value of type `Any` used where `example`, or another type,
/// is expected.
fn cast_out_of_any(example: &str) -> String {
    format!(
        "A value of type `Any` only goes where `Any` is taken. Cast it to say what it holds, as in `cast::<{example}>(value)`, or `cast?::<{example}>(value)` to get an Option"
    )
}

/// Help for `+` given a string and a string or a number, which people who
/// know `+` for joining text from other languages write: `++` joins two
/// strings, and `<>` joins anything as strings.
pub(crate) fn adding_a_string(types: &[StaticType]) -> Option<&'static str> {
    let is_number = |t: &StaticType| {
        matches!(
            t,
            StaticType::Named(TypeCtor::Int | TypeCtor::Float | TypeCtor::Number, _)
        )
    };
    match types {
        [
            StaticType::Named(TypeCtor::String, _),
            StaticType::Named(TypeCtor::String, _),
        ] => Some("`+` adds numbers. Join two strings with `++`, as in `\"ab\" ++ \"cd\"`"),
        [StaticType::Named(TypeCtor::String, _), other]
        | [other, StaticType::Named(TypeCtor::String, _)]
            if is_number(other) =>
        {
            Some(
                "`+` adds numbers. `<>` joins both sides as strings, as in `\"total: \" <> 12`. To add a number written as a string, convert it first, as in `int(\"12\") + 1`",
            )
        }
        _ => None,
    }
}
