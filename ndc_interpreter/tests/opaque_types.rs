//! A native library that declares an opaque type, `Token`, and the programs
//! that name it: its natives' signatures and the program's annotations take
//! it, and its values print, compare, hash and cast as the library says.
#![allow(unused_crate_dependencies)]

use std::fmt;
use std::hash::{Hash, Hasher};
use std::rc::Rc;

use ndc_core::{FunctionRegistry, OpaqueType};
use ndc_interpreter::{Interpreter, NativeSpec, Value};
use ndc_vm::value::{NativeFunc, Object, OpaqueValue};

static TOKEN: OpaqueType = OpaqueType::new("Token");

/// A `Token`: a number only its natives see.
#[derive(PartialEq, Eq, Hash)]
struct Token(i64);

impl OpaqueValue for Token {
    fn opaque_type(&self) -> &'static OpaqueType {
        &TOKEN
    }

    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "Token({})", self.0)
    }

    fn equals(&self, other: &dyn OpaqueValue) -> bool {
        other.downcast_ref::<Self>() == Some(self)
    }

    fn hash(&self, mut state: &mut dyn Hasher) {
        Hash::hash(self, &mut state);
    }
}

/// The standard library, `Token`, `token(Int) -> Token` and
/// `token_id(Token) -> Int`.
fn register(env: &mut FunctionRegistry<NativeSpec>) {
    ndc_stdlib::register(env);
    env.declare_opaque_type(&TOKEN);
    env.declare_global_fn(NativeSpec::with_signature(
        "token",
        "The token numbered `id`.",
        "(Int) -> Token",
        || {
            NativeFunc::Simple(Box::new(|args| {
                let [Value::Int(id)] = args else {
                    unreachable!("token takes an Int")
                };
                Ok(Value::Object(Rc::new(Object::Opaque(Rc::new(Token(*id))))))
            }))
        },
    ));
    env.declare_global_fn(NativeSpec::with_signature(
        "token_id",
        "The number of `token`.",
        "(Token) -> Int",
        || {
            NativeFunc::Simple(Box::new(|args| {
                let [Value::Object(object)] = args else {
                    unreachable!("token_id takes a Token")
                };
                let Object::Opaque(opaque) = object.as_ref() else {
                    unreachable!("token_id takes a Token")
                };
                let token = opaque
                    .downcast_ref::<Token>()
                    .expect("token_id takes a Token");
                Ok(Value::Int(token.0))
            }))
        },
    ));
}

/// What `program` prints, or its error.
fn run(program: &str) -> Result<String, String> {
    let mut interpreter = Interpreter::capturing();
    interpreter.configure(register);
    interpreter
        .eval(program)
        .map_err(|error| format!("{error:?}"))?;
    Ok(String::from_utf8(interpreter.get_output().expect("captured output")).expect("UTF-8"))
}

fn fails_with(program: &str, message: &str) {
    match run(program) {
        Ok(output) => panic!("the program runs and prints {output:?}"),
        Err(error) => assert!(error.contains(message), "{error}"),
    }
}

#[test]
fn a_program_names_an_opaque_type() {
    let output = run("let t: Token = token(3);
        fn id(t: Token) -> Int => token_id(t);
        print(t, id(t));");
    assert_eq!(output.as_deref(), Ok("Token(3) 3\n"));
}

#[test]
fn opaque_values_compare_and_hash_as_their_library_says() {
    let output = run(r#"print(token(1) == token(1), token(1) == token(2));
        let names = %{token(1): "one"};
        print(names[token(1)], [token(4)]);"#);
    assert_eq!(output.as_deref(), Ok("true false\none [Token(4)]\n"));
}

#[test]
fn a_cast_checks_the_opaque_type() {
    let output = run("let a: Any = token(1); print(token_id(cast::<Token>(a)));");
    assert_eq!(output.as_deref(), Ok("1\n"));
    fails_with(
        "let a: Any = 1; cast::<Token>(a);",
        "cannot cast Int to Token",
    );
}

#[test]
fn an_opaque_type_is_only_itself() {
    fails_with("token_id(3);", "token_id");
    fails_with("let i: Int = token(1);", "Token");
}

#[test]
fn an_opaque_type_takes_no_type_arguments() {
    fails_with(
        "let t: Token<Int> = token(1);",
        "does not take generic arguments",
    );
}

#[test]
fn a_struct_cannot_shadow_an_opaque_type() {
    fails_with("struct Token { a: Int }", "shadow");
}

#[test]
fn without_its_declaration_the_name_is_unknown() {
    let mut interpreter = Interpreter::capturing();
    interpreter.configure(ndc_stdlib::register);
    let error = interpreter
        .eval("let t: Token = 1;")
        .expect_err("Token is unknown");
    assert!(format!("{error:?}").contains("Token"), "{error:?}");
}

#[test]
#[should_panic(expected = "the opaque type Token is declared twice")]
fn an_opaque_type_is_declared_once() {
    let mut interpreter = Interpreter::capturing();
    interpreter.configure(|env| {
        env.declare_opaque_type(&TOKEN);
        env.declare_opaque_type(&TOKEN);
    });
}

#[test]
#[should_panic(expected = "the opaque type Int has the name of a built-in type")]
fn an_opaque_type_has_a_name_of_its_own() {
    static INT: OpaqueType = OpaqueType::new("Int");
    let mut interpreter = Interpreter::capturing();
    interpreter.configure(|env| env.declare_opaque_type(&INT));
}
