use ndc_macros::export_module;
use ndc_vm::ValueIter;
use ndc_vm::value::{Object, Value, VmString};

use anyhow::{Context, anyhow};

/// The elements of `iter` written one after the other with `sep` between
/// them: `1`, `2` with `", "` give `"1, 2"`.
pub fn join_to_string(mut iter: impl Iterator<Item = Value>, sep: &str) -> anyhow::Result<String> {
    use std::fmt::Write;
    match iter.next() {
        None => Ok(String::new()),
        Some(first) => {
            let mut out = String::new();
            write!(out, "{first}").map_err(|_| anyhow!("failed to write to String"))?;
            for item in iter {
                write!(out, "{sep}{item}").map_err(|_| anyhow!("failed to write to String"))?;
            }
            Ok(out)
        }
    }
}

/// The string in `value`, which a native's signature says is a `String`.
fn vm_string(value: &Value) -> &VmString {
    match value {
        Value::Object(object) if let Object::String(string) = object.as_ref() => string,
        _ => unreachable!("the signature promised a string"),
    }
}

/// `string` without `prefix` and `suffix`, when it starts and ends with them
/// without the two overlapping.
fn circumfix<'a>(string: &'a str, prefix: &str, suffix: &str) -> Option<&'a str> {
    string.strip_prefix(prefix)?.strip_suffix(suffix)
}

#[export_module]
mod inner {

    /// Concatenates two values into a string.
    #[function(name = "<>", signature = "<A, B>(A, B) -> String")]
    pub fn op_string_concat(left: Value, right: Value) -> String {
        format!("{left}{right}")
    }

    /// Appends the right string to the left string in place.
    #[function(name = "++=", signature = "(String, String) -> String")]
    pub fn op_list_concat(left: Value, right: Value) -> Value {
        let (target, appended) = (vm_string(&left), vm_string(&right));
        if std::ptr::eq(target, appended) {
            let doubled = target.borrow().repeat(2);
            *target.borrow_mut() = doubled;
        } else {
            target.borrow_mut().push_str(&appended.borrow());
        }
        left
    }

    /// Returns the provided value as a string
    #[function(signature = "<A>(A) -> String")]
    pub fn string(value: Value) -> String {
        format!("{value}")
    }

    /// Returns the Unicode code point of a 1-length string.
    pub fn ord(string: &str) -> anyhow::Result<i64> {
        if string.chars().count() == 1 {
            return Ok(i64::from(u32::from(string.chars().next().expect(
                "guaranteed to succeed thanks to previous call to chars",
            ))));
        }

        anyhow::bail!("invalid input length")
    }

    /// Returns the character corresponding to the given Unicode code point.
    pub fn chr(num: i64) -> anyhow::Result<String> {
        let num = u32::try_from(num).context("this number is not a valid character")?;
        let char = char::from_u32(num).context("this number is not a valid character")?;
        Ok(String::from(char))
    }

    /// Converts the string to lowercase.
    pub fn to_lower(string: &str) -> String {
        string.to_lowercase()
    }

    /// Converts the string to uppercase.
    pub fn to_upper(string: &str) -> String {
        string.to_uppercase()
    }

    /// Returns `true` if the string is entirely uppercase.
    pub fn is_upper(string: &str) -> bool {
        string.chars().all(char::is_uppercase)
    }

    /// Returns `true` if the string is entirely lowercase.
    pub fn is_lower(string: &str) -> bool {
        string.chars().all(char::is_lowercase)
    }

    /// Returns a new string with the characters reversed.
    pub fn reversed(string: &str) -> String {
        string.chars().rev().collect()
    }

    /// Reverses the string in place.
    pub fn reverse(string: &mut String) {
        *string = string.chars().rev().collect();
    }

    /// Appends `value` to the given string.
    pub fn append(string: &mut String, value: &str) {
        string.push_str(value);
    }

    /// Returns the string `times` times over: `"ab".repeat(3)` gives `"ababab"`.
    #[function(name = "repeat", signature = "(String, Int) -> String")]
    pub fn repeat_string(string: &str, times: usize) -> anyhow::Result<String> {
        // Nothing bounds the loop below for an empty string, as it needs no memory.
        if string.is_empty() {
            return Ok(String::new());
        }
        let len = string
            .len()
            .checked_mul(times)
            .ok_or_else(|| anyhow::anyhow!("can't make a string {times} times as long"))?;
        let mut out = String::new();
        out.try_reserve_exact(len)
            .map_err(|_too_long| anyhow::anyhow!("can't make a string {times} times as long"))?;
        for _ in 0..times {
            out.push_str(string);
        }
        Ok(out)
    }

    /// Concatenates two strings into a new string.
    #[function(name = "++")]
    pub fn concat(left: &str, right: &str) -> String {
        format!("{left}{right}")
    }

    /// Joins elements of the sequence into a single string using `sep` as the separator.
    #[function(signature = "<T>(Iterable<T>, String) -> String")]
    pub fn join(list: ValueIter, sep: &str) -> anyhow::Result<String> {
        join_to_string(list, sep)
    }

    /// Splits the string into paragraphs, using blank lines as separators.
    #[function(return_type = Vec<String>)]
    pub fn paragraphs(string: &str) -> Value {
        Value::list(string.split("\n\n").map(Value::string).collect())
    }

    /// Joins paragraphs into a single string, inserting blank lines between them.
    #[function(signature = "<T>(Iterable<T>) -> String")]
    pub fn unparagraphs(list: ValueIter) -> anyhow::Result<String> {
        join_to_string(list, "\n\n")
    }

    /// Splits the string into lines, using newline characters as separators.
    #[function(return_type = Vec<String>)]
    pub fn lines(string: &str) -> Value {
        Value::list(string.lines().map(Value::string).collect())
    }

    /// Joins lines into a single string, inserting newline characters between them.
    #[function(signature = "<T>(Iterable<T>) -> String")]
    pub fn unlines(list: ValueIter) -> anyhow::Result<String> {
        join_to_string(list, "\n")
    }

    /// Splits the string into words, using whitespace as the separator.
    #[function(return_type = Vec<String>)]
    pub fn words(string: &str) -> Value {
        Value::list(string.split_whitespace().map(Value::string).collect())
    }

    /// Joins words into a single string, separating them with spaces.
    #[function(signature = "<T>(Iterable<T>) -> String")]
    pub fn unwords(list: ValueIter) -> anyhow::Result<String> {
        join_to_string(list, " ")
    }

    /// Splits the string by whitespace into a list of substrings.
    #[function(return_type = Vec<String>)]
    pub fn split(string: &str) -> Value {
        Value::list(string.split_whitespace().map(Value::string).collect())
    }

    /// Returns `true` if `haystack` starts with `pat`.
    pub fn starts_with(haystack: &str, pat: &str) -> bool {
        haystack.starts_with(pat)
    }

    /// Returns `true` if `haystack` ends with `pat`.
    pub fn ends_with(haystack: &str, pat: &str) -> bool {
        haystack.ends_with(pat)
    }

    /// Splits the string using a given pattern as the delimiter.
    #[function(name = "split", return_type = Vec<String>)]
    pub fn split_with_pattern(string: &str, pattern: &str) -> Value {
        Value::list(string.split(pattern).map(Value::string).collect())
    }

    /// Splits the string at the first occurrence of `pattern` into the parts
    /// before and after it. It's an error if `pattern` doesn't occur; use
    /// `split_once?` to get `None` instead.
    #[function(signature = "(String, String) -> (String, String)")]
    pub fn split_once(string: &str, pattern: &str) -> anyhow::Result<Value> {
        let (before, after) = string
            .split_once(pattern)
            .ok_or_else(|| anyhow!("{string:?} doesn't contain {pattern:?}"))?;
        Ok(Value::tuple(vec![
            Value::string(before),
            Value::string(after),
        ]))
    }

    /// Splits the string at the first occurrence of `pattern` into the parts
    /// before and after it, or returns `None` if `pattern` doesn't occur.
    #[function(
        name = "split_once?",
        signature = "(String, String) -> Option<(String, String)>"
    )]
    pub fn maybe_split_once(string: &str, pattern: &str) -> Value {
        Value::option(
            string.split_once(pattern).map(|(before, after)| {
                Value::tuple(vec![Value::string(before), Value::string(after)])
            }),
        )
    }

    /// Removes one matching prefix. It's an error if the string doesn't start
    /// with `prefix`; use `strip_prefix?` to get `None` instead.
    pub fn strip_prefix(string: &str, prefix: &str) -> anyhow::Result<String> {
        string
            .strip_prefix(prefix)
            .map(str::to_string)
            .ok_or_else(|| anyhow!("{string:?} doesn't start with {prefix:?}"))
    }

    /// Removes one matching prefix, or returns `None` if the string doesn't
    /// start with `prefix`.
    #[function(
        name = "strip_prefix?",
        signature = "(String, String) -> Option<String>"
    )]
    pub fn maybe_strip_prefix(string: &str, prefix: &str) -> Value {
        Value::option(string.strip_prefix(prefix).map(Value::string))
    }

    /// Removes one matching suffix. It's an error if the string doesn't end
    /// with `suffix`; use `strip_suffix?` to get `None` instead.
    pub fn strip_suffix(string: &str, suffix: &str) -> anyhow::Result<String> {
        string
            .strip_suffix(suffix)
            .map(str::to_string)
            .ok_or_else(|| anyhow!("{string:?} doesn't end with {suffix:?}"))
    }

    /// Removes one matching suffix, or returns `None` if the string doesn't
    /// end with `suffix`.
    #[function(
        name = "strip_suffix?",
        signature = "(String, String) -> Option<String>"
    )]
    pub fn maybe_strip_suffix(string: &str, suffix: &str) -> Value {
        Value::option(string.strip_suffix(suffix).map(Value::string))
    }

    /// Removes one matching prefix and suffix, which must not overlap. Empty
    /// patterns match without removing text. It's an error if they don't both
    /// match; use `strip_circumfix?` to get `None` instead.
    pub fn strip_circumfix(string: &str, prefix: &str, suffix: &str) -> anyhow::Result<String> {
        circumfix(string, prefix, suffix)
            .map(str::to_string)
            .ok_or_else(|| {
                anyhow!("{string:?} doesn't start with {prefix:?} and end with {suffix:?} without overlap")
            })
    }

    /// Removes one matching prefix and suffix, which must not overlap, or
    /// returns `None` if they don't both match.
    #[function(
        name = "strip_circumfix?",
        signature = "(String, String, String) -> Option<String>"
    )]
    pub fn maybe_strip_circumfix(string: &str, prefix: &str, suffix: &str) -> Value {
        Value::option(circumfix(string, prefix, suffix).map(Value::string))
    }

    /// Removes leading and trailing whitespace from the string.
    pub fn trim(string: &str) -> &str {
        string.trim()
    }

    // &str is not a DoubleEnded searcher
    // what happens if you want to trim "aa" from "aaa": "[aa]a" or "a[aa]"
    // #[function(name = "trim")]
    // pub fn trim_matches<'a>(string: &'a str, pat: &str) -> &'a str {
    //     string.trim_matches(pat)
    // }

    /// Removes leading whitespace from the string.
    pub fn trim_start(string: &str) -> &str {
        string.trim_start()
    }

    /// Removes leading occurrences of `pat` from the string.
    #[function(name = "trim_start")]
    pub fn trim_start_matches<'a>(string: &'a str, pat: &str) -> &'a str {
        string.trim_start_matches(pat)
    }

    /// Removes trailing whitespace from the string.
    pub fn trim_end(string: &str) -> &str {
        string.trim_end()
    }

    /// Removes trailing occurrences of `pat` from the string.
    #[function(name = "trim_end")]
    pub fn trim_end_matches<'a>(string: &'a str, pat: &str) -> &'a str {
        string.trim_end_matches(pat)
    }

    /// Returns `true` if the string, which must be one ASCII character, is a digit.
    pub fn is_digit(string: &str) -> anyhow::Result<bool> {
        if string.len() == 1 {
            Ok(string
                .chars()
                .next()
                .map(|c| c.is_ascii_digit())
                .expect("previous check guaranteed there must be one char"))
        } else {
            Err(anyhow!("is_digit requires string length to be exactly 1"))
        }
    }

    /// Replaces all occurrences of `from` with `to` in `source`.
    pub fn replace(source: &str, from: &str, to: &str) -> String {
        source.replace(from, to)
    }

    /// Returns `true` if the string, which must be one ASCII character, is a digit in the given
    /// radix.
    #[function(name = "is_digit")]
    pub fn is_digit_radix(string: &str, radix: i64) -> anyhow::Result<bool> {
        if string.len() == 1 {
            #[allow(clippy::cast_possible_truncation)]
            let radix = match radix {
                2..=36 => u32::try_from(radix).expect("must be valid"),
                _ => {
                    return Err(anyhow!(
                        "Invalid radix: must be an integer between 2 and 36"
                    ));
                }
            };
            Ok(string
                .chars()
                .next()
                .map(|c| c.is_digit(radix))
                .expect("previous check guaranteed there must be one char"))
        } else {
            Err(anyhow!("is_digit requires string length to be exactly 1"))
        }
    }
}
