//! Functions over sequences.
//!
//! A function that returns groups of elements returns each group as a tuple when its signature
//! alone fixes the group's size, and as a list when the size depends on a value only known at
//! runtime:
//!
//! - `[1, 2, 3].pairwise()` gives `[(1, 2), (2, 3)]`: always pairs, typed `[(T, T)]`.
//! - `"ab".enumerate()` gives `(0, "a")`, `(1, "b")`: different element types need a tuple.
//! - `[1, 2, 3].windows(2)` gives `[[1, 2], [2, 3]]`: the size comes from the `Int` argument.
//! - `[1, 2, 3].prefixes()` gives `[[1], [1, 2], [1, 2, 3]]`: the sizes come from the input.
//!
//! A tuple type records its length and the type of each element, so the type checker can reject
//! `let (a, b, c) = xs.pairwise()[0]`. A list type `[T]` records neither, which is all it can promise
//! when the size isn't fixed.

#![allow(clippy::ptr_arg)]

use anyhow::anyhow;
use itertools::Itertools;
use ndc_macros::export_module;
use ndc_vm::VmCallable;
use ndc_vm::value::{Object, Value};
use std::cmp::Ordering;

pub(crate) fn try_sort_by<T, E>(
    v: &mut [T],
    mut cmp: impl FnMut(&T, &T) -> Result<Ordering, E>,
) -> Result<(), E> {
    let mut ret = Ok(());
    v.sort_by(|left, right| {
        if ret.is_err() {
            return Ordering::Equal;
        }

        match cmp(left, right) {
            Ok(ordering) => ordering,
            Err(err) => {
                ret = Err(err);
                Ordering::Equal
            }
        }
    });
    ret?;
    Ok(())
}

/// The elements of `seq` from its last to its first, for `last`: a list,
/// tuple, deque or range is read from its end, another sequence is read to
/// its end first. A range without an end has no last element.
fn backwards(seq: &Value, name: &str) -> anyhow::Result<Box<dyn Iterator<Item = Value>>> {
    if let Value::Object(object) = seq {
        match object.as_ref() {
            Object::List(_) | Object::Tuple(_) | Object::Deque(_) => {
                let object = std::rc::Rc::clone(object);
                let len = match object.as_ref() {
                    Object::List(list) => list.borrow().len(),
                    Object::Tuple(tuple) => tuple.len(),
                    Object::Deque(deque) => deque.borrow().len(),
                    _ => unreachable!("matched a list, tuple or deque"),
                };
                // The predicate may shorten the list, so an index past its
                // end is skipped.
                return Ok(Box::new((0..len).rev().filter_map(
                    move |index| match object.as_ref() {
                        Object::List(list) => list.borrow().get(index).cloned(),
                        Object::Tuple(tuple) => tuple.get(index).cloned(),
                        Object::Deque(deque) => deque.borrow().get(index).cloned(),
                        _ => unreachable!("matched a list, tuple or deque"),
                    },
                )));
            }
            Object::Range(range) => {
                return Ok(match range.bounds() {
                    Some((first, last)) => Box::new((first..=last).rev().map(Value::Int)),
                    None => Box::new(std::iter::empty()),
                });
            }
            Object::RangeFrom(_) => {
                return Err(anyhow!(
                    "{name} of a range without an end: it has no last element"
                ));
            }
            _ => {}
        }
    }
    let elements = seq
        .iter()
        .ok_or_else(|| anyhow!("{name} requires a sequence"))?
        .collect_vec();
    Ok(Box::new(elements.into_iter().rev()))
}

/// The first element of `elements` that `predicate` gives `true` for.
fn first_match(
    elements: impl Iterator<Item = Value>,
    predicate: &mut VmCallable<'_>,
) -> anyhow::Result<Option<Value>> {
    for element in elements {
        match predicate
            .call(std::slice::from_ref(&element))
            .map_err(|e| anyhow!(e))?
        {
            Value::Bool(true) => return Ok(Some(element)),
            Value::Bool(false) => {}
            _ => return Err(anyhow!("return value of predicate must be a boolean")),
        }
    }
    Ok(None)
}

/// The element of `iter` that compares `better` (`Greater` for the largest)
/// than the others, the first of equal ones.
pub(crate) fn vm_try_extreme(
    mut iter: impl Iterator<Item = Value>,
    better: Ordering,
) -> anyhow::Result<Value> {
    iter.try_fold(None::<Value>, |acc, b| match acc {
        None => Ok(Some(b)),
        Some(a) => a
            .try_cmp(&b)
            .map_err(|e: String| anyhow!(e))
            .map(|o| Some(if o == better.reverse() { b } else { a })),
    })
    .and_then(|x: Option<Value>| {
        x.ok_or_else(|| anyhow!("empty input to {}", extreme_name(better)))
    })
}

fn extreme_name(better: Ordering) -> &'static str {
    if better == Ordering::Greater {
        "max"
    } else {
        "min"
    }
}

#[export_module]
mod inner {
    use super::{backwards, extreme_name, first_match, try_sort_by, vm_try_extreme};
    use itertools::Itertools;
    use ndc_vm::VmCallable;
    use std::cmp::Ordering;
    use std::rc::Rc;

    /// Returns `true` if the element is one of the values the sequence
    /// iterates over, or for a string, a part of it.
    #[function(name = "in", signature = "<T>(T, Iterable<T>) -> Bool")]
    pub fn op_contains(elem: Value, seq: Value) -> bool {
        let elem = &elem;
        match &seq {
            Value::Object(obj) => match obj.as_ref() {
                Object::String(s) => match elem {
                    Value::Object(e) => match e.as_ref() {
                        Object::String(needle) => {
                            if Rc::ptr_eq(s, needle) {
                                return true;
                            }
                            s.borrow().contains(needle.borrow().as_str())
                        }
                        _ => false,
                    },
                    _ => false,
                },
                Object::List(l) => l.borrow().contains(elem),
                Object::Tuple(t) => t.contains(elem),
                // A map iterates its entries, as `(key, value)` tuples.
                Object::Map { entries, .. } => match elem {
                    Value::Object(e) => match e.as_ref() {
                        Object::Tuple(entry) if let [key, value] = entry.as_slice() => {
                            entries.borrow().get(key) == Some(value)
                        }
                        _ => false,
                    },
                    _ => false,
                },
                Object::Deque(d) => d.borrow().contains(elem),
                Object::MinHeap(h) => h.borrow().iter().any(|v| v.0.0 == *elem),
                Object::MaxHeap(h) => h.borrow().iter().any(|v| v.0 == *elem),
                Object::Range(range) => matches!(*elem, Value::Int(n) if range.contains(n)),
                Object::RangeFrom(start) => matches!(*elem, Value::Int(n) if n >= *start),
                _ => false,
            },
            _ => false,
        }
    }

    /// Returns `true` if the map contains the given key.
    #[function(name = "in", signature = "<K, V>(K, %{K: V}) -> Bool")]
    pub fn op_contains_key(key: Value, map: &ndc_vm::hash_map::HashMap<Value, Value>) -> bool {
        map.contains_key(&key)
    }

    /// Returns the highest key in the map.
    #[function(name = "max", signature = "<K, V>(%{K: V}) -> K")]
    pub fn max_key(map: Value) -> anyhow::Result<Value> {
        extreme(&map, Ordering::Greater)
    }

    /// Returns the lowest key in the map.
    #[function(name = "min", signature = "<K, V>(%{K: V}) -> K")]
    pub fn min_key(map: Value) -> anyhow::Result<Value> {
        extreme(&map, Ordering::Less)
    }

    /// Returns the highest element in the sequence.
    #[function(signature = "<T>(Iterable<T>) -> T")]
    pub fn max(seq: Value) -> anyhow::Result<Value> {
        extreme(&seq, Ordering::Greater)
    }

    /// The largest element of `seq` for `better` `Greater`, the smallest for
    /// `Less`: a map's key, a string's character, the top of a heap that
    /// keeps that end on top.
    fn extreme(seq: &Value, better: Ordering) -> anyhow::Result<Value> {
        let name = extreme_name(better);
        let Value::Object(obj) = seq else {
            return Err(anyhow!("cannot find {name} of non-sequence"));
        };
        let top = match obj.as_ref() {
            Object::String(s) => {
                let chars = s
                    .borrow()
                    .chars()
                    .map(|c| Value::string(c.to_string()))
                    .collect_vec();
                return vm_try_extreme(chars.into_iter(), better);
            }
            Object::Map { entries, .. } => {
                return vm_try_extreme(entries.borrow().keys().cloned(), better);
            }
            Object::MaxHeap(h) if better == Ordering::Greater => {
                h.borrow().peek().map(|v| v.0.clone())
            }
            Object::MinHeap(h) if better == Ordering::Less => {
                h.borrow().peek().map(|v| v.0.0.clone())
            }
            _ => {
                let iter = seq
                    .iter()
                    .ok_or_else(|| anyhow!("cannot find {name} of non-sequence"))?;
                return vm_try_extreme(iter, better);
            }
        };
        top.ok_or_else(|| anyhow!("empty input to {name}"))
    }

    /// Returns the element for which the key function returns the highest value.
    #[function(signature = "<T, U>(Iterable<T>, fn(T) -> U) -> T")]
    pub fn max_by_key(seq: Value, func: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        by_key(&seq, func, Ordering::Greater)
    }

    /// Returns the element for which the key function returns the lowest value.
    #[function(signature = "<T, U>(Iterable<T>, fn(T) -> U) -> T")]
    pub fn min_by_key(seq: Value, func: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        by_key(&seq, func, Ordering::Less)
    }

    /// Returns the maximum element using a comparator function.
    ///
    /// The comparator function takes two elements and returns a number, as `<=>` does. A positive
    /// result means the first argument is greater than the second, a negative result means the
    /// first argument is less than the second, and zero means they are equal.
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> Int) -> T")]
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> Float) -> T")]
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> Number) -> T")]
    pub fn max_by(seq: Value, comp: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        by_comp(&seq, comp, Ordering::Greater)
    }

    /// Returns the minimum element using a comparator function.
    ///
    /// The comparator function takes two elements and returns a number, as `<=>` does. A positive
    /// result means the first argument is greater than the second, a negative result means the
    /// first argument is less than the second, and zero means they are equal.
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> Int) -> T")]
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> Float) -> T")]
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> Number) -> T")]
    pub fn min_by(seq: Value, comp: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        by_comp(&seq, comp, Ordering::Less)
    }

    /// Returns the lowest element in the sequence.
    #[function(signature = "<T>(Iterable<T>) -> T")]
    pub fn min(seq: Value) -> anyhow::Result<Value> {
        extreme(&seq, Ordering::Less)
    }

    /// Sorts the list in place.
    #[function(signature = "<T>([T])")]
    pub fn sort(list: &mut Vec<Value>) -> anyhow::Result<()> {
        try_sort_by(list, |a, b| a.try_cmp(b).map_err(|e| anyhow!(e)))
    }

    /// Sorts the given list using a comparing function in place.
    ///
    /// The comparing function returns an Int, a Float or a Number, which is compared to `0` to determine the relative ordering such that:
    /// - for values lower than `0` the first argument is smaller than the second argument
    /// - for values higher than `0` the first argument is greater than the second argument
    /// - for values equal to `0` the first argument is equal to the second argument
    #[function(signature = "<T>([T], fn(T, T) -> Int)")]
    #[function(signature = "<T>([T], fn(T, T) -> Float)")]
    #[function(signature = "<T>([T], fn(T, T) -> Number)")]
    pub fn sort_by(list: Value, comp: &mut VmCallable<'_>) -> anyhow::Result<()> {
        sort_with(&list, "sort_by", |values| sort_values(values, comp))
    }

    /// Sorts the list in place by the key the function gives each element, smallest key first.
    /// Elements with equal keys keep their order, and the function runs once per element:
    /// `counts.sort_by_key(fn(pair) => -pair[1])` puts the pair with the highest count first.
    #[function(signature = "<T, U>([T], fn(T) -> U)")]
    pub fn sort_by_key(list: Value, key: &mut VmCallable<'_>) -> anyhow::Result<()> {
        sort_with(&list, "sort_by_key", |values| {
            sort_values_by_key(values, key)
        })
    }

    /// Sorts the list `list` in place with `sort`, which runs the program's
    /// code, which may use the list. So `sort` gets a copy of the elements,
    /// with no borrow of the list held while it runs, and they're put back
    /// after. Code that changed the list meanwhile is an error, as the order
    /// it said was for elements the list doesn't hold any more.
    fn sort_with(
        list: &Value,
        name: &str,
        sort: impl FnOnce(&mut Vec<Value>) -> anyhow::Result<()>,
    ) -> anyhow::Result<()> {
        let Value::Object(object) = list else {
            return Err(anyhow::anyhow!("{name} takes a list"));
        };
        let Object::List(cell) = object.as_ref() else {
            return Err(anyhow::anyhow!("{name} takes a list"));
        };
        let original = cell
            .try_borrow()
            .map_err(|_in_use| anyhow::anyhow!("the list is being changed"))?
            .clone();
        let mut sorted = original.clone();
        sort(&mut sorted)?;
        let mut current = cell
            .try_borrow_mut()
            .map_err(|_in_use| anyhow::anyhow!("the list is in use"))?;
        if current.len() != original.len()
            || current
                .iter()
                .zip(&original)
                .any(|(now, before)| !is_the_same(now, before))
        {
            return Err(anyhow::anyhow!("the list changed while `{name}` sorted it"));
        }
        *current = sorted;
        Ok(())
    }

    /// Whether `now` is the value `before` was, not only an equal one: the
    /// same object for a container, which an equal copy isn't, and the same
    /// kind and bits of number, as `1` and `1.0` are equal.
    fn is_the_same(now: &Value, before: &Value) -> bool {
        match (now, before) {
            (Value::Object(now), Value::Object(before)) => Rc::ptr_eq(now, before),
            (Value::Number(now), Value::Number(before)) => Rc::ptr_eq(now, before),
            (Value::Float(now), Value::Float(before)) => now.to_bits() == before.to_bits(),
            (Value::Int(now), Value::Int(before)) => now == before,
            (Value::Bool(now), Value::Bool(before)) => now == before,
            (Value::None, Value::None) => true,
            _ => false,
        }
    }

    /// Sorts `values` by what `comp` says of each pair of them.
    fn sort_values(values: &mut [Value], comp: &mut VmCallable<'_>) -> anyhow::Result<()> {
        let mut err: Option<String> = None;
        values.sort_by(|left, right| {
            if err.is_some() {
                return Ordering::Equal;
            }
            match comp.call(&[left.clone(), right.clone()]) {
                Ok(ret) => match ret.cmp_to_zero() {
                    Ok(ord) => ord,
                    Err(e) => {
                        err = Some(e);
                        Ordering::Equal
                    }
                },
                Err(e) => {
                    err = Some(e.message.into());
                    Ordering::Equal
                }
            }
        });
        if let Some(e) = err {
            return Err(anyhow::anyhow!(e));
        }
        Ok(())
    }

    /// Sorts `values` by the key `key` gives each of them, calling it once
    /// per value, and keeps the order of values with equal keys.
    fn sort_values_by_key(values: &mut Vec<Value>, key: &mut VmCallable<'_>) -> anyhow::Result<()> {
        let mut keyed = values
            .drain(..)
            .map(|value| Ok((key.call(std::slice::from_ref(&value))?, value)))
            .collect::<Result<Vec<_>, ndc_vm::VmError>>()
            .map_err(|e| anyhow!(e))?;
        try_sort_by(&mut keyed, |(a, _), (b, _)| {
            a.try_cmp(b).map_err(|e: String| anyhow!(e))
        })?;
        values.extend(keyed.into_iter().map(|(_, value)| value));
        Ok(())
    }

    /// Returns a sorted copy of the input sequence as a list.
    #[function(signature = "<T>(Iterable<T>) -> [T]")]
    pub fn sorted(seq: Value) -> anyhow::Result<Value> {
        let mut list: Vec<Value> = seq
            .iter()
            .ok_or_else(|| anyhow!("sorted requires a sequence"))?
            .collect();
        try_sort_by(&mut list, |a, b| {
            a.try_cmp(b).map_err(|e: String| anyhow!(e))
        })?;
        Ok(Value::list(list))
    }

    /// Sorts the given sequence using a comparing function, returning a new list with the elements in the sorted order.
    ///
    /// The comparing function returns an Int, a Float or a Number, which is compared to `0` to determine the relative ordering such that:
    /// - for values lower than `0` the first argument is smaller than the second argument
    /// - for values higher than `0` the first argument is greater than the second argument
    /// - for values equal to `0` the first argument is equal to the second argument
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> Int) -> [T]")]
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> Float) -> [T]")]
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> Number) -> [T]")]
    pub fn sorted_by(seq: Value, comp: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut list: Vec<Value> = seq
            .iter()
            .ok_or_else(|| anyhow!("sorted_by requires a sequence"))?
            .collect();
        sort_values(&mut list, comp)?;
        Ok(Value::list(list))
    }

    /// Returns the elements of the sequence as a list sorted by the key the function gives each
    /// element, smallest key first. Elements with equal keys keep their order, and the function
    /// runs once per element: `words.sorted_by_key(len)` gives the words shortest first.
    #[function(signature = "<T, U>(Iterable<T>, fn(T) -> U) -> [T]")]
    pub fn sorted_by_key(seq: Value, key: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut list: Vec<Value> = seq
            .iter()
            .ok_or_else(|| anyhow!("sorted_by_key requires a sequence"))?
            .collect();
        sort_values_by_key(&mut list, key)?;
        Ok(Value::list(list))
    }

    /// Returns the length of a string in bytes.
    pub fn byte_len(str: &str) -> i64 {
        str.len() as i64
    }

    /// Returns the number of elements of a collection whose size is known: a list, deque, map or
    /// heap, or a string, for which it's the number of UTF-8 characters. A tuple has a `len` of its
    /// own. A lazy sequence's length isn't known without making its elements, which `count` does.
    #[function(signature = "<T>([T]) -> Int")]
    #[function(signature = "(Range) -> Int")]
    #[function(signature = "(String) -> Int")]
    #[function(signature = "<K, V>(%{K: V}) -> Int")]
    #[function(signature = "<T>(Deque<T>) -> Int")]
    #[function(signature = "<T>(MinHeap<T>) -> Int")]
    #[function(signature = "<T>(MaxHeap<T>) -> Int")]
    pub fn len(seq: Value) -> anyhow::Result<i64> {
        i64::try_from(size(&seq)?)
            .map_err(|_too_many| anyhow!("{seq} has more elements than an Int can count"))
    }

    /// Returns whether a collection whose size is known has no elements: `[].is_empty` and
    /// `"".is_empty` are `true`, `%{1}.is_empty` is `false`. It takes what `len` takes.
    #[function(signature = "<T>([T]) -> Bool")]
    #[function(signature = "(Range) -> Bool")]
    #[function(signature = "(String) -> Bool")]
    #[function(signature = "<K, V>(%{K: V}) -> Bool")]
    #[function(signature = "<T>(Deque<T>) -> Bool")]
    #[function(signature = "<T>(MinHeap<T>) -> Bool")]
    #[function(signature = "<T>(MaxHeap<T>) -> Bool")]
    pub fn is_empty(seq: Value) -> anyhow::Result<bool> {
        Ok(size(&seq)? == 0)
    }

    /// Reduces/folds the given sequence using the given combining function and a custom initial value.
    #[function(signature = "<T, A>(Iterable<T>, A, fn(A, T) -> A) -> A")]
    pub fn fold(
        seq: Value,
        initial: Value,
        function: &mut VmCallable<'_>,
    ) -> anyhow::Result<Value> {
        fold_iterator(
            seq.iter()
                .ok_or_else(|| anyhow!("fold requires a sequence"))?,
            initial,
            function,
        )
    }

    /// Reduces/folds the given sequence using the given combining function.
    #[function(signature = "<T>(Iterable<T>, fn(T, T) -> T) -> T")]
    pub fn reduce(seq: Value, function: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut iterator = seq
            .iter()
            .ok_or_else(|| anyhow!("reduce requires a sequence"))?;
        let fst = iterator
            .next()
            .ok_or_else(|| anyhow!("first argument to reduce must not be empty"))?;
        fold_iterator(iterator, fst, function)
    }

    /// Folds the sequence like `fold`, but returns every intermediate accumulator instead of only
    /// the last one: `[1, 2, 3].scan(0, fn(acc, x) => acc + x)` gives `[1, 3, 6]`. The initial
    /// value is not part of the result, so it has one element per element of `seq`.
    #[function(signature = "<T, A>(Iterable<T>, A, fn(A, T) -> A) -> [A]")]
    pub fn scan(
        seq: Value,
        initial: Value,
        function: &mut VmCallable<'_>,
    ) -> anyhow::Result<Value> {
        let mut out = Vec::new();
        scan_into(
            seq.iter()
                .ok_or_else(|| anyhow!("scan requires a sequence"))?,
            initial,
            function,
            &mut out,
        )?;
        Ok(Value::list(out))
    }

    /// Like `scan`, but starts from the first element instead of an initial value, as `reduce`
    /// does for `fold`: `[3, 1, 4, 1, 5].scan(max)` gives `[3, 3, 4, 4, 5]`. The first element
    /// is the first step, so the result has one element per element of `seq`.
    #[function(name = "scan", signature = "<T>(Iterable<T>, fn(T, T) -> T) -> [T]")]
    pub fn scan_first(seq: Value, function: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut iterator = seq
            .iter()
            .ok_or_else(|| anyhow!("scan requires a sequence"))?;
        let mut out = Vec::new();
        if let Some(first) = iterator.next() {
            out.push(first.clone());
            scan_into(iterator, first, function, &mut out)?;
        }
        Ok(Value::list(out))
    }

    /// Filters the given sequence using the `predicate`.
    #[function(signature = "<T>(Iterable<T>, fn(T) -> Bool) -> [T]")]
    pub fn filter(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut out = Vec::new();
        for element in seq
            .iter()
            .ok_or_else(|| anyhow!("filter requires a sequence"))?
        {
            match predicate
                .call(std::slice::from_ref(&element))
                .map_err(|e| anyhow!(e))?
            {
                Value::Bool(true) => out.push(element),
                Value::Bool(false) => {}
                _ => return Err(anyhow!("return value of predicate must be a boolean")),
            }
        }
        Ok(Value::list(out))
    }

    /// Returns the number of elements in the input sequence for which the given `predicate` returns `true`.
    #[function(signature = "<T>(Iterable<T>, fn(T) -> Bool) -> Int")]
    pub fn count(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut out = 0i64;
        for element in seq
            .iter()
            .ok_or_else(|| anyhow!("count requires a sequence"))?
        {
            match predicate.call(&[element]).map_err(|e| anyhow!(e))? {
                Value::Bool(true) => out += 1,
                Value::Bool(false) => {}
                _ => return Err(anyhow!("return value of predicate must be a boolean")),
            }
        }
        Ok(Value::Int(out))
    }

    /// Returns the first element of the sequence, or results in an error if it's empty.
    #[function(signature = "<T>(Iterable<T>) -> T")]
    pub fn first(seq: Value) -> anyhow::Result<Value> {
        seq.iter()
            .ok_or_else(|| anyhow!("first requires a sequence"))?
            .next()
            .ok_or_else(|| anyhow!("collection is empty"))
    }

    /// Returns the first element of the sequence, or `None` if it's empty.
    #[function(name = "first?", signature = "<T>(Iterable<T>) -> Option<T>")]
    pub fn maybe_first(seq: Value) -> anyhow::Result<Value> {
        Ok(Value::option(
            seq.iter()
                .ok_or_else(|| anyhow!("first? requires a sequence"))?
                .next(),
        ))
    }

    /// Returns the last element of the sequence, or results in an error if it's empty.
    #[function(signature = "<T>(Iterable<T>) -> T")]
    pub fn last(seq: Value) -> anyhow::Result<Value> {
        backwards(&seq, "last")?
            .next()
            .ok_or_else(|| anyhow!("collection is empty"))
    }

    /// Returns the last element of the sequence, or `None` if it's empty.
    #[function(name = "last?", signature = "<T>(Iterable<T>) -> Option<T>")]
    pub fn maybe_last(seq: Value) -> anyhow::Result<Value> {
        Ok(Value::option(backwards(&seq, "last?")?.next()))
    }

    /// Returns the first element the `predicate` is true for, or results in an error if there's none.
    #[function(name = "first", signature = "<T>(Iterable<T>, fn(T) -> Bool) -> T")]
    pub fn first_where(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let elements = seq
            .iter()
            .ok_or_else(|| anyhow!("first requires a sequence"))?;
        first_match(elements, predicate)?.ok_or_else(|| anyhow!("first did not find anything"))
    }

    /// Returns the first element the `predicate` is true for, or `None` if there's none.
    #[function(
        name = "first?",
        signature = "<T>(Iterable<T>, fn(T) -> Bool) -> Option<T>"
    )]
    pub fn maybe_first_where(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let elements = seq
            .iter()
            .ok_or_else(|| anyhow!("first? requires a sequence"))?;
        Ok(Value::option(first_match(elements, predicate)?))
    }

    /// Returns the last element the `predicate` is true for, or results in an error if there's none.
    /// It tries the elements from the last one back.
    #[function(name = "last", signature = "<T>(Iterable<T>, fn(T) -> Bool) -> T")]
    pub fn last_where(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        first_match(backwards(&seq, "last")?, predicate)?
            .ok_or_else(|| anyhow!("last did not find anything"))
    }

    /// Returns the last element the `predicate` is true for, or `None` if there's none.
    /// It tries the elements from the last one back.
    #[function(
        name = "last?",
        signature = "<T>(Iterable<T>, fn(T) -> Bool) -> Option<T>"
    )]
    pub fn maybe_last_where(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        Ok(Value::option(first_match(
            backwards(&seq, "last?")?,
            predicate,
        )?))
    }

    /// The same as `first` with a function: returns the first element the `predicate` is true for.
    #[function(signature = "<T>(Iterable<T>, fn(T) -> Bool) -> T")]
    pub fn find(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let elements = seq
            .iter()
            .ok_or_else(|| anyhow!("find requires a sequence"))?;
        first_match(elements, predicate)?.ok_or_else(|| anyhow!("find did not find anything"))
    }

    /// Returns the first index of the element for which the `predicate` is true in the input sequence.
    #[function(signature = "<T>(Iterable<T>, fn(T) -> Bool) -> Int")]
    pub fn locate(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        for (idx, element) in seq
            .iter()
            .ok_or_else(|| anyhow!("locate requires a sequence"))?
            .enumerate()
        {
            match predicate.call(&[element]).map_err(|e| anyhow!(e))? {
                Value::Bool(true) => return Ok(Value::Int(idx as i64)),
                Value::Bool(false) => {}
                _ => return Err(anyhow!("return value of predicate must be a boolean")),
            }
        }
        Err(anyhow!("locate did not find anything"))
    }

    /// Returns the first index of the element or produces an error
    #[function(name = "locate", signature = "<T>(Iterable<T>, T) -> Int")]
    pub fn locate_element(seq: Value, element: Value) -> anyhow::Result<Value> {
        for (idx, el) in seq
            .iter()
            .ok_or_else(|| anyhow!("locate requires a sequence"))?
            .enumerate()
        {
            if el == element {
                return Ok(Value::Int(idx as i64));
            }
        }
        Err(anyhow!("locate did not find anything"))
    }

    /// Returns `true` if the `predicate` is true for none of the elements in `seq`.
    #[function(signature = "<T>(Iterable<T>, fn(T) -> Bool) -> Bool")]
    pub fn none(seq: Value, function: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        for item in seq
            .iter()
            .ok_or_else(|| anyhow!("none requires a sequence"))?
        {
            match function.call(&[item]).map_err(|e| anyhow!(e))? {
                Value::Bool(true) => return Ok(Value::Bool(false)),
                Value::Bool(false) => {}
                v => {
                    return Err(anyhow!(
                        "invalid return type, predicate returned {}",
                        v.static_type()
                    ));
                }
            }
        }
        Ok(Value::Bool(true))
    }

    /// Returns `true` if the `predicate` is true for all the elements in `seq`.
    #[function(signature = "<T>(Iterable<T>, fn(T) -> Bool) -> Bool")]
    pub fn all(seq: Value, function: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        for item in seq
            .iter()
            .ok_or_else(|| anyhow!("all requires a sequence"))?
        {
            match function.call(&[item]).map_err(|e| anyhow!(e))? {
                Value::Bool(true) => {}
                Value::Bool(false) => return Ok(Value::Bool(false)),
                v => {
                    return Err(anyhow!(
                        "invalid return type, predicate returned {}",
                        v.static_type()
                    ));
                }
            }
        }
        Ok(Value::Bool(true))
    }

    /// Returns `true` if the `predicate` is true for any of the elements in `seq`.
    #[function(signature = "<T>(Iterable<T>, fn(T) -> Bool) -> Bool")]
    pub fn any(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        for item in seq
            .iter()
            .ok_or_else(|| anyhow!("any requires a sequence"))?
        {
            match predicate.call(&[item]).map_err(|e| anyhow!(e))? {
                Value::Bool(true) => return Ok(Value::Bool(true)),
                Value::Bool(false) => {}
                v => {
                    return Err(anyhow!(
                        "invalid return type, predicate returned {}",
                        v.static_type()
                    ));
                }
            }
        }
        Ok(Value::Bool(false))
    }

    /// Applies the function to each element in a sequence returning the result as a list.
    #[function(signature = "<T, U>(Iterable<T>, fn(T) -> U) -> [U]")]
    pub fn map(seq: Value, function: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut out = Vec::new();
        for item in seq
            .iter()
            .ok_or_else(|| anyhow!("map requires a sequence"))?
        {
            out.push(function.call(&[item]).map_err(|e| anyhow!(e))?);
        }
        Ok(Value::list(out))
    }

    /// Applies a function to each item in a sequence, flattens the resulting sequences, and returns a single combined sequence.
    #[function(signature = "<T, U>(Iterable<T>, fn(T) -> Iterable<U>) -> [U]")]
    pub fn flat_map(seq: Value, function: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut out = Vec::new();
        for item in seq
            .iter()
            .ok_or_else(|| anyhow!("flat_map requires a sequence"))?
        {
            let result = function.call(&[item]).map_err(|e| anyhow!(e))?;
            let inner = result
                .iter()
                .ok_or_else(|| anyhow!("callable argument to flat_map must return a sequence"))?;
            out.extend(inner);
        }
        Ok(Value::list(out))
    }

    /// Returns the first element of the sequence or the `default` value otherwise.
    #[function(signature = "<T>(Iterable<T>, T) -> T")]
    pub fn first_or(seq: Value, default: Value) -> Value {
        seq.iter().and_then(|mut i| i.next()).unwrap_or(default)
    }

    /// Returns the first element of the sequence or the return value of the given function.
    #[function(signature = "<T>(Iterable<T>, fn() -> T) -> T")]
    pub fn first_or_else(seq: Value, default: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        if let Some(item) = seq.iter().and_then(|mut i| i.next()) {
            return Ok(item);
        }
        default.call(&[]).map_err(|e| anyhow!(e))
    }

    /// Returns the elements of `seq` up to the first the `predicate` gives `false` for, as a list.
    #[function(signature = "<T>(Iterable<T>, fn(T) -> Bool) -> [T]")]
    pub fn take_while(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut out = Vec::new();
        for element in seq
            .iter()
            .ok_or_else(|| anyhow!("take_while requires a sequence"))?
        {
            match predicate
                .call(std::slice::from_ref(&element))
                .map_err(|e| anyhow!(e))?
            {
                Value::Bool(true) => out.push(element),
                Value::Bool(false) => break,
                _ => return Err(anyhow!("return value of predicate must be a boolean")),
            }
        }
        Ok(Value::list(out))
    }

    /// Returns the elements of `seq` from the first the `predicate` gives `false` for on, as a list.
    #[function(signature = "<T>(Iterable<T>, fn(T) -> Bool) -> [T]")]
    pub fn skip_while(seq: Value, predicate: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let mut iter = seq
            .iter()
            .ok_or_else(|| anyhow!("skip_while requires a sequence"))?;
        let mut out = Vec::new();
        for element in iter.by_ref() {
            match predicate
                .call(std::slice::from_ref(&element))
                .map_err(|e| anyhow!(e))?
            {
                Value::Bool(true) => {}
                Value::Bool(false) => {
                    out.push(element);
                    break;
                }
                _ => return Err(anyhow!("return value of predicate must be a boolean")),
            }
        }
        out.extend(iter);
        Ok(Value::list(out))
    }

    /// Returns the `k` sized permutations of the given sequence `seq` as a list of lists.
    #[function(signature = "<T>(Iterable<T>, Int) -> [[T]]")]
    pub fn permutations(seq: Value, k: usize) -> anyhow::Result<Value> {
        Ok(Value::list(
            seq.iter()
                .ok_or_else(|| anyhow!("permutations requires a sequence"))?
                .permutations(k)
                .map(Value::list)
                .collect::<Vec<Value>>(),
        ))
    }

    /// Returns every order of all the elements of `seq`, as a list of lists:
    /// `[1, 2, 3].permutations` gives `[[1,2,3],[1,3,2],[2,1,3],[2,3,1],[3,1,2],[3,2,1]]`.
    #[function(name = "permutations", signature = "<T>(Iterable<T>) -> [[T]]")]
    pub fn all_permutations(seq: Value) -> anyhow::Result<Value> {
        let elements: Vec<Value> = seq
            .iter()
            .ok_or_else(|| anyhow!("permutations requires a sequence"))?
            .collect();
        let k = elements.len();
        Ok(Value::list(
            elements
                .into_iter()
                .permutations(k)
                .map(Value::list)
                .collect::<Vec<Value>>(),
        ))
    }

    /// Returns all prefixes of the string as a list of strings.
    #[function(name = "prefixes", return_type = Vec<String>)]
    pub fn prefixes_string(text: &str) -> Value {
        Value::list(
            text.chars()
                .scan(String::new(), |acc, c| {
                    acc.push(c);
                    Some(Value::string(acc.clone()))
                })
                .collect(),
        )
    }

    /// Returns all prefixes of a sequence, each as a list.
    #[function(signature = "<T>(Iterable<T>) -> [[T]]")]
    pub fn prefixes(seq: Value) -> anyhow::Result<Value> {
        Ok(Value::list(
            seq.iter()
                .ok_or_else(|| anyhow!("prefixes requires a sequence"))?
                .scan(Vec::new(), |acc, item| {
                    acc.push(item);
                    Some(Value::list(acc.clone()))
                })
                .collect(),
        ))
    }

    /// Returns all suffixes of the string as a list of strings.
    #[function(name = "suffixes", return_type = Vec<String>)]
    pub fn suffixes_string(text: &str) -> Value {
        Value::list(
            text.char_indices()
                .map(|(i, _)| Value::string(text[i..].to_string()))
                .collect(),
        )
    }

    /// Returns all suffixes of a sequence, each as a list.
    #[function(signature = "<T>(Iterable<T>) -> [[T]]")]
    pub fn suffixes(seq: Value) -> anyhow::Result<Value> {
        let out: Vec<Value> = seq
            .iter()
            .ok_or_else(|| anyhow!("suffixes requires a sequence"))?
            .collect();
        Ok(Value::list(
            (0..out.len())
                .map(|i| Value::list(out[i..].to_vec()))
                .collect(),
        ))
    }

    /// Transposes a sequence of lists, or of strings, turning rows into columns, and returns the result as a list of lists.
    #[function(signature = "<T>(Iterable<[T]>) -> [[T]]")]
    #[function(signature = "(Iterable<String>) -> [[String]]")]
    pub fn transposed(seq: Value) -> anyhow::Result<Value> {
        transpose(&seq)
    }

    /// Returns each element paired with the next, wrapping around from the last element to the first: `[1, 2, 3]` gives `[(1, 2), (2, 3), (3, 1)]`.
    #[function(signature = "<T>(Iterable<T>) -> [(T, T)]")]
    pub fn circular_pairwise(seq: Value) -> anyhow::Result<Value> {
        Ok(Value::list(
            seq.iter()
                .ok_or_else(|| anyhow!("circular_pairwise requires a sequence"))?
                .collect::<Vec<_>>()
                .iter()
                .circular_tuple_windows::<(_, _)>()
                .map(|(a, b)| Value::tuple(vec![a.clone(), b.clone()]))
                .collect::<Vec<_>>(),
        ))
    }

    /// Returns a list of all size-2 windows in `seq`.
    #[function(signature = "<T>(Iterable<T>) -> [(T, T)]")]
    pub fn pairwise(seq: Value) -> anyhow::Result<Value> {
        Ok(Value::list(
            seq.iter()
                .ok_or_else(|| anyhow!("pairwise requires a sequence"))?
                .collect::<Vec<_>>()
                .windows(2)
                .map(|w| Value::tuple(w.to_vec()))
                .collect::<Vec<_>>(),
        ))
    }

    /// Applies a function to each pair of consecutive elements in a sequence and returns the results as a list.
    #[function(
        name = "pairwise",
        signature = "<T, U>(Iterable<T>, fn(T, T) -> U) -> [U]"
    )]
    pub fn pairwise_map(seq: Value, function: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        let main: Vec<Value> = seq
            .iter()
            .ok_or_else(|| anyhow!("pairwise requires a sequence"))?
            .collect();
        let mut out = Vec::with_capacity(main.len().saturating_sub(1));
        for (a, b) in main.into_iter().tuple_windows() {
            out.push(function.call(&[a, b]).map_err(|e| anyhow!(e))?);
        }
        Ok(Value::list(out))
    }

    /// Returns a list of all contiguous windows of `length` size. The windows overlap. If the `seq` is shorter than size, the iterator returns no values.
    #[function(signature = "<T>(Iterable<T>, Int) -> [[T]]")]
    pub fn windows(seq: Value, length: usize) -> anyhow::Result<Value> {
        if length == 0 {
            return Err(anyhow!("window size must be non-zero"));
        }
        Ok(Value::list(
            seq.iter()
                .ok_or_else(|| anyhow!("windows requires a sequence"))?
                .collect::<Vec<Value>>()
                .windows(length)
                .map(|w| Value::list(w.to_vec()))
                .collect::<Vec<Value>>(),
        ))
    }

    /// Return a list that represents the powerset of the elements of `seq`.
    ///
    /// The powerset of a set contains all subsets including the empty set and the full input set. A powerset has length `2^n` where `n` is the length of the input set.
    /// Each list produced by this function represents a subset of the elements in the source sequence.
    #[function(signature = "<T>(Iterable<T>) -> [[T]]")]
    pub fn subsequences(seq: Value) -> anyhow::Result<Value> {
        Ok(Value::list(
            seq.iter()
                .ok_or_else(|| anyhow!("subsequences requires a sequence"))?
                .powerset()
                .map(Value::list)
                .collect::<Vec<Value>>(),
        ))
    }

    /// Return a list that represents the powerset of the elements of `seq` that are exactly `length` long.
    #[function(name = "subsequences", signature = "<T>(Iterable<T>, Int) -> [[T]]")]
    pub fn subsequences_len(seq: Value, length: usize) -> anyhow::Result<Value> {
        Ok(Value::list(
            seq.iter()
                .ok_or_else(|| anyhow!("subsequences requires a sequence"))?
                .powerset()
                .filter(|x| x.len() == length)
                .map(Value::list)
                .collect::<Vec<Value>>(),
        ))
    }

    /// Computes the Cartesian product of a sequence of lists, returning a list of all possible combinations where each combination contains one element from each list.
    ///
    /// Example:
    /// ```ndc
    /// multi_cartesian_product([[1, 2], [3, 4, 5]])
    /// [[1,3],[1,4],[1,5],[2,3],[2,4],[2,5]]
    /// ```
    #[function(signature = "<T>(Iterable<[T]>) -> [[T]]")]
    pub fn multi_cartesian_product(seq: Value) -> anyhow::Result<Value> {
        cartesian_product(&seq)
    }

    /// Split the input sequence into evenly sized chunks. If the input length of the sequence
    /// is not dividable by the chunk_size the last chunk will contain fewer elements.
    #[function(signature = "<T>(Iterable<T>, Int) -> [[T]]")]
    pub fn chunks(seq: Value, chunk_size: usize) -> anyhow::Result<Value> {
        if chunk_size == 0 {
            return Err(anyhow!("chunk size must be non-zero"));
        }
        Ok(Value::list(
            seq.iter()
                .ok_or_else(|| anyhow!("chunks requires a sequence"))?
                .chunks(chunk_size)
                .into_iter()
                .map(|chunk| Value::list(chunk.collect_vec()))
                .collect_vec(),
        ))
    }

    /// Groups the elements of `seq` by the key `key` gives each, in a map from each key to the
    /// elements with that key, in the order they come in `seq`:
    /// `["apple", "bean", "avocado"].group_by(fn(s) => s[0])` gives
    /// `%{"a": ["apple", "avocado"], "b": ["bean"]}`.
    #[function(signature = "<T, K>(Iterable<T>, fn(T) -> K) -> %{K: [T]}")]
    pub fn group_by(seq: Value, key: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        use ndc_vm::hash_map::HashMap;

        let mut groups: HashMap<Value, Vec<Value>> = HashMap::default();
        for element in seq
            .iter()
            .ok_or_else(|| anyhow!("group_by requires a sequence"))?
        {
            let key = key
                .call(std::slice::from_ref(&element))
                .map_err(|e| anyhow!(e))?;
            groups.entry(key).or_default().push(element);
        }
        let entries = groups
            .into_iter()
            .map(|(key, group)| (key, Value::list(group)))
            .collect();
        Ok(Value::Object(Rc::new(Object::map(entries, None))))
    }

    /// Splits `seq` into runs of equal neighbours: `[1, 1, 2, 1, 1].chunk_by()` gives
    /// `[[1, 1], [2], [1, 1]]`.
    #[function(signature = "<T>(Iterable<T>) -> [[T]]")]
    pub fn chunk_by(seq: Value) -> anyhow::Result<Value> {
        chunk_by_with(&seq, |a, b| Ok(a == b))
    }

    /// Splits `seq` into runs, starting a new one between two neighbours `same` gives `false`
    /// for: `[1, 2, 3, 5, 6].chunk_by(fn(a, b) => b == a + 1)` gives `[[1, 2, 3], [5, 6]]`.
    #[function(
        name = "chunk_by",
        signature = "<T>(Iterable<T>, fn(T, T) -> Bool) -> [[T]]"
    )]
    pub fn chunk_by_predicate(seq: Value, same: &mut VmCallable<'_>) -> anyhow::Result<Value> {
        chunk_by_with(&seq, |a, b| {
            match same.call(&[a.clone(), b.clone()]).map_err(|e| anyhow!(e))? {
                Value::Bool(same) => Ok(same),
                _ => Err(anyhow!("return value of predicate must be a boolean")),
            }
        })
    }

    /// Returns a list of `times` copies of `value`, which share no list, map or other container:
    /// in `let grid = 0.repeat(3).repeat(2)`, `grid[0][0] = 1` changes only the first row. Use
    /// `repeat(value)` for a lazy sequence of them without end.
    #[function(name = "repeat", signature = "<T>(T, Int) -> [T]")]
    pub fn repeat_times(value: Value, times: usize) -> anyhow::Result<Value> {
        let mut values = Vec::new();
        values
            .try_reserve_exact(times)
            .map_err(|_too_many| anyhow!("can't make a list of {times} elements"))?;
        // A number or a Bool is its own copy, and a list of them is quicker to fill.
        match value {
            Value::Object(_) => {
                values.extend(std::iter::repeat_with(|| value.deep_copy()).take(times));
            }
            scalar => values.resize(times, scalar),
        }
        Ok(Value::list(values))
    }
}

/// The number of elements of a collection whose size is known, which `len` and `is_empty` take:
/// a string's is its number of characters.
fn size(seq: &Value) -> anyhow::Result<u128> {
    let unknown = || anyhow!("cannot determine the length of {}", seq.static_type());
    let Value::Object(obj) = seq else {
        return Err(unknown());
    };
    let size = match obj.as_ref() {
        Object::List(l) => l.borrow().len(),
        Object::Deque(d) => d.borrow().len(),
        Object::String(s) => s.char_count(),
        Object::Map { entries, .. } => entries.borrow().len(),
        Object::MinHeap(h) => h.borrow().len(),
        Object::MaxHeap(h) => h.borrow().len(),
        Object::Range(range) => return Ok(range.len()),
        _ => return Err(unknown()),
    };
    Ok(size as u128)
}

/// The runs of `seq`, a new one starting between two neighbours `same` gives `false` for.
fn chunk_by_with(
    seq: &Value,
    mut same: impl FnMut(&Value, &Value) -> anyhow::Result<bool>,
) -> anyhow::Result<Value> {
    let mut chunks = Vec::new();
    let mut chunk: Vec<Value> = Vec::new();
    for element in seq
        .iter()
        .ok_or_else(|| anyhow!("chunk_by requires a sequence"))?
    {
        if let Some(last) = chunk.last()
            && !same(last, &element)?
        {
            chunks.push(Value::list(std::mem::take(&mut chunk)));
        }
        chunk.push(element);
    }
    if !chunk.is_empty() {
        chunks.push(Value::list(chunk));
    }
    Ok(Value::list(chunks))
}

fn transpose(seq: &Value) -> anyhow::Result<Value> {
    let main: Vec<Value> = seq
        .iter()
        .ok_or_else(|| anyhow!("transposed requires a sequence"))?
        .collect();
    let mut iterators: Vec<Box<dyn Iterator<Item = Value>>> = Vec::new();
    for elem in main {
        iterators.push(Box::new(elem.iter().ok_or_else(|| {
            anyhow!("elements of transposed sequence must be iterable")
        })?));
    }
    let mut out = Vec::new();
    loop {
        let row: Vec<Value> = iterators.iter_mut().filter_map(|i| i.next()).collect();
        if row.is_empty() {
            return Ok(Value::list(out));
        }
        out.push(Value::list(row));
    }
}

fn cartesian_product(seq: &Value) -> anyhow::Result<Value> {
    let mut iterators = Vec::new();
    for elem in seq
        .iter()
        .ok_or_else(|| anyhow!("multi_cartesian_product requires a sequence"))?
    {
        let inner: Vec<Value> = elem
            .iter()
            .ok_or_else(|| anyhow!("elements of sequence must be iterable"))?
            .collect_vec();
        iterators.push(inner.into_iter());
    }
    Ok(Value::list(
        iterators
            .into_iter()
            .multi_cartesian_product()
            .map(Value::list)
            .collect_vec(),
    ))
}

fn by_key(seq: &Value, func: &mut VmCallable<'_>, better: Ordering) -> anyhow::Result<Value> {
    let mut best_value: Option<Value> = None;
    let mut best_key: Option<Value> = None;
    for value in seq.iter().ok_or_else(|| anyhow!("sequence is required"))? {
        let new_key = func
            .call(std::slice::from_ref(&value))
            .map_err(|e| anyhow!(e))?;
        let is_better = match &best_key {
            None => true,
            Some(current_best) => {
                new_key
                    .try_cmp(current_best)
                    .map_err(|e: String| anyhow!(e))?
                    == better
            }
        };
        if is_better {
            best_key = Some(new_key);
            best_value = Some(value);
        }
    }
    best_value.ok_or_else(|| anyhow!("sequence was empty"))
}

fn by_comp(seq: &Value, comp: &mut VmCallable<'_>, better: Ordering) -> anyhow::Result<Value> {
    let mut best: Option<Value> = None;
    for value in seq.iter().ok_or_else(|| anyhow!("sequence is required"))? {
        let is_better = match &best {
            None => true,
            Some(current) => {
                let result = comp
                    .call(&[value.clone(), current.clone()])
                    .map_err(|e| anyhow!(e))?;
                result.cmp_to_zero().map_err(|e| anyhow!(e))? == better
            }
        };
        if is_better {
            best = Some(value);
        }
    }
    best.ok_or_else(|| anyhow!("sequence was empty"))
}

fn fold_iterator(
    iter: impl Iterator<Item = Value>,
    initial: Value,
    function: &mut VmCallable<'_>,
) -> anyhow::Result<Value> {
    let mut acc = initial;
    for item in iter {
        acc = function.call(&[acc, item]).map_err(|e| anyhow!(e))?;
    }
    Ok(acc)
}

/// Pushes each accumulator a fold of `iter` from `initial` goes through onto `out`.
fn scan_into(
    iter: impl Iterator<Item = Value>,
    initial: Value,
    function: &mut VmCallable<'_>,
    out: &mut Vec<Value>,
) -> anyhow::Result<()> {
    let mut acc = initial;
    for item in iter {
        acc = function.call(&[acc, item]).map_err(|e| anyhow!(e))?;
        out.push(acc.clone());
    }
    Ok(())
}

pub mod extra {
    use ndc_core::FunctionRegistry;
    use ndc_vm::NativeSpec;
    use ndc_vm::error::VmError;
    use ndc_vm::value::{NativeFunc, Object, Value};
    use std::rc::Rc;

    pub fn register(env: &mut FunctionRegistry<NativeSpec>) {
        // Every tuple, the empty one too, has a length.
        let tuple_len = |args: &[Value]| match args {
            [Value::Object(object)] => match object.as_ref() {
                Object::Tuple(values) => Ok(Value::Int(values.len() as i64)),
                _ => Err(VmError::native("len of a tuple takes a tuple")),
            },
            _ => Err(VmError::native("len of a tuple takes a tuple")),
        };
        env.declare_global_fn(NativeSpec::with_signature(
            "len",
            "Returns the number of elements of a tuple.",
            "<..A>((..A)) -> Int",
            move || NativeFunc::Simple(Box::new(tuple_len)),
        ));
        for (name, signature, documentation) in [
            (
                "first",
                "<A, ..R>((A, ..R)) -> A",
                "Returns the first element of a tuple.",
            ),
            (
                "last",
                "<..R, A>((..R, A)) -> A",
                "Returns the last element of a tuple.",
            ),
        ] {
            env.declare_global_fn(NativeSpec::with_signature(
                name,
                documentation,
                signature,
                move || NativeFunc::Simple(Box::new(move |args| tuple_end(args, name == "first"))),
            ));
        }
        env.declare_global_fn(NativeSpec::with_signature(
            "++",
            "Concatenates two tuples into a new tuple.",
            "<..A, ..B>((..A), (..B)) -> (..A, ..B)",
            move || NativeFunc::Simple(Box::new(concatenate)),
        ));
        // A signature can't say "the elements of `(..A)` backwards", so each
        // length of tuple reversed, up to twelve, gets its own overload, as
        // each length zipped does below.
        for length in 2..=LONGEST {
            let names = names(length);
            let backwards = names.iter().rev().copied().collect::<Vec<_>>();
            env.declare_global_fn(NativeSpec::with_signature(
                "reversed",
                "Returns a tuple of the elements of a tuple in reverse order: `(1, \"a\").reversed` gives `(\"a\", 1)`.",
                format!(
                    "<{}>(({})) -> ({})",
                    names.join(", "),
                    names.join(", "),
                    backwards.join(", ")
                ),
                move || NativeFunc::Simple(Box::new(reverse)),
            ));
        }
        // Two or more sequences zip into tuples of their elements.
        for length in 2..=LONGEST {
            let names = names(length);
            let sequences = names
                .iter()
                .map(|name| format!("Iterable<{name}>"))
                .collect::<Vec<_>>()
                .join(", ");
            env.declare_global_fn(NativeSpec::with_signature(
                "zip",
                ZIP_DOCUMENTATION,
                format!(
                    "<{}>({sequences}) -> [({})]",
                    names.join(", "),
                    names.join(", ")
                ),
                move || NativeFunc::Simple(Box::new(zip)),
            ));
        }
    }

    /// The longest tuple a native that needs one overload per length takes or
    /// gives, as Rust's standard library implements its traits for tuples of
    /// up to twelve elements.
    const LONGEST: usize = 12;

    /// The first `count` type parameters, `A` to `L`.
    fn names(count: usize) -> Vec<&'static str> {
        ["A", "B", "C", "D", "E", "F", "G", "H", "I", "J", "K", "L"][..count].to_vec()
    }

    /// The tuple in `args` with its elements in reverse order.
    fn reverse(args: &[Value]) -> Result<Value, VmError> {
        let [Value::Object(object)] = args else {
            return Err(VmError::native("expected one tuple"));
        };
        let Object::Tuple(values) = object.as_ref() else {
            return Err(VmError::native("expected a tuple"));
        };
        Ok(Value::tuple(values.iter().rev().cloned().collect()))
    }

    const ZIP_DOCUMENTATION: &str = "Zips two or more sequences together into a list of tuples. The result length is the minimum length of the inputs.";

    /// The tuple of the elements of the two tuples in `args`, in order.
    fn concatenate(args: &[Value]) -> Result<Value, VmError> {
        let [Value::Object(left), Value::Object(right)] = args else {
            return Err(VmError::native("expected two tuples".to_string()));
        };
        let (Object::Tuple(left), Object::Tuple(right)) = (left.as_ref(), right.as_ref()) else {
            return Err(VmError::native("expected two tuples".to_string()));
        };
        Ok(Value::tuple(left.iter().chain(right).cloned().collect()))
    }

    /// The first or last element of the tuple in `args`.
    fn tuple_end(args: &[Value], first: bool) -> Result<Value, VmError> {
        let [Value::Object(object)] = args else {
            return Err(VmError::native("expected one tuple".to_string()));
        };
        let Object::Tuple(values) = object.as_ref() else {
            return Err(VmError::native("expected a tuple".to_string()));
        };
        let end = if first { values.first() } else { values.last() };
        end.cloned()
            .ok_or_else(|| VmError::native("the tuple is empty".to_string()))
    }

    fn zip(args: &[Value]) -> Result<Value, VmError> {
        if args.len() < 2 {
            return Err(VmError::native(
                "zip must be called with 2 or more arguments".to_string(),
            ));
        }
        // The iterators are stepped together, so an endless one like `1..`
        // stops with the others.
        let mut iters = args
            .iter()
            .map(|arg| arg.iter())
            .collect::<Option<Vec<_>>>()
            .ok_or_else(|| VmError::native("zip requires sequences".to_string()))?;
        let mut result = Vec::new();
        'zipping: loop {
            let mut tuple = Vec::with_capacity(iters.len());
            for iter in &mut iters {
                let Some(value) = iter.next() else {
                    break 'zipping;
                };
                tuple.push(value);
            }
            result.push(Value::Object(Rc::new(Object::Tuple(tuple))));
        }
        Ok(Value::Object(Rc::new(Object::list(result))))
    }
}
