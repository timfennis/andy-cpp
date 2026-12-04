use ndc_core::collections::HashSet;
use ndc_vm::hash_map::HashMap;
use ndc_vm::value::{MapDefault, Object, Value};
use std::cell::RefCell;
use std::hash::Hash;
use std::rc::Rc;

/// What a map holds.
type Entries = HashMap<Value, Value>;

/// The entries and the default of `value`, a map, as the signature of the
/// native that takes it says it is.
fn map_parts(value: &Value) -> (&RefCell<Entries>, &Option<MapDefault>) {
    if let Value::Object(object) = value
        && let Object::Map { entries, default } = object.as_ref()
    {
        return (entries, default);
    }
    unreachable!(
        "the signature promised a map, but it got {}",
        value.static_type()
    )
}

#[ndc_macros::export_module]
mod inner {

    /// Returns a list of all the keys in the map or set.
    ///
    /// Note that for a set this will return the values in the set.
    #[function(signature = "<K, V>(%{K: V}) -> [K]")]
    pub fn keys(map: &mut HashMap<Value, Value>) -> Value {
        Value::Object(Rc::new(Object::list(
            map.keys().cloned().collect::<Vec<_>>(),
        )))
    }

    /// Returns a list of all the values in the map.
    ///
    /// Note that for sets this will return a list of unit types, you should use keys if you want the values in the set.
    #[function(signature = "<K, V>(%{K: V}) -> [V]")]
    pub fn values(map: &mut HashMap<Value, Value>) -> Value {
        Value::Object(Rc::new(Object::list(
            map.values().cloned().collect::<Vec<_>>(),
        )))
    }

    /// Removes a key from the map or a value from a set.
    #[function(signature = "<K, V>(%{K: V}, K)")]
    pub fn remove(map: &mut HashMap<Value, Value>, key: Value) {
        map.remove(&key);
    }

    /// Removes the entry at `key` from the map and returns its value, or
    /// `None` if the map has no entry for it.
    #[function(name = "remove?", signature = "<K, V>(%{K: V}, K) -> Option<V>")]
    pub fn maybe_remove(map: &mut HashMap<Value, Value>, key: Value) -> Value {
        Value::option(map.remove(&key))
    }

    /// Returns the value at `key`, or `None` if the map has no entry for it.
    /// Unlike `map[key]`, it doesn't fall back on the map's default and adds
    /// nothing to the map.
    #[function(name = "get?", signature = "<K, V>(%{K: V}, K) -> Option<V>")]
    pub fn maybe_get(map: &HashMap<Value, Value>, key: Value) -> Value {
        Value::option(map.get(&key).cloned())
    }

    /// Removes every entry from the map or set. Its default stays.
    #[function(signature = "<K, V>(%{K: V})")]
    pub fn clear(map: &mut HashMap<Value, Value>) {
        map.clear();
    }

    /// Returns true if every key of `left` is a key of `right`.
    #[function(signature = "<K, V, W>(%{K: V}, %{K: W}) -> Bool")]
    pub fn is_subset(left: &HashMap<Value, Value>, right: &HashMap<Value, Value>) -> bool {
        left.keys().all(|key| right.contains_key(key))
    }

    /// Returns true if every key of `right` is a key of `left`.
    #[function(signature = "<K, V, W>(%{K: V}, %{K: W}) -> Bool")]
    pub fn is_superset(left: &HashMap<Value, Value>, right: &HashMap<Value, Value>) -> bool {
        right.keys().all(|key| left.contains_key(key))
    }

    /// Returns true if `left` and `right` have no key in common.
    #[function(signature = "<K, V, W>(%{K: V}, %{K: W}) -> Bool")]
    pub fn is_disjoint(left: &HashMap<Value, Value>, right: &HashMap<Value, Value>) -> bool {
        left.keys().all(|key| !right.contains_key(key))
    }

    /// Removes all keys from the `left` map/set that are present in the `right` map/set.
    #[function(name = "remove", signature = "<K, V, W>(%{K: V}, %{K: W})")]
    pub fn remove_map(left: &mut HashMap<Value, Value>, right: &HashMap<Value, Value>) {
        for key in right.keys() {
            left.remove(key);
        }
    }

    /// Insert a value into a map.
    #[function(name = "insert", signature = "<K, V>(%{K: V}, K, V)")]
    pub fn insert_map(map: &mut HashMap<Value, Value>, key: Value, value: Value) {
        map.insert(key, value);
    }

    /// Inserts a value into a set.
    #[function(name = "insert", signature = "<K>(%{K}, K)")]
    pub fn insert_set(map: &mut HashMap<Value, Value>, key: Value) {
        map.insert(key, Value::unit());
    }

    /// Intersection-assign: retains only elements present in both maps or sets.
    #[function(name = "&=", signature = "<K, V, W>(%{K: V}, %{K: W}) -> %{K: V}")]
    pub fn intersect_assign(lhs: Value, rhs: Value) -> Value {
        change_with(&lhs, &rhs, |entries, other| {
            entries.retain(|key, _| other.contains_key(key));
        });
        lhs
    }

    /// Union-assign: adds all elements from the right map or set into the left.
    #[function(name = "|=", signature = "<K, V>(%{K: V}, %{K: V}) -> %{K: V}")]
    pub fn union_assign(lhs: Value, rhs: Value) -> Value {
        change_with(&lhs, &rhs, |entries, other| {
            for (key, value) in other {
                entries.insert(key.clone(), value.clone());
            }
        });
        lhs
    }

    /// Difference-assign: removes all elements from the left map or set that are present in the right.
    #[function(name = "-=", signature = "<K, V, W>(%{K: V}, %{K: W}) -> %{K: V}")]
    pub fn difference_assign(lhs: Value, rhs: Value) -> Value {
        change_with(&lhs, &rhs, |entries, other| {
            entries.retain(|key, _| !other.contains_key(key));
        });
        lhs
    }

    /// Symmetric-difference-assign: retains only elements present in exactly one of the two maps or sets.
    #[function(name = "~=", signature = "<K, V>(%{K: V}, %{K: V}) -> %{K: V}")]
    pub fn symmetric_difference_assign(lhs: Value, rhs: Value) -> Value {
        change_with(&lhs, &rhs, |entries, other| {
            *entries = symmetric_difference(entries, other);
        });
        lhs
    }

    /// Changes the entries of the map `target` by `change` with those of the
    /// map `other`, which may be the same map, as in `m &= m`: `change` then
    /// gets a copy of them, as a map can't be read while it's changed.
    fn change_with(
        target: &Value,
        other: &Value,
        change: impl FnOnce(&mut HashMap<Value, Value>, &HashMap<Value, Value>),
    ) {
        let ((entries, _), (other, _)) = (map_parts(target), map_parts(other));
        let copy;
        let borrowed;
        let other: &HashMap<Value, Value> = if std::ptr::eq(entries, other) {
            copy = other.borrow().clone();
            &copy
        } else {
            borrowed = other.borrow();
            &borrowed
        };
        change(&mut entries.borrow_mut(), other);
    }

    /// Returns the union (elements that are in either `left` or `right`) of two maps or sets.
    ///
    /// This is the same as evaluating the expression `left | right`.
    #[function(alias = "|", signature = "<K, V>(%{K: V}, %{K: V}) -> %{K: V}")]
    pub fn union(left: Value, right: &HashMap<Value, Value>) -> Value {
        combine(&left, right, union)
    }

    /// Returns the intersection (elements that are in both `left` and `right`) of two maps or sets.
    ///
    /// This is the same as evaluating the expression `left & right`.
    #[function(alias = "&", signature = "<K, V, W>(%{K: V}, %{K: W}) -> %{K: V}")]
    pub fn intersection(left: Value, right: &HashMap<Value, Value>) -> Value {
        combine(&left, right, intersection)
    }

    /// Returns the difference (elements of `left` that aren't in `right`) of two maps or sets.
    ///
    /// This is the same as evaluating the expression `left - right`.
    #[function(alias = "-", signature = "<K, V, W>(%{K: V}, %{K: W}) -> %{K: V}")]
    pub fn difference(left: Value, right: &HashMap<Value, Value>) -> Value {
        combine(&left, right, difference)
    }

    /// Returns the symmetric difference (elements that are either in `left` or `right` but not both) of two maps or sets.
    ///
    /// This is the same as evaluating the expression `left ~ right`.
    #[function(alias = "~", signature = "<K, V>(%{K: V}, %{K: V}) -> %{K: V}")]
    pub fn symmetric_difference(left: Value, right: &HashMap<Value, Value>) -> Value {
        combine(&left, right, symmetric_difference)
    }

    /// A new map of what `combine` makes of the entries of `left` and `right`,
    /// with the default of `left`.
    fn combine(
        left: &Value,
        right: &HashMap<Value, Value>,
        combine: fn(&Entries, &Entries) -> Entries,
    ) -> Value {
        let (entries, default) = map_parts(left);
        let entries = combine(&entries.borrow(), right);
        Value::Object(Rc::new(Object::map(entries, default.clone())))
    }

    /// Converts the given sequence to set.
    #[function(signature = "<T>(Iterable<T>) -> %{T}")]
    pub fn set(seq: ndc_vm::ValueIter) -> Value {
        use ndc_vm::hash_map::HashMap;

        let entries: HashMap<Value, Value> = match &seq {
            ndc_vm::ValueIter::String(chars) => distinct_chars(&chars.rest()),
            _ => seq.map(|v| (v, Value::unit())).collect(),
        };

        Value::Object(Rc::new(Object::map(entries, None)))
    }
}

/// The set of the characters of `chars`, with a string made only for each
/// distinct one: `"hello"` makes four, not five. It reserves room for every
/// character and inserts them in the order they first appear, as collecting
/// a string's characters does, so the set iterates in the same order.
fn distinct_chars(chars: &str) -> HashMap<Value, Value> {
    let mut seen = HashSet::default();
    let mut entries = HashMap::default();
    entries.reserve(chars.chars().count());
    for ch in chars.chars() {
        if seen.insert(ch) {
            entries.insert(Value::string(ch.to_string()), Value::unit());
        }
    }
    entries
}

fn union<K, V>(left: &HashMap<K, V>, right: &HashMap<K, V>) -> HashMap<K, V>
where
    K: Clone + Hash + Eq,
    V: Clone,
{
    left.iter()
        .chain(right.iter())
        .map(|(key, value)| (key.to_owned(), value.to_owned()))
        .collect()
}

fn intersection<K, V>(left: &HashMap<K, V>, right: &HashMap<K, V>) -> HashMap<K, V>
where
    K: Clone + Hash + Eq,
    V: Clone,
{
    left.iter()
        .filter_map(|(key, value)| {
            if right.contains_key(key) {
                Some((key.clone(), value.clone()))
            } else {
                None
            }
        })
        .collect()
}

fn difference<K, V>(left: &HashMap<K, V>, right: &HashMap<K, V>) -> HashMap<K, V>
where
    K: Clone + Hash + Eq,
    V: Clone,
{
    left.iter()
        .filter(|(key, _)| !right.contains_key(key))
        .map(|(key, value)| (key.clone(), value.clone()))
        .collect()
}

fn symmetric_difference<K, V>(left: &HashMap<K, V>, right: &HashMap<K, V>) -> HashMap<K, V>
where
    K: Clone + Hash + Eq,
    V: Clone,
{
    left.iter()
        .chain(right.iter())
        .filter_map(|(key, value)| {
            if !right.contains_key(key) || !left.contains_key(key) {
                Some((key.clone(), value.clone()))
            } else {
                None
            }
        })
        .collect()
}
