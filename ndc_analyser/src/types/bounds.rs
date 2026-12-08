use ndc_core::{StaticType, TypeCtor, TypeVar};
use ndc_lexer::Span;
use std::fmt;
use std::rc::Rc;

/// Whether a value of type `typ` is what an integer literal can be: an
/// `Int`, a `Float` or a `Number`, or `Any`, which takes anything, or a
/// failed check's type, which fits everything.
pub(super) fn takes_a_number(typ: &StaticType) -> bool {
    matches!(
        typ,
        StaticType::Named(TypeCtor::Int | TypeCtor::Float | TypeCtor::Number, _)
            | StaticType::Any
            | StaticType::Error
    )
}

/// What a variable may stand for, beyond what unifying says.
#[derive(Debug, Clone)]
pub(super) enum Bound {
    /// It's the type of an integer literal, like `1`: an `Int`, a `Float`
    /// or a `Number`, or `Any`, which takes anything. It's an `Int` unless
    /// something says otherwise. With the literal's type as it was made,
    /// and where the literal is.
    Number(TypeVar, Span),
    /// It's the type of the elements of a literal that holds a value of
    /// this type, like `[1, 2.5]`, so the value has to fit it. With the
    /// literal, as the type of the elements it was made for, and where the
    /// value is.
    Holds(StaticType, TypeVar, Span),
}

impl Bound {
    /// The literal, as the type it was made as, that this bound is from.
    pub(super) fn literal(&self) -> TypeVar {
        match self {
            Self::Number(literal, _) | Self::Holds(_, literal, _) => *literal,
        }
    }
}

/// The bounds of a set of variables unified with each other, in the order
/// they were added. Two sets' bounds join without copying either, as
/// unifying the elements of `[(1, "a"), (2, "b"), …]` joins thousands, and
/// a snapshot keeps the old ones by sharing them.
#[derive(Clone, Default)]
pub(super) struct Bounds(Option<Rc<Node>>);

struct Node {
    summary: Summary,
    parts: Parts,
}

enum Parts {
    Leaf(Vec<Bound>),
    Joined(Bounds, Bounds),
}

/// What all the bounds in a [`Bounds`] say together, kept up to date as
/// bounds join, so the questions it answers don't look at each bound.
#[derive(Debug, Clone, PartialEq)]
pub(super) struct Summary {
    pub(super) len: usize,
    /// Whether one is a [`Bound::Number`].
    pub(super) numbers: bool,
    /// Whether one is a [`Bound::Holds`].
    pub(super) holds: bool,
    /// What the [`Bound::Holds`] hold.
    pub(super) held: Held,
    /// The literals the bounds are from.
    pub(super) literals: Literals,
    /// Whether one holds a value whose type is a variable as written, the
    /// only kind that can turn out to hold the type it's a bound of.
    pub(super) holds_variables: bool,
}

/// What the [`Bound::Holds`] of some [`Bounds`] hold.
#[derive(Debug, Clone, PartialEq)]
pub(super) enum Held {
    /// Nothing but values that never arrive, which say nothing.
    Nothing,
    /// Values of this one type, which has no variables in it.
    One(StaticType),
    /// Values of different types, or of a type with variables in it, which
    /// can still turn out to be any type.
    Open,
}

/// The literals some [`Bounds`] are from.
#[derive(Debug, Clone, PartialEq)]
pub(super) enum Literals {
    None,
    One(TypeVar),
    Several,
}

impl Summary {
    const EMPTY: Self = Self {
        len: 0,
        numbers: false,
        holds: false,
        held: Held::Nothing,
        literals: Literals::None,
        holds_variables: false,
    };

    fn of(bound: &Bound) -> Self {
        let literals = Literals::One(bound.literal());
        match bound {
            Bound::Number(..) => Self {
                len: 1,
                numbers: true,
                literals,
                ..Self::EMPTY
            },
            Bound::Holds(held, _, _) => Self {
                len: 1,
                holds: true,
                held: match held {
                    StaticType::Never => Held::Nothing,
                    held if held.has_vars() => Held::Open,
                    held => Held::One(held.clone()),
                },
                literals,
                holds_variables: matches!(held, StaticType::Var(_)),
                ..Self::EMPTY
            },
        }
    }

    fn join(&self, other: &Self) -> Self {
        Self {
            len: self.len + other.len,
            numbers: self.numbers || other.numbers,
            holds: self.holds || other.holds,
            held: match (&self.held, &other.held) {
                (Held::Nothing, held) | (held, Held::Nothing) => held.clone(),
                (Held::One(a), Held::One(b)) if a == b => Held::One(a.clone()),
                _ => Held::Open,
            },
            literals: match (&self.literals, &other.literals) {
                (Literals::None, literals) | (literals, Literals::None) => literals.clone(),
                (Literals::One(a), Literals::One(b)) if a == b => Literals::One(*a),
                _ => Literals::Several,
            },
            holds_variables: self.holds_variables || other.holds_variables,
        }
    }
}

impl Bounds {
    pub(super) fn new(bounds: Vec<Bound>) -> Self {
        if bounds.is_empty() {
            return Self::default();
        }
        let summary = bounds
            .iter()
            .map(Summary::of)
            .reduce(|a, b| a.join(&b))
            .expect("there are bounds");
        Self(Some(Rc::new(Node {
            summary,
            parts: Parts::Leaf(bounds),
        })))
    }

    /// These bounds followed by `other`'s.
    pub(super) fn then(&self, other: &Self) -> Self {
        match (&self.0, &other.0) {
            (None, _) => other.clone(),
            (_, None) => self.clone(),
            (Some(a), Some(b)) => Self(Some(Rc::new(Node {
                summary: a.summary.join(&b.summary),
                parts: Parts::Joined(self.clone(), other.clone()),
            }))),
        }
    }

    pub(super) fn summary(&self) -> &Summary {
        self.0
            .as_ref()
            .map_or(&Summary::EMPTY, |node| &node.summary)
    }

    pub(super) fn is_empty(&self) -> bool {
        self.0.is_none()
    }

    pub(super) fn iter(&self) -> impl Iterator<Item = &Bound> {
        let mut todo = vec![self];
        let mut leaf: std::slice::Iter<'_, Bound> = [].iter();
        std::iter::from_fn(move || {
            loop {
                if let Some(bound) = leaf.next() {
                    return Some(bound);
                }
                let node = todo.pop()?.0.as_ref();
                match node.map(|node| &node.parts) {
                    None => {}
                    Some(Parts::Leaf(bounds)) => leaf = bounds.iter(),
                    Some(Parts::Joined(first, second)) => {
                        todo.push(second);
                        todo.push(first);
                    }
                }
            }
        })
    }
}

impl fmt::Debug for Bounds {
    /// Lists the bounds, as deriving it would show the nesting of the joins,
    /// which can be as deep as there were joins.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_list().entries(self.iter()).finish()
    }
}

impl Drop for Node {
    /// Drops the parts one at a time, as bounds joined one after another
    /// nest as deep as there were joins.
    fn drop(&mut self) {
        let Parts::Joined(first, second) = &mut self.parts else {
            return;
        };
        let mut todo = vec![std::mem::take(first), std::mem::take(second)];
        while let Some(bounds) = todo.pop() {
            if let Some(node) = bounds.0
                && let Ok(mut node) = Rc::try_unwrap(node)
                && let Parts::Joined(first, second) = &mut node.parts
            {
                todo.push(std::mem::take(first));
                todo.push(std::mem::take(second));
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{Bound, Bounds, Held, Literals};
    use ndc_core::{StaticType, TypeVar};
    use ndc_lexer::Span;

    fn holds(typ: StaticType, literal: u32) -> Bound {
        Bound::Holds(typ, TypeVar(literal), Span::synthetic())
    }

    fn number(literal: u32) -> Bound {
        Bound::Number(TypeVar(literal), Span::synthetic())
    }

    fn sample() -> Vec<Bound> {
        vec![
            number(0),
            holds(StaticType::int(), 1),
            holds(StaticType::Never, 1),
            holds(StaticType::Var(TypeVar(7)), 2),
            holds(StaticType::string(), 3),
        ]
    }

    #[test]
    fn joined_bounds_keep_their_order() {
        let all = sample();
        for split in 0..=all.len() {
            let joined =
                Bounds::new(all[..split].to_vec()).then(&Bounds::new(all[split..].to_vec()));
            let literals = joined.iter().map(Bound::literal).collect::<Vec<_>>();
            assert_eq!(literals, all.iter().map(Bound::literal).collect::<Vec<_>>());
        }
    }

    #[test]
    fn a_summary_is_what_its_bounds_say_together() {
        let all = sample();
        let whole = Bounds::new(all.clone());
        for split in 0..=all.len() {
            let joined =
                Bounds::new(all[..split].to_vec()).then(&Bounds::new(all[split..].to_vec()));
            assert_eq!(joined.summary(), whole.summary(), "split at {split}");
        }
        let summary = whole.summary();
        assert_eq!(summary.len, all.len());
        assert!(summary.numbers && summary.holds && summary.holds_variables);
        assert_eq!(summary.held, Held::Open);
        assert_eq!(summary.literals, Literals::Several);
    }

    #[test]
    fn values_of_one_known_type_are_held_as_that_type() {
        let one = Bounds::new(vec![
            holds(StaticType::int(), 0),
            holds(StaticType::Never, 0),
        ])
        .then(&Bounds::new(vec![holds(StaticType::int(), 0)]));
        assert_eq!(one.summary().held, Held::One(StaticType::int()));
        assert_eq!(one.summary().literals, Literals::One(TypeVar(0)));
        assert!(!one.summary().holds_variables);
        let two = one.then(&Bounds::new(vec![holds(StaticType::string(), 1)]));
        assert_eq!(two.summary().held, Held::Open);
        let unknown = Bounds::new(vec![holds(
            StaticType::list(StaticType::Var(TypeVar(3))),
            0,
        )]);
        assert_eq!(unknown.summary().held, Held::Open);
        assert!(!unknown.summary().holds_variables);
    }

    #[test]
    fn deeply_joined_bounds_drop_and_print_without_recursing() {
        let mut bounds = Bounds::default();
        for literal in 0..100_000 {
            bounds = bounds.then(&Bounds::new(vec![number(literal)]));
        }
        assert_eq!(bounds.summary().len, 100_000);
        assert_eq!(bounds.iter().count(), 100_000);
        assert!(format!("{bounds:?}").starts_with("[Number("));
        drop(bounds);
    }
}
