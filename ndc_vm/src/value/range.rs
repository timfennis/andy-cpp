use std::fmt;
use std::hash::{Hash, Hasher};

/// A range of `Int`s with an end: `start..end` or `start..=end`, which
/// counts up by one, or one that `step_by` and `reversed` made from such a
/// range: `(0..10).step_by(3)` gives 0, 3, 6 and 9, and `reversed(0..4)`
/// gives 3, 2, 1 and 0. It's a value: iterating over it, slicing with it or
/// asking what's in it never changes it.
///
/// Two ranges are equal when they give the same `Int`s in the same order,
/// so `1..=3` is `1..4`, and every empty range is every other one.
#[derive(Clone, Copy, Debug)]
pub struct Range {
    start: i64,
    end: i64,
    inclusive: bool,
    /// How far apart its `Int`s are, at least 1. Counting up, they start at
    /// `start`, and counting down at the highest `Int` from `start` to
    /// `end`, so `step_by` keeps both ends: `(0..10).step_by(3)` gives 0,
    /// 3, 6 and 9.
    step: u64,
    /// Whether it counts down.
    descending: bool,
    /// Whether `start` and `end` are the ends the code wrote, which `[]`
    /// counts from the end of what it slices when they're negative.
    /// Reversing a range with a step of more than 1 moves the end it then
    /// counts from to the last `Int` it reached: `reversed((0..10).step_by(3))`
    /// counts down from 9.
    written: bool,
}

/// How to count through a range: from its first `Int` to its last, adding
/// `delta` to get from one to the next, which lands on the last exactly.
/// Adding may wrap around, as a step can be more than `i64::MAX`, and it
/// still adds the step.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Walk {
    pub first: i64,
    pub last: i64,
    pub delta: i64,
}

impl Range {
    pub fn new(start: i64, end: i64, inclusive: bool) -> Self {
        Self {
            start,
            end,
            inclusive,
            step: 1,
            descending: false,
            written: true,
        }
    }

    pub fn start(&self) -> i64 {
        self.start
    }

    pub fn end(&self) -> i64 {
        self.end
    }

    pub fn inclusive(&self) -> bool {
        self.inclusive
    }

    pub fn step(&self) -> u64 {
        self.step
    }

    /// Whether it counts up by one, as `a..b` and `a..=b` do.
    pub fn is_plain(&self) -> bool {
        self.step == 1 && !self.descending
    }

    /// Whether it can slice a list or string: it counts up, from the ends
    /// the code wrote. A reversed range can't; reversing the slice does
    /// that.
    pub fn slices(&self) -> bool {
        !self.descending && self.written
    }

    /// The `Int`s from `start` to `end`, before the step: their lowest and
    /// highest, or `None` if there are none.
    fn span_ends(&self) -> Option<(i64, i64)> {
        let highest = if self.inclusive {
            self.end
        } else {
            self.end.checked_sub(1)?
        };
        (self.start <= highest).then_some((self.start, highest))
    }

    /// The lowest and the highest `Int` of the range, or `None` if it has
    /// none: `Some((1, 3))` for `1..4`, for `reversed(1..4)`, and for
    /// `(1..5).step_by(2)`.
    pub fn bounds(&self) -> Option<(i64, i64)> {
        let (lowest, highest) = self.span_ends()?;
        if self.step == 1 {
            return Some((lowest, highest));
        }
        // How far the last `Int` it reaches is from the one it starts at.
        let reach = (steps_between(lowest, highest, self.step) * self.step) as i64;
        Some(if self.descending {
            (highest.wrapping_sub(reach), highest)
        } else {
            (lowest, lowest.wrapping_add(reach))
        })
    }

    /// How many `Int`s the range gives. `i64::MIN..=i64::MAX` gives 2^64,
    /// one more than a `u64` holds, so this is a `u128`.
    pub fn len(&self) -> u128 {
        self.span_ends().map_or(0, |(lowest, highest)| {
            u128::from(steps_between(lowest, highest, self.step)) + 1
        })
    }

    pub fn is_empty(&self) -> bool {
        self.span_ends().is_none()
    }

    pub fn contains(&self, n: i64) -> bool {
        self.bounds().is_some_and(|(lowest, highest)| {
            lowest <= n && n <= highest && span(lowest, n).is_multiple_of(u128::from(self.step))
        })
    }

    /// How to count through the range, or `None` if it has no `Int`s.
    pub fn walk(&self) -> Option<Walk> {
        let (lowest, highest) = self.bounds()?;
        let step = self.step as i64;
        Some(if self.descending {
            Walk {
                first: highest,
                last: lowest,
                delta: step.wrapping_neg(),
            }
        } else {
            Walk {
                first: lowest,
                last: highest,
                delta: step,
            }
        })
    }

    /// Its `Int`s, in order.
    pub fn ints(&self) -> Ints {
        Ints::new(self.walk(), self.step, self.descending)
    }

    /// Every `step`th `Int` of the range, from its first: `(0..10).step_by(3)`
    /// gives 0, 3, 6 and 9. `step` is at least 1.
    pub fn step_by(&self, step: u64) -> Self {
        assert!(step > 0, "internal error: a range's step is at least 1");
        let combined = u128::from(self.step) * u128::from(step);
        // It counts from the same `Int`, so its ends stay. A step more than
        // a `u64` holds is more than the span of any range, and so is
        // `u64::MAX`, but for `i64::MIN..=i64::MAX`: both leave only the
        // first `Int`.
        match (u64::try_from(combined), self.span_ends()) {
            (Ok(step), _) => Self { step, ..*self },
            (Err(_), Some((i64::MIN, i64::MAX))) => {
                let first = if self.descending { i64::MAX } else { i64::MIN };
                Self {
                    written: self.written && !self.descending,
                    ..Self::new(first, first, true)
                }
            }
            (Err(_), _) => Self {
                step: u64::MAX,
                ..*self
            },
        }
    }

    /// The same `Int`s in the opposite order: `reversed(0..4)` gives 3, 2, 1
    /// and 0.
    pub fn reversed(&self) -> Self {
        let flipped = Self {
            descending: !self.descending,
            ..*self
        };
        match self.bounds() {
            // It starts counting from where this one stops.
            Some((lowest, highest)) if self.step > 1 => Self {
                start: lowest,
                end: highest,
                inclusive: true,
                written: false,
                ..flipped
            },
            _ => flipped,
        }
    }

    /// The step and direction, which only tell ranges apart when they have
    /// more than one `Int`.
    fn order(&self) -> Option<(u64, bool)> {
        match self.bounds() {
            Some((lowest, highest)) if lowest < highest => Some((self.step, self.descending)),
            _ => None,
        }
    }
}

impl PartialEq for Range {
    fn eq(&self, other: &Self) -> bool {
        self.bounds() == other.bounds() && self.order() == other.order()
    }
}

impl Eq for Range {}

impl Hash for Range {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.bounds().hash(state);
        self.order().hash(state);
    }
}

/// Written as the code that makes it: `0..10`, `(0..10).step_by(3)` or
/// `reversed(0..10)`.
impl fmt::Display for Range {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.descending {
            // Counting up from its lowest `Int` gives the same ones.
            let ascending = match self.bounds() {
                Some((lowest, highest)) if self.step > 1 => Self {
                    start: lowest,
                    end: highest,
                    inclusive: true,
                    ..*self
                },
                _ => *self,
            };
            return write!(
                f,
                "reversed({})",
                Self {
                    descending: false,
                    ..ascending
                }
            );
        }
        let operator = if self.inclusive { "..=" } else { ".." };
        let range = format!("{}{operator}{}", self.start, self.end);
        if self.step == 1 {
            write!(f, "{range}")
        } else {
            write!(f, "({range}).step_by({})", self.step)
        }
    }
}

/// A range without an end: `start..`, the `Int`s from `start` up to the
/// largest, or every `step`th of them, which `step_by` makes:
/// `(0..).step_by(5)` gives 0, 5, 10 and so on.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct RangeFrom {
    start: i64,
    /// At least 1.
    step: u64,
}

impl RangeFrom {
    pub fn new(start: i64) -> Self {
        Self { start, step: 1 }
    }

    pub fn start(&self) -> i64 {
        self.start
    }

    /// Whether it counts up by one, as `a..` does, which makes it a slice
    /// when it indexes a list or string.
    pub fn is_plain(&self) -> bool {
        self.step == 1
    }

    pub fn step(&self) -> u64 {
        self.step
    }

    pub fn contains(&self, n: i64) -> bool {
        self.start <= n && span(self.start, n).is_multiple_of(u128::from(self.step))
    }

    /// How to count through it, up to the largest `Int` it reaches.
    pub fn walk(&self) -> Walk {
        let span = i64::MAX.wrapping_sub(self.start) as u64;
        let reach = if self.step == 1 {
            span
        } else {
            span / self.step * self.step
        };
        Walk {
            first: self.start,
            last: self.start.wrapping_add(reach as i64),
            delta: self.step as i64,
        }
    }

    /// Its `Int`s, in order.
    pub fn ints(&self) -> Ints {
        Ints::new(Some(self.walk()), self.step, false)
    }

    /// Every `step`th `Int` of it, from its first, or `None` if that step
    /// is more than a `u64` holds. `step` is at least 1.
    pub fn step_by(&self, step: u64) -> Option<Self> {
        assert!(step > 0, "internal error: a range's step is at least 1");
        Some(Self {
            start: self.start,
            step: self.step.checked_mul(step)?,
        })
    }
}

impl fmt::Display for RangeFrom {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.step == 1 {
            write!(f, "{}..", self.start)
        } else {
            write!(f, "({}..).step_by({})", self.start, self.step)
        }
    }
}

/// The `Int`s of a [`Range`] or [`RangeFrom`], in order.
#[derive(Clone, Debug)]
pub struct Ints {
    next: Option<i64>,
    last: i64,
    delta: i64,
    step: u64,
    descending: bool,
}

impl Ints {
    fn new(walk: Option<Walk>, step: u64, descending: bool) -> Self {
        let (next, last, delta) = match walk {
            Some(walk) => (Some(walk.first), walk.last, walk.delta),
            None => (None, 0, 1),
        };
        Self {
            next,
            last,
            delta,
            step,
            descending,
        }
    }
}

impl Iterator for Ints {
    type Item = i64;

    #[inline]
    fn next(&mut self) -> Option<i64> {
        let next = self.next?;
        self.next = (next != self.last).then(|| next.wrapping_add(self.delta));
        Some(next)
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        let Some(next) = self.next else {
            return (0, Some(0));
        };
        let (lowest, highest) = if self.descending {
            (self.last, next)
        } else {
            (next, self.last)
        };
        let after = steps_between(lowest, highest, self.step);
        let after = usize::try_from(after).unwrap_or(usize::MAX);
        (after.saturating_add(1), after.checked_add(1))
    }
}

/// How many steps of `step` fit between `lowest` and `highest`, which isn't
/// below it.
fn steps_between(lowest: i64, highest: i64, step: u64) -> u64 {
    // At most the span from `i64::MIN` to `i64::MAX`, which is `u64::MAX`.
    let span = highest.wrapping_sub(lowest) as u64;
    if step == 1 { span } else { span / step }
}

/// How far `highest` is above `lowest`, which it isn't below.
fn span(lowest: i64, highest: i64) -> u128 {
    (i128::from(highest) - i128::from(lowest)) as u128
}

#[cfg(test)]
mod tests {
    use super::{Range, RangeFrom};

    fn ints(range: Range) -> Vec<i64> {
        range.ints().collect()
    }

    #[test]
    fn ranges_that_give_the_same_ints_are_equal() {
        assert_eq!(Range::new(1, 3, true), Range::new(1, 4, false));
        assert_eq!(Range::new(5, 3, false), Range::new(0, 0, false));
        assert_eq!(Range::new(2, 2, false), Range::new(9, 1, true));
        assert_ne!(Range::new(1, 3, false), Range::new(1, 3, true));
        assert_eq!(
            Range::new(0, 20, false).step_by(2).step_by(3),
            Range::new(0, 20, false).step_by(6)
        );
        assert_eq!(
            Range::new(0, 10, false).step_by(3),
            Range::new(0, 9, true).step_by(3)
        );
        assert_ne!(Range::new(0, 4, false), Range::new(0, 4, false).reversed());
        assert_eq!(Range::new(5, 5, true), Range::new(5, 5, true).reversed());
        assert_eq!(Range::new(0, 3, false).step_by(5), Range::new(0, 0, true));
        assert_eq!(
            Range::new(0, 11, false).step_by(3).reversed().reversed(),
            Range::new(0, 11, false).step_by(3)
        );
    }

    #[test]
    fn the_largest_ranges_have_a_length() {
        assert_eq!(Range::new(i64::MIN, i64::MAX, true).len(), 1 << 64);
        assert_eq!(Range::new(i64::MIN, i64::MIN, false).len(), 0);
        assert_eq!(Range::new(i64::MAX, i64::MAX, true).len(), 1);
        assert!(Range::new(i64::MAX, i64::MAX, true).contains(i64::MAX));
    }

    #[test]
    fn a_step_skips_ints_from_the_first() {
        let range = Range::new(0, 11, false);
        assert_eq!(ints(range.step_by(3)), [0, 3, 6, 9]);
        assert_eq!(ints(range.step_by(3).reversed()), [9, 6, 3, 0]);
        assert_eq!(ints(range.reversed().step_by(3)), [10, 7, 4, 1]);
        assert_eq!(ints(range.reversed().step_by(3).reversed()), [1, 4, 7, 10]);
        assert_eq!(ints(range.step_by(3).reversed().step_by(2)), [9, 3]);
        assert_eq!(range.step_by(3).len(), 4);
        assert!(range.step_by(3).contains(6));
        assert!(!range.step_by(3).contains(7));
        assert!(!range.step_by(3).contains(12));
    }

    #[test]
    fn a_step_too_large_for_the_range_leaves_its_first_int() {
        let range = Range::new(i64::MIN, i64::MAX, true);
        assert_eq!(ints(range.step_by(u64::MAX)), [i64::MIN, i64::MAX]);
        assert_eq!(ints(range.step_by(u64::MAX).step_by(2)), [i64::MIN]);
        assert_eq!(
            ints(range.reversed().step_by(u64::MAX).step_by(2)),
            [i64::MAX]
        );
        assert_eq!(ints(range.step_by(1 << 63)), [i64::MIN, 0]);
        let short = Range::new(-1, 2, false).step_by(1 << 62).step_by(8);
        assert_eq!(ints(short), [-1]);
        assert_eq!((short.start(), short.end()), (-1, 2));
        assert_eq!(ints(range.step_by(1 << 63).reversed()), [0, i64::MIN]);
    }

    #[test]
    fn a_range_is_written_as_the_code_that_makes_it() {
        let range = Range::new(0, 11, false);
        assert_eq!(range.to_string(), "0..11");
        assert_eq!(range.step_by(3).to_string(), "(0..11).step_by(3)");
        assert_eq!(
            range.step_by(3).reversed().to_string(),
            "reversed((0..=9).step_by(3))"
        );
        assert_eq!(range.reversed().to_string(), "reversed(0..11)");
        assert_eq!(
            range.reversed().step_by(3).to_string(),
            "reversed((1..=10).step_by(3))"
        );
        assert_eq!(RangeFrom::new(2).to_string(), "2..");
        assert_eq!(
            RangeFrom::new(2).step_by(5).unwrap().to_string(),
            "(2..).step_by(5)"
        );
    }

    #[test]
    fn only_a_range_that_counts_up_from_its_written_ends_slices() {
        let range = Range::new(0, -1, false);
        assert!(range.slices());
        assert!(range.step_by(2).slices());
        assert!(!range.reversed().slices());
        assert!(range.reversed().reversed().slices());
        assert!(
            !Range::new(0, 11, false)
                .step_by(3)
                .reversed()
                .reversed()
                .slices()
        );
        assert_eq!(range.step_by(2).start(), 0);
        assert_eq!(range.step_by(2).end(), -1);
    }

    #[test]
    fn a_range_without_an_end_counts_to_the_largest_int() {
        let range = RangeFrom::new(i64::MAX - 4).step_by(2).unwrap();
        assert_eq!(
            range.ints().collect::<Vec<_>>(),
            [i64::MAX - 4, i64::MAX - 2, i64::MAX]
        );
        assert!(range.contains(i64::MAX - 2));
        assert!(!range.contains(i64::MAX - 1));
        assert_eq!(RangeFrom::new(0).step_by(1 << 63).unwrap().step_by(2), None);
    }
}
