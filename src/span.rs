#![allow(dead_code)] // work in progress
use std::cmp::Ordering;

/// Range spans.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) struct Span<T: Ord> {
    /// Span start, inclusive.
    start: T,

    /// Span end, exclusive if specified, otherwise the range is open.
    end: EndBound<T>,
}

impl<T: Ord> Span<T> {
    pub(crate) fn new(start: T, end: T) -> Self {
        assert!(end >= start);
        Span {
            start,
            end: EndBound::Closed(end),
        }
    }

    pub(crate) fn open(start: T) -> Self {
        Span {
            start,
            end: EndBound::Open,
        }
    }

    /// Return the bound start.
    #[inline]
    pub(crate) fn start(&self) -> &T {
        &self.start
    }

    /// Return the bound end.
    #[inline]
    pub(crate) fn end(&self) -> Option<&T> {
        self.end.as_optional_ref()
    }

    #[inline]
    pub(crate) fn is_open(&self) -> bool {
        self.end.is_open()
    }

    #[inline]
    pub(crate) fn is_empty(&self) -> bool {
        !self.end.comes_after(&self.start)
    }

    #[inline]
    pub(crate) fn contains(&self, position: &T) -> bool {
        self.start <= *position && self.end.comes_after(position)
    }
}

impl<T: Ord + std::fmt::Debug> std::fmt::Debug for Span<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("[")?;
        self.start.fmt(f)?;
        f.write_str(", ")?;
        self.end.fmt(f)?;
        f.write_str(")")
    }
}

/// Possibly open end bounds.
///
/// Open bounds come after any closed bound.
#[derive(Clone, Copy, PartialEq, Eq)]
enum EndBound<T: Ord> {
    Closed(T),
    Open,
}

impl<T: Ord> EndBound<T> {
    /// Return true if this is an open bound.
    #[inline]
    fn is_open(&self) -> bool {
        matches!(self, EndBound::Open)
    }

    /// Return true if this is a closed bound.
    #[inline]
    fn is_closed(&self) -> bool {
        matches!(self, EndBound::Closed(_))
    }

    /// Return an optional reference to this bound.
    #[inline]
    fn as_optional_ref(&self) -> Option<&T> {
        match self {
            EndBound::Open => None,
            EndBound::Closed(end) => Some(end),
        }
    }

    /// Return true if this end comes after `position`.
    ///
    /// An open bound comes after all positions.
    #[inline]
    fn comes_after(&self, position: &T) -> bool {
        match self {
            EndBound::Open => true,
            EndBound::Closed(end) => *position < *end,
        }
    }
}

impl<T: Ord> PartialOrd for EndBound<T> {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl<T: Ord> Ord for EndBound<T> {
    fn cmp(&self, other: &Self) -> Ordering {
        match (self, other) {
            (EndBound::Open, EndBound::Open) => Ordering::Equal,
            (EndBound::Open, EndBound::Closed(_)) => Ordering::Greater,
            (EndBound::Closed(_), EndBound::Open) => Ordering::Less,
            (EndBound::Closed(a), EndBound::Closed(b)) => a.cmp(b),
        }
    }
}

impl<T: Ord + std::fmt::Debug> std::fmt::Debug for EndBound<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            EndBound::Open => f.write_str("..."),
            EndBound::Closed(end) => end.fmt(f),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn span_contains() -> anyhow::Result<()> {
        assert!(!Span::new(1, 3).contains(&0));
        assert!(Span::new(1, 3).contains(&1));
        assert!(Span::new(1, 3).contains(&2));
        assert!(!Span::new(1, 3).contains(&3));

        assert!(!Span::open(2).contains(&1));
        assert!(Span::open(2).contains(&2));
        assert!(Span::open(2).contains(&3));
        assert!(Span::open(2).contains(&4));
        assert!(Span::open(2).contains(&100));

        Ok(())
    }

    #[test]
    fn span_is_empty() {
        assert!(Span::new(2, 2).is_empty());
        assert!(!Span::new(2, 3).is_empty());
        assert!(!Span::open(2).is_empty());
    }

    #[test]
    fn span_debug_format() {
        assert_eq!("[1, 3)", format!("{:?}", Span::new(1, 3)));
        assert_eq!("[1, ...)", format!("{:?}", Span::open(1)));
    }

    #[test]
    fn end_bound_ordering() {
        assert_eq!(
            Ordering::Less,
            EndBound::Closed(1).cmp(&EndBound::Closed(2))
        );
        assert_eq!(Ordering::Less, EndBound::Closed(100).cmp(&EndBound::Open));
        assert_eq!(
            Ordering::Greater,
            EndBound::Open.cmp(&EndBound::Closed(100))
        );
        assert_eq!(Ordering::Equal, EndBound::<i32>::Open.cmp(&EndBound::Open));

        assert!(EndBound::Closed(1) < EndBound::Closed(2));
        assert!(EndBound::Closed(100) < EndBound::Open);
        assert!(EndBound::Open > EndBound::Closed(100));
    }
}
