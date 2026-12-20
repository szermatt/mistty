use std::cmp::{Ordering, max, min};
use std::collections::BTreeMap;
use std::ops::Bound;

/// Range spans.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) struct Span<T: Ord> {
    /// Span start, inclusive.
    start: T,

    /// Span end, exclusive if specified, otherwise the range is open.
    end: EndBound<T>,
}

impl<T: Ord> Span<T> {
    pub(crate) fn closed(start: T, end: T) -> Self {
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

    pub(crate) fn new(start: T, end: Option<T>) -> Self {
        Span {
            start,
            end: end.map(|c| EndBound::Closed(c)).unwrap_or(EndBound::Open),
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
    pub(crate) fn is_empty(&self) -> bool {
        !self.end.comes_after(&self.start)
    }

    /// Apply the given transformation to span start and optionally
    /// end and return a new instance with the result.
    #[inline]
    pub(crate) fn map<T2: Ord>(&self, transform: impl Fn(&T) -> T2 + Clone) -> Span<T2> {
        Span {
            start: transform(&self.start),
            end: self.end.map(transform),
        }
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

    /// Transform the end value, if there is one and return a new
    /// instance with the result..
    #[inline]
    fn map<T2: Ord>(&self, transform: impl FnOnce(&T) -> T2) -> EndBound<T2> {
        match self {
            EndBound::Open => EndBound::Open,
            EndBound::Closed(end) => EndBound::Closed(transform(end)),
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

/// Associate spans with values.
///
/// Spans may overlap. Multiple values may be associated with a given
/// span.
pub(crate) struct SpanTree<T: Ord, V> {
    /// A two-level tree.
    ///
    /// The first level tracks range ends, the second-level tree
    /// tracks range starts.
    ///
    /// WARNING: when removing entries, clean up the vector and
    /// second-level trees, so there are no empty vector or empty
    /// second-level trees.
    tree: BTreeMap<EndBound<T>, BTreeMap<T, Vec<V>>>,
}

impl<T: Ord, V> SpanTree<T, V> {
    pub(crate) fn new() -> Self {
        SpanTree {
            tree: BTreeMap::new(),
        }
    }

    /// Insert a value associated with a span.
    pub(crate) fn insert(&mut self, span: Span<T>, value: V) {
        let start_tree = self.tree.entry(span.end).or_default();
        start_tree.entry(span.start).or_default().push(value);
    }

    /// Return values whose range overlaps with `span`, together with
    /// their span, in arbitrary order.
    ///
    /// The returned values are associated with a span trimmed to fit
    /// within `span`.
    pub(crate) fn range<'a>(
        &'a self,
        span: &Span<T>,
    ) -> impl Iterator<Item = (Span<T>, &'a V)> + use<'a, T, V>
    where
        T: Clone,
    {
        let query_start = span.start.clone();
        let query_end = span.end.clone();
        (!span.is_empty())
            .then(|| {
                let min_end = EndBound::Closed(query_start.clone());
                self.tree
                    .range((Bound::Excluded(min_end), Bound::Unbounded))
            })
            .into_iter()
            .flatten()
            .flat_map(move |(end, start_tree)| {
                let trimmed_end = min(end, &query_end).clone();
                let starts = match &trimmed_end {
                    EndBound::Closed(end) => {
                        start_tree.range((Bound::Unbounded, Bound::Excluded(end)))
                    }
                    EndBound::Open => start_tree.range(..),
                };
                let query_start = query_start.clone();
                starts.flat_map(move |(start, values)| {
                    let trimmed_span = Span {
                        start: max(start, &query_start).clone(),
                        end: trimmed_end.clone(),
                    };
                    values
                        .iter()
                        .map(move |value| (trimmed_span.clone(), value))
                })
            })
    }
}

impl<K: Ord + Clone, V: PartialEq> SpanTree<K, V> {
    /// Return the first span with value `goal`.
    pub(crate) fn find_by_value(&self, target: &V) -> Option<Span<K>> {
        for (end, secondary) in self.tree.iter() {
            for (start, values) in secondary.iter() {
                if values.contains(target) {
                    return Some(Span {
                        start: (*start).clone(),
                        end: (*end).clone(),
                    });
                }
            }
        }

        None
    }
}

impl<K: Ord, V: PartialEq> SpanTree<K, V> {
    /// Return true if there is a span with value `goal`.
    pub(crate) fn contains_value(&self, target: &V) -> bool {
        for (_, secondary) in self.tree.iter() {
            for (_, values) in secondary.iter() {
                if values.contains(target) {
                    return true;
                }
            }
        }

        false
    }

    pub(crate) fn remove(&mut self, span: &Span<K>, target: &V) {
        if let Some(secondary) = self.tree.get_mut(&span.end) {
            if let Some(values) = secondary.get_mut(&span.start) {
                values.retain(|v| v != target);
                if values.is_empty()
                    && secondary.remove(&span.start).is_some()
                    && secondary.is_empty()
                {
                    self.tree.remove(&span.end);
                }
            }
        }
    }
}

impl<T: Ord, U> FromIterator<(Span<T>, U)> for SpanTree<T, U> {
    fn from_iter<I: IntoIterator<Item = (Span<T>, U)>>(iter: I) -> Self {
        let mut tree = SpanTree::new();
        for (span, value) in iter.into_iter() {
            tree.insert(span, value);
        }

        tree
    }
}

/// A datastructure that helps translate span of one type to another.
///
/// Spans must be added to the translator first, then the mapping for
/// all points must be provided using `provided_mapping`. The
/// `SpanTranslator` will remember the relevant mapping and
/// `translate` will use them to translate the spans it can.
pub(crate) struct SpanTranslator<F: Ord + Clone, T: Ord + Clone, V> {
    entries: Vec<(Span<F>, V)>,
    points: BTreeMap<F, Option<T>>,
}

impl<F: Ord + Clone, T: Ord + Clone, V> SpanTranslator<F, T, V> {
    /// Create a new translator.
    pub(crate) fn new() -> Self {
        Self {
            entries: Vec::new(),
            points: BTreeMap::new(),
        }
    }

    /// Add a new span to value mapping to translate.
    ///
    /// A span must be added before providing mapping to its start and
    /// end point, or it won't translated.
    pub(crate) fn add(&mut self, span: Span<F>, value: V) {
        self.points.insert(span.start().clone(), None);
        if let Some(end) = span.end() {
            self.points.insert(end.clone(), None);
        }

        self.entries.push((span, value));
    }

    /// Provide mapping from the source positions to destination positions.
    pub(crate) fn provide_mapping(&mut self, from: &F, to: &T) {
        if let Some(value) = self.points.get_mut(from) {
            let _ = value.insert(to.clone());
        }
    }

    /// Translate spans that can be translated.
    ///
    /// Returns the spans that could be translated as well as those
    /// that couldn't.
    pub(crate) fn translate(self) -> (Vec<(Span<T>, V)>, Vec<(Span<F>, V)>) {
        let mut translated = vec![];
        let mut untranslated = vec![];
        for (span, value) in self.entries {
            if let Some(Some(start)) = self.points.get(span.start()) {
                if let Some(end) = span.end() {
                    if let Some(Some(end)) = self.points.get(end) {
                        translated.push((Span::closed(start.clone(), end.clone()), value));
                        continue;
                    }
                } else {
                    translated.push((Span::open(start.clone()), value));
                    continue;
                }
            }
            untranslated.push((span, value));
        }

        (translated, untranslated)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Compare expected spans against an iterator, ignoring order.
    fn assert_spans_eq<T: Ord + std::fmt::Debug, V: Ord + std::fmt::Debug>(
        mut expected: Vec<(Span<T>, V)>,
        actual: impl Iterator<Item = (Span<T>, V)>,
    ) {
        let mut actual: Vec<_> = actual.collect();
        let cmp = |(s1, v1): &(Span<T>, V), (s2, v2): &(Span<T>, V)| {
            s1.start
                .cmp(&s2.start)
                .then_with(|| s1.end.cmp(&s2.end))
                .then_with(|| v1.cmp(v2))
        };
        expected.sort_by(cmp);
        actual.sort_by(cmp);
        assert_eq!(expected, actual);
    }

    #[test]
    fn span_is_empty() {
        assert!(Span::closed(2, 2).is_empty());
        assert!(!Span::closed(2, 3).is_empty());
        assert!(!Span::open(2).is_empty());
    }

    #[test]
    fn span_debug_format() {
        assert_eq!("[1, 3)", format!("{:?}", Span::closed(1, 3)));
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

    #[test]
    fn range_empty_tree() {
        let tree: SpanTree<i32, &str> = SpanTree::new();

        let actual: Vec<_> = tree.range(&Span::closed(1, 5)).collect();

        assert_eq!(Vec::<(Span<i32>, &&str)>::new(), actual);
    }

    #[test]
    fn range_empty_query_span() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 10), "a");
        tree.insert(Span::open(1), "b");

        let actual: Vec<_> = tree.range(&Span::closed(5, 5)).collect();

        assert_eq!(Vec::<(Span<i32>, &&str)>::new(), actual);
    }

    #[test]
    fn range_excludes_non_overlapping_and_adjacent() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 3), "before");
        tree.insert(Span::closed(3, 5), "adjacent_before");
        tree.insert(Span::closed(10, 12), "adjacent_after");
        tree.insert(Span::closed(12, 15), "after");
        tree.insert(Span::open(10), "open_at_end");

        let actual: Vec<_> = tree.range(&Span::closed(5, 10)).collect();

        assert_eq!(Vec::<(Span<i32>, &&str)>::new(), actual);
    }

    #[test]
    fn range_excludes_empty_stored_span() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(7, 7), "empty");

        let actual: Vec<_> = tree.range(&Span::closed(5, 10)).collect();

        assert_eq!(Vec::<(Span<i32>, &&str)>::new(), actual);
    }

    #[test]
    fn range_includes_contained_spans_untrimmed() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(5, 10), "exact");
        tree.insert(Span::closed(6, 8), "inside");

        assert_spans_eq(
            vec![
                (Span::closed(5, 10), &"exact"),
                (Span::closed(6, 8), &"inside"),
            ],
            tree.range(&Span::closed(5, 10)),
        );
    }

    #[test]
    fn range_trims_span_overlapping_start() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 7), "a");

        let actual: Vec<_> = tree.range(&Span::closed(5, 10)).collect();

        assert_eq!(vec![(Span::closed(5, 7), &"a")], actual);
    }

    #[test]
    fn range_trims_span_overlapping_end() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(7, 15), "a");

        let actual: Vec<_> = tree.range(&Span::closed(5, 10)).collect();

        assert_eq!(vec![(Span::closed(7, 10), &"a")], actual);
    }

    #[test]
    fn range_trims_span_covering_query() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 15), "a");

        let actual: Vec<_> = tree.range(&Span::closed(5, 10)).collect();

        assert_eq!(vec![(Span::closed(5, 10), &"a")], actual);
    }

    #[test]
    fn range_trims_open_spans_to_closed_query() {
        let mut tree = SpanTree::new();
        tree.insert(Span::open(1), "before");
        tree.insert(Span::open(7), "inside");

        assert_spans_eq(
            vec![
                (Span::closed(5, 10), &"before"),
                (Span::closed(7, 10), &"inside"),
            ],
            tree.range(&Span::closed(5, 10)),
        );
    }

    #[test]
    fn range_with_open_query_span() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "adjacent_before");
        tree.insert(Span::closed(1, 7), "overlapping_start");
        tree.insert(Span::open(1), "open_before");
        tree.insert(Span::closed(6, 8), "closed_after");
        tree.insert(Span::open(6), "open_after");

        assert_spans_eq(
            vec![
                (Span::closed(5, 7), &"overlapping_start"),
                (Span::open(5), &"open_before"),
                (Span::closed(6, 8), &"closed_after"),
                (Span::open(6), &"open_after"),
            ],
            tree.range(&Span::open(5)),
        );
    }

    #[test]
    fn range_multiple_overlapping_spans() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 10), "outer");
        tree.insert(Span::closed(2, 6), "inner");
        tree.insert(Span::closed(5, 7), "same_start_first");
        tree.insert(Span::closed(5, 7), "same_start_second");
        tree.insert(Span::closed(6, 9), "later");

        assert_spans_eq(
            vec![
                (Span::closed(5, 8), &"outer"),
                (Span::closed(5, 6), &"inner"),
                (Span::closed(5, 7), &"same_start_first"),
                (Span::closed(5, 7), &"same_start_second"),
                (Span::closed(6, 8), &"later"),
            ],
            tree.range(&Span::closed(5, 8)),
        );
    }

    #[test]
    fn contains_value_empty_tree() {
        let tree: SpanTree<i32, &str> = SpanTree::new();

        assert!(!tree.contains_value(&"a"));
    }

    #[test]
    fn contains_value_found() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "closed");
        tree.insert(Span::closed(1, 5), "second");
        tree.insert(Span::open(3), "open");

        assert!(tree.contains_value(&"closed"));
        assert!(tree.contains_value(&"second"));
        assert!(tree.contains_value(&"open"));
    }

    #[test]
    fn contains_value_missing() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "a");
        tree.insert(Span::open(3), "b");

        assert!(!tree.contains_value(&"c"));
    }

    #[test]
    fn find_by_value_empty_tree() {
        let tree: SpanTree<i32, &str> = SpanTree::new();

        assert_eq!(None, tree.find_by_value(&"a"));
    }

    #[test]
    fn find_by_value_missing() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "a");

        assert_eq!(None, tree.find_by_value(&"b"));
    }

    #[test]
    fn find_by_value_closed_span() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "a");
        tree.insert(Span::closed(2, 8), "b");

        assert_eq!(Some(Span::closed(2, 8)), tree.find_by_value(&"b"));
    }

    #[test]
    fn find_by_value_open_span() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "a");
        tree.insert(Span::open(3), "b");

        assert_eq!(Some(Span::open(3)), tree.find_by_value(&"b"));
    }

    #[test]
    fn find_by_value_multiple_values_same_span() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "first");
        tree.insert(Span::closed(1, 5), "second");

        assert_eq!(Some(Span::closed(1, 5)), tree.find_by_value(&"second"));
    }

    #[test]
    fn remove_single_value_cleans_up_tree() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "a");

        tree.remove(&Span::closed(1, 5), &"a");

        assert!(!tree.contains_value(&"a"));
        assert!(tree.tree.is_empty());
    }

    #[test]
    fn remove_open_span() {
        let mut tree = SpanTree::new();
        tree.insert(Span::open(3), "a");

        tree.remove(&Span::open(3), &"a");

        assert!(!tree.contains_value(&"a"));
        assert!(tree.tree.is_empty());
    }

    #[test]
    fn remove_one_of_multiple_values_same_span() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "a");
        tree.insert(Span::closed(1, 5), "b");

        tree.remove(&Span::closed(1, 5), &"a");

        assert!(!tree.contains_value(&"a"));
        assert_eq!(Some(Span::closed(1, 5)), tree.find_by_value(&"b"));
    }

    #[test]
    fn remove_one_of_multiple_spans_same_end() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 10), "a");
        tree.insert(Span::closed(3, 10), "b");

        tree.remove(&Span::closed(1, 10), &"a");

        assert!(!tree.contains_value(&"a"));
        assert_eq!(Some(Span::closed(3, 10)), tree.find_by_value(&"b"));
        assert!(!tree.tree[&EndBound::Closed(10)].contains_key(&1));
    }

    #[test]
    fn remove_duplicate_values_same_span() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "a");
        tree.insert(Span::closed(1, 5), "a");

        tree.remove(&Span::closed(1, 5), &"a");

        assert!(!tree.contains_value(&"a"));
        assert!(tree.tree.is_empty());
    }

    #[test]
    fn remove_wrong_span_or_value() {
        let mut tree = SpanTree::new();
        tree.insert(Span::closed(1, 5), "a");

        tree.remove(&Span::closed(1, 5), &"missing");
        tree.remove(&Span::closed(1, 6), &"a");
        tree.remove(&Span::closed(2, 5), &"a");

        assert_eq!(Some(Span::closed(1, 5)), tree.find_by_value(&"a"));
    }
}
