use crate::gridext::{CellExt, RowExt};
use crate::types::Scrolline;
use crate::vterm::screen::Screen;
use alacritty_terminal::term::TermMode;

/// Watches for unexpected terminal modifications above a target scrolline.
///
/// Modification watching only applies to the main buffer.
pub(super) struct Watcher {
    state: Option<TrackedLines>,
}

/// Track changes above a given scrolline.
struct TrackedLines {
    target: Scrolline,

    /// Hashes of scrollines above the target.
    ///
    /// The hash is computed using fnv1a_32.
    ///
    /// - index 0 is the hash of scrolline target-1
    /// - index 1 is the hash of scrolline target-2
    ///
    /// and so on. These hashes are captured when the target is set,
    /// based on the scrolline currently visible on the terminal.
    ///
    /// Note that the hashes might reach scrollines below the current
    /// scrolline at screen top, depending on when it was created.
    /// These should be ignored.
    hashes: Vec<u32>,
}

impl Watcher {
    pub(super) fn new() -> Self {
        Self { state: None }
    }

    /// Tell the watcher to report modifications above the given `target` scrolline.
    ///
    /// Tracking modification only applies to the main buffer.
    pub(super) fn track_above(&mut self, screen: &Screen, target: Scrolline) {
        let screen_top = screen.main_screen_top();
        if target <= screen_top {
            self.state = None;
            return;
        }

        self.state = Some(match self.state.take() {
            // create new
            None => TrackedLines {
                target,
                hashes: hash_lines(screen, screen_top, target),
            },
            // restrict existing. It is important to keep existing
            // hashes and not recompute them as the current scrolline
            // data might have already changed since then.
            Some(mut t) if t.target > target => {
                t.hashes.drain(0..(t.target - target));
                t.target = target;

                t
            }
            // expand existing.
            Some(mut t) if t.target < target && t.target > screen_top => {
                let mut new_hashes = hash_lines(screen, t.target, target);
                t.hashes.truncate(t.target - screen_top);
                new_hashes.append(&mut t.hashes);
                std::mem::swap(&mut t.hashes, &mut new_hashes);
                t.target = target;

                t
            }
            // replace existing
            Some(t) if t.target < target => TrackedLines {
                target,
                hashes: hash_lines(screen, screen_top, target),
            },
            // tracker.target = target, keep it
            Some(t) => t,
        });
    }

    /// If tracking modifications, check the current buffer and report the earliest
    /// tracked scrolline that was modified.
    pub(super) fn detect(&mut self, screen: &Screen) -> Option<Scrolline> {
        if !screen.mode().intersects(TermMode::ALT_SCREEN)
            && let Some(tracker) = &self.state
        {
            let screen_top = screen.main_screen_top();
            if tracker.target > screen_top {
                let hashes = hash_lines(screen, screen_top, tracker.target);
                if let Some(index) = std::iter::zip(&tracker.hashes, hashes)
                    .enumerate()
                    .rfind(|(_, (h1, h2))| **h1 != *h2)
                    .map(|(index, _)| index)
                {
                    let modified = tracker.target - index - 1;

                    self.track_above(screen, modified);
                    return Some(modified);
                }
            }
        }

        None
    }

    /// Stop watching for modifications.
    pub(super) fn reset(&mut self) {
        self.state = None;
    }
}

/// Hashes of scrollines between `start` (inclusive) and `end` (exclusive).
///
/// The hash is computed using fnv1a_32.
///
/// The hashes are returned in reverse order, from `end` to `start`:
///
/// - index 0 is the hash of scrolline end-1
/// - index 1 is the hash of scrolline end-2
/// - ...
/// - index N is the hash of scrolline start
fn hash_lines(screen: &Screen, start: Scrolline, end: Scrolline) -> Vec<u32> {
    let mut hashes = vec![];
    let mut hasher = Fnv1aHasher::new();
    let mut buf = String::new();
    for (_, _, row) in screen.scrolline_range(start, end) {
        for (_, cell) in row.iter() {
            cell.append_content(&mut buf);
            hasher.add(&buf);
            buf.clear();
        }
        if !row.is_wrapped() {
            hashes.push(hasher.take());
        }
    }
    hashes.reverse();

    hashes
}

/// Compute FNV-1a hash for a series of strings.
struct Fnv1aHasher {
    hash: u32,
}

const FNV1_BASE: u32 = 0x811c9dc5;

impl Fnv1aHasher {
    fn new() -> Self {
        Fnv1aHasher { hash: FNV1_BASE }
    }

    /// Add the given string to the hash.
    fn add(&mut self, data: &str) {
        let mut hash = self.hash;
        for byte in data.as_bytes() {
            hash ^= *byte as u32;
            hash = hash.wrapping_mul(0x01000193);
        }
        self.hash = hash;
    }

    /// Return the current hash value and reset the hasher.
    fn take(&mut self) -> u32 {
        let val = self.hash;
        self.hash = FNV1_BASE;

        val
    }
}

#[cfg(test)]
mod tests {
    use crate::types::Scrolline;
    use crate::vterm::VTermChange;
    use crate::vterm::testing::Fixture;
    use alacritty_terminal::index::Line;
    use emacs::Result;

    #[test]
    fn track_modifications_above() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 4);
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4");

        assert!(fixture.vterm.collect_changes()?.is_empty());

        fixture.vterm.track_modifications_above(Scrolline(2));
        assert!(fixture.vterm.collect_changes()?.is_empty());

        fixture.process_bytes(b"\x1b[2;1HX"); // change line 1
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(1))],
            fixture.vterm.collect_changes()?
        );
        // target is now scrolline 1

        assert!(fixture.vterm.collect_changes()?.is_empty());

        fixture.process_bytes(b"\x1b[1;1HY"); // change line 0
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(0))],
            fixture.vterm.collect_changes()?
        );
        // tracking is stopped

        assert!(fixture.vterm.collect_changes()?.is_empty());
        fixture.process_bytes(b"\x1b[1;2HZ");
        assert!(fixture.vterm.collect_changes()?.is_empty());

        Ok(())
    }

    #[test]
    fn track_modifications_above_wrapped_line() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 5);
        fixture.process_bytes(b"0123456789wrapped\r\nshort 1\r\nshort 2");

        assert_eq!(
            Some(Line(0)),
            fixture
                .vterm
                .screen()
                .terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(2)),
            fixture
                .vterm
                .screen()
                .terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(3)),
            fixture
                .vterm
                .screen()
                .terminal_line_for_scrolline(Scrolline(2))
        );

        fixture.vterm.track_modifications_above(Scrolline(2));
        assert!(fixture.vterm.collect_changes()?.is_empty());

        fixture.process_bytes(b"\x1b[2;1HX"); // row 1, scrolline 0
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(0))],
            fixture.vterm.collect_changes()?
        );

        fixture.vterm.track_modifications_above(Scrolline(2));
        fixture.process_bytes(b"\x1b[1;1HY"); // row 0, scrolline 0
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(0))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_above_at_or_below_target_ignored() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 4);
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4");

        fixture.vterm.track_modifications_above(Scrolline(1));

        // line 1 and 2 are modified. They're ignored.
        fixture.process_bytes(b"\x1b[2;1HX\x1b[3;1HY");
        assert!(fixture.vterm.collect_changes()?.is_empty());

        fixture.process_bytes(b"\x1b[1;1HZ"); // line 0
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(0))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_above_earliest_modification_reported() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 5);
        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2\r\nline 3\r\nline 4");

        fixture.vterm.track_modifications_above(Scrolline(4));

        // Line 3 and 1 are modified, but only 1, the earliest, is reported.
        fixture.process_bytes(b"\x1b[4;1HA\x1b[2;1HB");

        assert_eq!(
            vec![VTermChange::Modified(Scrolline(1))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_target_restricted_multiple_times() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 6);
        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5");

        fixture.vterm.track_modifications_above(Scrolline(5));
        fixture.vterm.track_modifications_above(Scrolline(4));
        fixture.vterm.track_modifications_above(Scrolline(2));

        fixture.process_bytes(b"\x1b[3;1HX"); // line 2, ignored
        assert!(fixture.vterm.collect_changes()?.is_empty());

        fixture.process_bytes(b"\x1b[2;1HY"); // line 1, detected
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(1))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_target_restriction_preserves_earlier_modifications() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 6);
        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5");

        fixture.vterm.track_modifications_above(Scrolline(5));

        fixture.process_bytes(b"\x1b[2;1HX"); // line 1

        fixture.vterm.track_modifications_above(Scrolline(4));
        fixture.vterm.track_modifications_above(Scrolline(3));

        assert_eq!(
            vec![VTermChange::Modified(Scrolline(1))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_target_expanded_multiple_times() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 6);
        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5");

        fixture.vterm.track_modifications_above(Scrolline(2));
        fixture.vterm.track_modifications_above(Scrolline(3));
        fixture.vterm.track_modifications_above(Scrolline(5));

        fixture.process_bytes(b"\x1b[4;1HX"); // line 3

        assert_eq!(
            vec![VTermChange::Modified(Scrolline(3))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_target_expansion_preserves_earlier_modifications() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 6);
        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5");

        fixture.vterm.track_modifications_above(Scrolline(2));
        fixture.process_bytes(b"\x1b[2;1HA"); // line 1

        fixture.vterm.track_modifications_above(Scrolline(4));
        fixture.process_bytes(b"\x1b[4;1HB"); // line 3

        fixture.vterm.track_modifications_above(Scrolline(5));
        fixture.process_bytes(b"\x1b[3;1HC"); // line 2

        // 1 is the earliest change, it is the one reported.
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(1))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_target_oscillates() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 6);
        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5");

        fixture.vterm.track_modifications_above(Scrolline(2));
        fixture.vterm.track_modifications_above(Scrolline(5));
        fixture.vterm.track_modifications_above(Scrolline(3));
        fixture.vterm.track_modifications_above(Scrolline(4));
        fixture.vterm.track_modifications_above(Scrolline(3));

        fixture.process_bytes(b"\x1b[4;1HX"); // line 3, ignored
        assert!(fixture.vterm.collect_changes()?.is_empty());

        fixture.process_bytes(b"\x1b[3;1HY"); // line 2
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(2))],
            fixture.vterm.collect_changes()?
        );

        fixture.process_bytes(b"\x1b[1;1HZ"); // line 0
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(0))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_target_changes_with_wrapped_lines() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 7);
        fixture.process_bytes(b"0123456789wrap0\r\n0123456789wrap1\r\nline 2\r\nline 3");
        assert_eq!(
            Some(Line(0)),
            fixture
                .vterm
                .screen()
                .terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(2)),
            fixture
                .vterm
                .screen()
                .terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(4)),
            fixture
                .vterm
                .screen()
                .terminal_line_for_scrolline(Scrolline(2))
        );
        assert_eq!(
            Some(Line(5)),
            fixture
                .vterm
                .screen()
                .terminal_line_for_scrolline(Scrolline(3))
        );

        fixture.vterm.track_modifications_above(Scrolline(1));
        fixture.vterm.track_modifications_above(Scrolline(3));
        fixture.vterm.track_modifications_above(Scrolline(2));

        fixture.process_bytes(b"\x1b[4;1HX"); // row 3, scrolline 1
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(1))],
            fixture.vterm.collect_changes()?
        );

        fixture.process_bytes(b"\x1b[2;1HY"); // row 1, scrolline 0
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(0))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_target_changes_across_scrolling() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.vterm.screen_mut().resize(10, 3);

        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2");
        assert_eq!(
            Scrolline(0),
            fixture.vterm.screen().scrolline_at_screen_top()
        );

        fixture.vterm.track_modifications_above(Scrolline(2));

        // scroll screen
        fixture.process_bytes(b"\r\nline 3\r\nline 4\r\nline 5");
        let screen_top = fixture.vterm.screen().scrolline_at_screen_top();
        assert_eq!(Scrolline(3), screen_top);

        fixture.vterm.track_modifications_above(Scrolline(6));

        fixture.process_bytes(b"\x1b[2;1HX"); // row 1, scrolline 4
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(4))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn track_modifications_target_changes_with_alt_screen() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 4);
        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2\r\nline 3");

        fixture.vterm.track_modifications_above(Scrolline(2));

        fixture.process_bytes(b"\x1b[?1049h"); // alt_screen on

        // clear mode changes
        fixture.vterm.collect_changes()?;

        fixture.vterm.track_modifications_above(Scrolline(3));

        // ignore modifications in alt screen
        fixture.process_bytes(b"\x1b[2;1HX");
        assert!(fixture.vterm.collect_changes()?.is_empty());

        fixture.process_bytes(b"\x1b[?1049l"); // alt_screen off
        let changes = fixture.vterm.collect_changes()?;
        assert!(changes.contains(&VTermChange::Fullscreen(false)));

        fixture.process_bytes(b"\x1b[2;1HY"); // line 1
        assert_eq!(
            vec![VTermChange::Modified(Scrolline(1))],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }
}
