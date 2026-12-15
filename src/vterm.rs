//! Define [VTerm], a wrapper type for
// [alacritty_terminal::term::Term] and
// [alacritty_terminal::term::Grid].

mod changes;
mod damage;
mod events;
mod handler;
mod options;
mod prompt;
mod screen;
#[cfg(test)]
mod testing;
mod watcher;

use crate::types::Scrolline;
use crate::vterm::changes::ChangeCollector;
use crate::vterm::prompt::{Prompt, PromptTracker};
use crate::vterm::screen::SCROLLBACK_SIZE;
use crate::vterm::watcher::Watcher;
use alacritty_terminal::index::Point;
use alacritty_terminal::term::Config;
use alacritty_terminal::vte::ansi;
use emacs::Result;

// re-exports
pub(crate) use crate::vterm::changes::VTermChange;
pub(crate) use crate::vterm::events::EventProcessor;
pub(crate) use crate::vterm::handler::VTermProcessor;
pub(crate) use crate::vterm::options::VTermOptions;
pub(crate) use crate::vterm::prompt::MovementType;
pub(crate) use crate::vterm::screen::Screen;

/// Virtual Terminal for MisTTY that keeps its data in memory.
pub(crate) struct VTerm {
    screen: Screen,

    /// Current option values.
    options: VTermOptions,

    /// Changes to return to the next call to [VTerm::collect_changes].
    changes: ChangeCollector,

    /// Watch for terminal modifications above a given scrolline.
    watcher: Watcher,

    /// Track shell prompts and PROMPT_SP sequences.
    prompts: PromptTracker,
}

impl VTerm {
    /// Create a new terminal with the given dimensions
    pub(crate) fn new(width: usize, height: usize, options: VTermOptions) -> Self {
        let config = build_config(&options, false);
        let screen = Screen::new(width, height, config);

        Self {
            screen,
            changes: ChangeCollector::new(),
            options,
            watcher: Watcher::new(),
            prompts: PromptTracker::new(),
        }
    }

    /// Read-only access to the terminal [Screen].
    #[inline]
    pub(crate) fn screen(&self) -> &Screen {
        &self.screen
    }

    /// Mutable access to the terminal [Screen].
    #[inline]
    pub(crate) fn screen_mut(&mut self) -> &mut Screen {
        &mut self.screen
    }

    /// Return the current options
    #[inline]
    pub(crate) fn options(&self) -> &VTermOptions {
        &self.options
    }

    /// Update the current options.
    pub(crate) fn set_options(&mut self, options: VTermOptions) {
        if options.osc52 != self.options.osc52 {
            let config = build_config(&options, self.screen.scrollback_enabled());
            self.screen.set_config(config);
        }
        self.options = options;
    }

    /// Clear scrollback from `limit` onwards.
    ///
    /// This clears the history stored in the grid and records a
    /// [VTermChange::ClearScrollback] change for the elisp side.
    fn clear_scrollback(&mut self, limit: Scrolline) {
        self.screen.clear_scrollback_from(limit);

        // Report the call to the elisp side, so it can delete
        // whatever needs to be deleted from the scrollback on that side.
        self.record(VTermChange::ClearScrollback(limit));
    }

    /// Tell VTerm to report modifications above the given `target` scrolline.
    ///
    /// Tracking modification only applies to the main buffer.
    pub(super) fn track_modifications_above(&mut self, target: Scrolline) {
        self.watcher.track_above(&self.screen, target);
    }

    /// Collect events to send back to the lisp side.
    pub(crate) fn collect_changes(&mut self) -> Result<Vec<VTermChange>> {
        let mut changes = self.changes.collect(*self.screen.mode());

        if let Some(modified) = self.watcher.detect(&self.screen) {
            changes.push(VTermChange::Modified(modified));
        }

        Ok(changes)
    }

    /// Report current terminal modes as [VTermChange] that can be turned into an alist.
    ///
    /// The result is a subset of what [collect_changes] returns.
    pub(crate) fn mode_alist(&self) -> Vec<VTermChange> {
        changes::mode_alist(*self.screen.mode())
    }

    /// Record a change to report to the next call to [VTerm::collect_changes].
    fn record(&mut self, change: VTermChange) {
        self.changes.record(change);
    }

    /// Return the scrolline that marks the beginning of the current
    /// prompt or output.
    pub(crate) fn scrollback_boundary(&self) -> Scrolline {
        self.prompts.scrollback_boundary()
    }

    /// Return details about the current prompt
    pub(crate) fn current_prompt(&self) -> Option<&Prompt> {
        self.prompts.current()
    }

    /// Start a regexp prompt and make it current, return true if a
    /// prompt was created.
    ///
    /// The change will *not* be reported in the next call to
    /// [VTerm::collect_changes].
    pub(crate) fn start_regexp_prompt(&mut self, start: Scrolline) -> bool {
        if let Some(target) = self.prompts.start_regexp_prompt(start) {
            self.track_modifications_above(target);
            return true;
        }
        false
    }

    /// End a regexp prompt.
    ///
    /// The change will *not* be reported in the next call to
    /// [VTerm::collect_changes].
    pub(crate) fn end_regexp_prompt(&mut self) {
        if let Some(target) = self.prompts.end_regexp_prompt() {
            self.track_modifications_above(target);
        }
    }

    fn report_char(&mut self, c: char, before: Point, after: Point) {
        self.prompts.report_char(c, before, after);
    }

    fn report_carriage_return(&mut self) {
        self.prompts.report_carriage_return(&mut self.screen);
    }

    fn set_bracketed_paste(&mut self, value: bool) {
        if let Some(target) =
            self.prompts
                .set_bracketed_paste(&self.screen, value, &mut self.changes)
        {
            self.track_modifications_above(target);
        }
    }

    fn osc133_prompt_start(&mut self, args: ansi::KeyValueArgs<'_>) {
        if let Some(target) =
            self.prompts
                .osc133_prompt_start(&self.screen, args, &mut self.changes)
        {
            self.track_modifications_above(target);
        }
    }

    fn osc133_command_start(&mut self) {
        self.prompts
            .osc133_command_start(&self.screen, &mut self.changes);
    }

    fn osc133_command_executed(&mut self, args: ansi::KeyValueArgs<'_>) {
        if let Some(target) =
            self.prompts
                .osc133_command_executed(&self.screen, args, &mut self.changes)
        {
            self.track_modifications_above(target);
        }
    }

    fn osc133_command_finished(&mut self, exit_status: Option<u8>) {
        if let Some(target) =
            self.prompts
                .osc133_command_finished(&self.screen, exit_status, &mut self.changes)
        {
            self.track_modifications_above(target);
        }
    }

    /// End any active prompt. This is called when the terminal is reset.
    fn reset_prompt(&mut self, end: Scrolline) {
        self.prompts.reset(end, &mut self.changes);
    }
}

/// Build [Config] for [Term].
fn build_config(options: &VTermOptions, scrollback_enabled: bool) -> Config {
    Config {
        scrolling_history: if scrollback_enabled {
            SCROLLBACK_SIZE
        } else {
            0
        },
        osc52: options.osc52,
        kitty_keyboard: true,
        ..Default::default()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::types::ScrollPoint;
    use crate::vterm::prompt::{PromptChange, PromptOptions, PromptSource};
    use alacritty_terminal::grid::Dimensions;
    use alacritty_terminal::index::{Column, Line};
    use testing::Fixture;

    #[test]
    fn clear_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        let vterm = &mut fixture.vterm;
        assert_eq!(3, vterm.screen().grid().history_size());

        vterm.clear_scrollback(Scrolline(0));

        assert_eq!(0, vterm.screen().grid().history_size());
    }

    #[test]
    fn clear_scrollback_with_limit() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let vterm = &mut fixture.vterm;
        assert_eq!(5, vterm.screen().grid().history_size());
        assert_eq!(Scrolline(5), vterm.screen().scrolline_at_screen_top());

        // Limit on screen: nothing erased in scrollback, change still reported.
        vterm.clear_scrollback(Scrolline(5));
        assert_eq!(5, vterm.screen().grid().history_size());
        assert_eq!(Scrolline(0), vterm.screen().base_scrolline());
        assert_eq!(Scrolline(5), vterm.screen().scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(5))],
            vterm.collect_changes().unwrap()
        );

        // Limit beyond bottom of screen: nothing erased in scrollback, change still reported.
        vterm.clear_scrollback(Scrolline(20));
        assert_eq!(5, vterm.screen().grid().history_size());
        assert_eq!(Scrolline(0), vterm.screen().base_scrolline());
        assert_eq!(Scrolline(5), vterm.screen().scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(20))],
            vterm.collect_changes().unwrap()
        );

        // Limit in middle of scrollback (scrolline 2): keeps "line 1" and "line 2".
        vterm.clear_scrollback(Scrolline(2));
        assert_eq!(Scrolline(0), vterm.screen().base_scrolline());
        assert_eq!(Scrolline(2), vterm.screen().scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(vec!["line 1", "line 2"], fixture.scrollback_rows());
    }

    #[test]
    fn clear_scrollback_limit_before_base_scrolline() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.screen_mut().flush_scrollback();
        assert_eq!(Scrolline(3), fixture.vterm.screen().base_scrolline());

        fixture.process_bytes(b"line 6\r\nline 7\r\n");
        let vterm = &mut fixture.vterm;
        assert_eq!(2, vterm.screen().grid().history_size());
        assert_eq!(Scrolline(5), vterm.screen().scrolline_at_screen_top());

        // Limit before base_scrolline clears all remaining scrollback.
        vterm.clear_scrollback(Scrolline(1));
        assert_eq!(0, vterm.screen().grid().history_size());
        assert_eq!(Scrolline(5), vterm.screen().base_scrolline());
        assert_eq!(Scrolline(5), vterm.screen().scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(1))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_with_wrapped_limit() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        // Scrolline 0: "line 1"
        // Scrolline 1: "1234567890" (wrapped) + "12345"
        // Scrolline 2: "line 2"
        fixture.process_bytes(b"line 1\r\n123456789012345\r\nline 2\r\nline 3\r\nline 4\r\n");
        let vterm = &mut fixture.vterm;
        assert_eq!(4, vterm.screen().grid().history_size());
        assert_eq!(Scrolline(3), vterm.screen().scrolline_at_screen_top());

        // Clearing from scrolline 1 removes both wrapped rows of scrolline 1 and scrolline 2.
        vterm.clear_scrollback(Scrolline(1));
        assert_eq!(Scrolline(1), vterm.screen().scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(1))],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(vec!["line 1"], fixture.scrollback_rows());
    }

    #[test]
    fn move_change_up() -> Result<()> {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"one\r\n");
        fixture.process_bytes(b"two\r\n");
        fixture.process_bytes(b"three\r\n");
        fixture.process_bytes(b"four\r\n");
        fixture.process_bytes(b"five\r\n");
        fixture.process_bytes(b"\x1b]133;A\x07myprompt\r\n> \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\r\n");

        assert_eq!("myprompt", fixture.row_to_string(Line(5)));
        assert_eq!("> echo ok", fixture.row_to_string(Line(6)));

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(5))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(ScrollPoint::new(Scrolline(6), Column(2))),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes()?
        );

        assert!(fixture.vterm.collect_changes()?.is_empty());

        // Modifications detected on line 2 and 3
        fixture.process_bytes(b"\x1b[4;5H-\x1b[3;6H-");

        assert_eq!("one", fixture.row_to_string(Line(0)));
        assert_eq!("two", fixture.row_to_string(Line(1)));
        assert_eq!("three-", fixture.row_to_string(Line(2)));
        assert_eq!("four-", fixture.row_to_string(Line(3)));
        assert_eq!("five", fixture.row_to_string(Line(4)));

        assert_eq!(
            vec![VTermChange::Modified(Scrolline(2)),],
            fixture.vterm.collect_changes()?,
        );

        assert!(fixture.vterm.collect_changes()?.is_empty());

        // Modifications detected on line 1
        fixture.process_bytes(b"\x1b[2;4H-");

        assert_eq!("one", fixture.row_to_string(Line(0)));
        assert_eq!("two-", fixture.row_to_string(Line(1)));

        assert_eq!(
            vec![VTermChange::Modified(Scrolline(1)),],
            fixture.vterm.collect_changes()?,
        );

        Ok(())
    }

    #[test]
    fn move_change_up_scrollines() -> Result<()> {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"one------------------------------\r\n");
        fixture.process_bytes(b"two------------------------------\r\n");
        fixture.process_bytes(b"three----------------------------\r\n");
        fixture.process_bytes(b"\x1b]133;A\x07myprompt\r\n> \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\r\n");

        assert_eq!("one-----------------", fixture.row_to_string(Line(0)));
        assert_eq!("-------------", fixture.row_to_string(Line(1)));
        assert_eq!("two-----------------", fixture.row_to_string(Line(2)));
        assert_eq!("-------------", fixture.row_to_string(Line(3)));
        assert_eq!("three---------------", fixture.row_to_string(Line(4)));
        assert_eq!("-------------", fixture.row_to_string(Line(5)));
        assert_eq!("myprompt", fixture.row_to_string(Line(6)));
        assert_eq!("> echo ok", fixture.row_to_string(Line(7)));

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(3))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(ScrollPoint::new(Scrolline(4), Column(2))),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes()?
        );

        // Modifications detected on line 4/scrolline 2
        fixture.process_bytes(b"\x1b[5;5H!");

        assert_eq!(
            vec![VTermChange::Modified(Scrolline(2)),],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }
}
