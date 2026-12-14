//! Define [VTerm], a wrapper type for
// [alacritty_terminal::term::Term] and
// [alacritty_terminal::term::Grid].

mod changes;
mod damage;
mod events;
mod options;
mod prompt;
mod screen;
#[cfg(test)]
mod testing;
mod watcher;

use crate::gridext::GridExt;
use crate::types::Scrolline;
use crate::vterm::changes::ChangeCollector;
use crate::vterm::prompt::{Prompt, PromptTracker};
use crate::vterm::screen::SCROLLBACK_SIZE;
use crate::vterm::watcher::Watcher;
#[cfg(test)]
use alacritty_terminal::event::Event;
use alacritty_terminal::event::EventListener;
use alacritty_terminal::index::Point;
use alacritty_terminal::term::cell::Flags;
use alacritty_terminal::term::{Config, TermMode};
use alacritty_terminal::vte::ansi::{
    self, Attr, Handler, NamedPrivateMode, PrivateMode, Processor,
};
use alacritty_terminal::vte::ansi::{
    ClearMode, KeyboardModes, KeyboardModesApplyBehavior, ModifyOtherKeys,
};
use emacs::Result;

// re-exports
#[cfg(test)]
pub(crate) use crate::vterm::changes::MouseMode;
pub(crate) use crate::vterm::changes::VTermChange;
pub(crate) use crate::vterm::events::EventProcessor;
pub(crate) use crate::vterm::options::VTermOptions;
pub(crate) use crate::vterm::prompt::MovementType;
pub(crate) use crate::vterm::screen::Screen;

pub(crate) struct VTermProcessor {
    processor: Processor,
}

impl VTermProcessor {
    pub(crate) fn new() -> Self {
        Self {
            processor: Processor::new(),
        }
    }

    /// Update the terminal and processor state from the given teminal
    /// sequence.
    pub(crate) fn process_bytes(
        &mut self,
        vterm: &mut VTerm,
        bytes: &[u8],
        listener: impl EventListener,
    ) {
        if bytes.is_empty() {
            return;
        }
        let mut handler = HandlerProxy::new(vterm, listener);
        self.processor.advance(&mut handler, bytes);
        handler.flush_events();
    }

    #[cfg(test)]
    pub(crate) fn process_bytes_ignore_events(&mut self, vterm: &mut VTerm, bytes: &[u8]) {
        struct IgnoreEvents {}
        impl EventListener for IgnoreEvents {
            fn send_event(&self, _event: Event) {}
        }

        self.process_bytes(vterm, bytes, IgnoreEvents {})
    }
}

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

/// HandlerProxy intercepts calls from vte::ansi to the Term instance.
///
/// ## Flags::DIM Hack
///
/// HandlerProxy intercepts calls to set or clear Flags::DIM, as it is used
/// as signal that a cell has been written to in this code.
///
/// That is, we keep DIM always set in the template so that
/// cells that have been written to have the flag set, whereas
/// cells that have been cleared or skipped over will have this
/// flag cleared. This makes it possible to tell cells to which
/// a space was written from empty cells. HandlerProxy
/// guarantees the DIM flag stays set in the template, even if
/// the application tries to turn it off.
///
/// This does mean that DIM cannot be supported. This would
/// require allocating a separate flag for that.
struct HandlerProxy<'a, L: EventListener> {
    vterm: &'a mut VTerm,
    listener: L,
}

impl<'a, L: EventListener> HandlerProxy<'a, L> {
    fn new(vterm: &'a mut VTerm, listener: L) -> Self {
        Self { vterm, listener }
    }

    fn flush_events(&mut self) {
        for ev in self.vterm.screen.collect_accumulated_events() {
            self.listener.send_event(ev);
        }
    }

    fn clear_scrollback(&mut self) {
        let limit = if self.vterm.options.allow_clearing_scrollback {
            Scrolline(0)
        } else {
            self.vterm.scrollback_boundary()
        };
        self.vterm.clear_scrollback(limit);
    }
}

impl<'a, L: EventListener> Handler for HandlerProxy<'a, L> {
    fn terminal_attribute(&mut self, attr: Attr) {
        match attr {
            Attr::Reset => {
                self.vterm.screen.inner_mut().terminal_attribute(attr);
                self.vterm
                    .screen
                    .grid_mut()
                    .cursor
                    .template
                    .flags
                    .set(Flags::DIM, true);
            }
            Attr::Dim => {}
            Attr::CancelBoldDim => {
                self.vterm.screen.inner_mut().terminal_attribute(Attr::CancelBold);
            }
            _ => {
                self.vterm.screen.inner_mut().terminal_attribute(attr);
            }
        }
    }

    //=== everything below this point just delegates to inner
    //
    // WARNING: if a new method is added to Handler in a new version
    // of the vte crate, it needs to be delegated here, too.

    fn set_title(&mut self, title: Option<String>) {
        self.vterm.record(VTermChange::Title(title));
    }

    fn set_cursor_style(&mut self, s: Option<ansi::CursorStyle>) {
        self.vterm.screen.inner_mut().set_cursor_style(s);
    }

    fn set_cursor_shape(&mut self, shape: ansi::CursorShape) {
        self.vterm.screen.inner_mut().set_cursor_shape(shape);
    }

    fn goto(&mut self, line: i32, col: usize) {
        self.vterm.screen.inner_mut().goto(line, col);
    }

    fn goto_line(&mut self, line: i32) {
        self.vterm.screen.inner_mut().goto_line(line);
    }

    fn goto_col(&mut self, col: usize) {
        self.vterm.screen.inner_mut().goto_col(col);
    }

    fn insert_blank(&mut self, n: usize) {
        self.vterm.screen.inner_mut().insert_blank(n);
    }

    fn move_up(&mut self, n: usize) {
        self.vterm.screen.inner_mut().move_up(n);
    }

    fn move_down(&mut self, n: usize) {
        self.vterm.screen.inner_mut().move_down(n);
    }

    fn identify_terminal(&mut self, intermediate: Option<char>) {
        self.vterm.screen.inner_mut().identify_terminal(intermediate);

        self.flush_events();
    }

    fn device_status(&mut self, n: usize) {
        self.vterm.screen.inner_mut().device_status(n);

        self.flush_events();
    }

    fn move_forward(&mut self, col: usize) {
        self.vterm.screen.inner_mut().move_forward(col);
    }

    fn move_backward(&mut self, col: usize) {
        self.vterm.screen.inner_mut().move_backward(col);
    }

    fn move_down_and_cr(&mut self, row: usize) {
        self.vterm.screen.inner_mut().move_down_and_cr(row);
    }

    fn move_up_and_cr(&mut self, row: usize) {
        self.vterm.screen.inner_mut().move_up_and_cr(row);
    }

    fn put_tab(&mut self, count: u16) {
        self.vterm.screen.inner_mut().put_tab(count);
    }

    fn backspace(&mut self) {
        self.vterm.screen.inner_mut().backspace();
    }

    fn input(&mut self, c: char) {
        let before = self.vterm.screen.grid().cursor.point;
        self.vterm.screen.inner_mut().input(c);
        let after = self.vterm.screen.grid().cursor.point;
        self.vterm.report_char(c, before, after);
    }

    fn carriage_return(&mut self) {
        self.vterm.report_carriage_return();
        self.vterm.screen.inner_mut().carriage_return();
    }

    fn linefeed(&mut self) {
        self.vterm.screen.inner_mut().linefeed();
    }

    fn bell(&mut self) {
        self.vterm.screen.inner_mut().bell();
    }

    fn substitute(&mut self) {
        self.vterm.screen.inner_mut().substitute();
    }

    fn newline(&mut self) {
        self.vterm.screen.inner_mut().newline();
    }

    fn set_horizontal_tabstop(&mut self) {
        self.vterm.screen.inner_mut().set_horizontal_tabstop();
    }

    fn scroll_up(&mut self, n: usize) {
        self.vterm.screen.inner_mut().scroll_up(n);
    }

    fn scroll_down(&mut self, n: usize) {
        self.vterm.screen.inner_mut().scroll_down(n);
    }

    fn insert_blank_lines(&mut self, n: usize) {
        self.vterm.screen.inner_mut().insert_blank_lines(n);
    }

    fn delete_lines(&mut self, n: usize) {
        self.vterm.screen.inner_mut().delete_lines(n);
    }

    fn erase_chars(&mut self, n: usize) {
        self.vterm.screen.inner_mut().erase_chars(n);
    }

    fn delete_chars(&mut self, n: usize) {
        self.vterm.screen.inner_mut().delete_chars(n);
    }

    fn move_backward_tabs(&mut self, count: u16) {
        self.vterm.screen.inner_mut().move_backward_tabs(count);
    }

    fn move_forward_tabs(&mut self, count: u16) {
        self.vterm.screen.inner_mut().move_forward_tabs(count);
    }

    fn save_cursor_position(&mut self) {
        self.vterm.screen.inner_mut().save_cursor_position();
    }

    fn restore_cursor_position(&mut self) {
        self.vterm.screen.inner_mut().restore_cursor_position();
    }

    fn clear_line(&mut self, mode: ansi::LineClearMode) {
        self.vterm.screen.inner_mut().clear_line(mode);
    }

    fn clear_screen(&mut self, mode: ClearMode) {
        match mode {
            ClearMode::Saved => {
                if !self.vterm.screen.mode().intersects(TermMode::ALT_SCREEN) {
                    self.clear_scrollback();
                }
            }
            ClearMode::All => {
                if self.vterm.screen.mode().intersects(TermMode::ALT_SCREEN) {
                    self.vterm.screen.inner_mut().clear_screen(ClearMode::All);
                    return;
                }

                // If there is an active prompt, discard everything in
                // or below the prompt
                // TODO: Handle prompts starting in scrollback (terminal_line < Line(0)).
                if let Some(prompt) = self.vterm.current_prompt()
                    && prompt.is_active()
                    && let Some(terminal_line) =
                        self.vterm.screen.terminal_line_for_scrolline(prompt.start)
                {
                    self.vterm.screen.grid_mut().reset_region(terminal_line..)
                }
                // Avoid calling ClearMode::All (clear_viewport) on an
                // empty screen, as alacritty_terminal scrolls 1 blank
                // line into history when history_size() == 0.
                if self
                    .vterm
                    .screen
                    .grid()
                    .screen_iter()
                    .any(|(_, r)| !r.is_clear())
                {
                    self.vterm.screen.inner_mut().clear_screen(ClearMode::All);
                }
                self.vterm.record(VTermChange::ClearedScreen);
            }
            ClearMode::Below | ClearMode::Above => {
                self.vterm.screen.inner_mut().clear_screen(mode);
            }
        }
    }

    fn clear_tabs(&mut self, mode: ansi::TabulationClearMode) {
        self.vterm.screen.inner_mut().clear_tabs(mode);
    }

    fn set_tabs(&mut self, interval: u16) {
        self.vterm.screen.inner_mut().set_tabs(interval);
    }

    fn reset_state(&mut self) {
        if self.vterm.screen.mode().contains(TermMode::ALT_SCREEN) {
            self.vterm.screen.inner_mut().swap_alt();
        }
        self.vterm.screen.inner_mut().clear_screen(ClearMode::All);
        self.clear_scrollback();

        let screen_top = self.vterm.screen.scrolline_at_screen_top();
        let saved_rows = self.vterm.screen.take_history();

        self.vterm.reset_prompt(screen_top);
        self.vterm.screen.inner_mut().reset_state();
        self.vterm.screen.restore_history(saved_rows);
        self.vterm.screen.init_cursor_flags();
        self.vterm.record(VTermChange::Reset);
        self.vterm.watcher.reset();
    }

    fn reverse_index(&mut self) {
        self.vterm.screen.inner_mut().reverse_index();
    }

    fn set_mode(&mut self, mode: ansi::Mode) {
        self.vterm.screen.inner_mut().set_mode(mode);
    }

    fn unset_mode(&mut self, mode: ansi::Mode) {
        self.vterm.screen.inner_mut().unset_mode(mode);
    }

    fn report_mode(&mut self, mode: ansi::Mode) {
        self.vterm.screen.inner_mut().report_mode(mode);

        self.flush_events();
    }

    fn set_private_mode(&mut self, mode: PrivateMode) {
        if let PrivateMode::Named(NamedPrivateMode::BracketedPaste) = mode {
            self.vterm.set_bracketed_paste(true);
        }
        self.vterm.screen.inner_mut().set_private_mode(mode);
    }

    fn unset_private_mode(&mut self, mode: PrivateMode) {
        if let PrivateMode::Named(NamedPrivateMode::BracketedPaste) = mode {
            self.vterm.set_bracketed_paste(false);
        }

        self.vterm.screen.inner_mut().unset_private_mode(mode);
    }

    fn report_private_mode(&mut self, mode: PrivateMode) {
        self.vterm.screen.inner_mut().report_private_mode(mode);
    }

    fn set_scrolling_region(&mut self, top: usize, bottom: Option<usize>) {
        self.vterm.screen.inner_mut().set_scrolling_region(top, bottom);
    }

    fn set_keypad_application_mode(&mut self) {
        self.vterm.screen.inner_mut().set_keypad_application_mode();
    }

    fn unset_keypad_application_mode(&mut self) {
        self.vterm.screen.inner_mut().unset_keypad_application_mode();
    }

    fn set_active_charset(&mut self, index: ansi::CharsetIndex) {
        self.vterm.screen.inner_mut().set_active_charset(index);
    }

    fn configure_charset(&mut self, index: ansi::CharsetIndex, charset: ansi::StandardCharset) {
        self.vterm.screen.inner_mut().configure_charset(index, charset);
    }

    fn set_color(&mut self, index: usize, color: ansi::Rgb) {
        self.vterm.screen.inner_mut().set_color(index, color);
    }

    fn dynamic_color_sequence(&mut self, prefix: String, index: usize, terminator: &str) {
        self.vterm
            .screen
            .inner_mut()
            .dynamic_color_sequence(prefix, index, terminator);

        self.flush_events();
    }

    fn reset_color(&mut self, index: usize) {
        self.vterm.screen.inner_mut().reset_color(index);
    }

    fn clipboard_store(&mut self, clipboard: u8, base64: &[u8]) {
        self.vterm.screen.inner_mut().clipboard_store(clipboard, base64);

        self.flush_events();
    }

    fn clipboard_load(&mut self, clipboard: u8, terminator: &str) {
        self.vterm.screen.inner_mut().clipboard_load(clipboard, terminator);

        self.flush_events();
    }

    fn decaln(&mut self) {
        self.vterm.screen.inner_mut().decaln();
    }

    fn push_title(&mut self) {
        self.vterm.screen.inner_mut().push_title();
    }

    fn pop_title(&mut self) {
        self.vterm.screen.inner_mut().pop_title();
    }

    fn text_area_size_pixels(&mut self) {
        self.vterm.screen.inner_mut().text_area_size_pixels();

        self.flush_events();
    }

    fn text_area_size_chars(&mut self) {
        self.vterm.screen.inner_mut().text_area_size_chars();

        self.flush_events();
    }

    fn set_hyperlink(&mut self, hyperlink: Option<ansi::Hyperlink>) {
        self.vterm.screen.inner_mut().set_hyperlink(hyperlink);
    }

    fn set_mouse_cursor_icon(&mut self, icon: ansi::cursor_icon::CursorIcon) {
        self.vterm.screen.inner_mut().set_mouse_cursor_icon(icon);
    }

    fn report_keyboard_mode(&mut self) {
        self.vterm.screen.inner_mut().report_keyboard_mode();

        self.flush_events();
    }

    fn set_keyboard_mode(&mut self, mode: KeyboardModes, behavior: KeyboardModesApplyBehavior) {
        // Kitty Keyboard Protocol progressive enhancements are not supported by MisTTY;
        // only DISAMBIGUATE_ESC_CODES.
        //
        // Reporting events and reporting alternative key cannot be supported, as
        // the information just isn't available in Emacs.
        //
        // Reporting all keys is unsupported, because without event types,
        // it's just not worth the complexity.
        self.vterm.screen.inner_mut().set_keyboard_mode(
            if mode.is_empty() {
                KeyboardModes::empty()
            } else {
                KeyboardModes::DISAMBIGUATE_ESC_CODES
            },
            behavior,
        );
    }

    fn push_keyboard_mode(&mut self, mode: KeyboardModes) {
        // We only ever "push" the single supported mode. This keeps
        // the stack functional, even though this isn't doing
        // anything useful.
        self.vterm.screen.inner_mut().push_keyboard_mode(if mode.is_empty() {
            KeyboardModes::empty()
        } else {
            KeyboardModes::DISAMBIGUATE_ESC_CODES
        });
    }

    fn pop_keyboard_modes(&mut self, to_pop: u16) {
        self.vterm.screen.inner_mut().pop_keyboard_modes(to_pop);
    }

    fn set_modify_other_keys(&mut self, _mode: ModifyOtherKeys) {
        // unsupported
        self.vterm
            .screen
            .inner_mut()
            .set_modify_other_keys(ModifyOtherKeys::Reset);
    }

    fn report_modify_other_keys(&mut self) {
        self.vterm.screen.inner_mut().report_modify_other_keys();

        self.flush_events();
    }

    fn set_scp(&mut self, char_path: ansi::ScpCharPath, update_mode: ansi::ScpUpdateMode) {
        self.vterm.screen.inner_mut().set_scp(char_path, update_mode);
    }

    /// OSC 133 A
    fn prompt_start(&mut self, args: ansi::KeyValueArgs<'_>) {
        self.vterm.osc133_prompt_start(args);
    }

    /// OSC 133 B
    fn command_start(&mut self) {
        self.vterm.osc133_command_start();
    }

    /// OSC 133 C
    fn command_executed(&mut self, args: ansi::KeyValueArgs<'_>) {
        self.vterm.osc133_command_executed(args);
    }

    /// OSC 133 D
    fn command_finished(&mut self, exit_status: Option<u8>) {
        self.vterm.osc133_command_finished(exit_status);
    }

    /// OSC 7
    fn set_cwd(&mut self, url: Option<&str>) {
        self.vterm.record(VTermChange::Cwd(url.map(str::to_string)));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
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
    fn clear_scrollback_without_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        assert_eq!(3, fixture.vterm.screen().grid().history_size());

        fixture.handler().clear_screen(ansi::ClearMode::Saved);
        assert_eq!(0, fixture.vterm.screen().grid().history_size());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(0))],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_with_active_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        // Scrollines 0, 1 before prompt; active prompt starts at scrolline 2 and spans into scrollback
        fixture.process_bytes(
            b"line 1\r\nline 2\r\n\x1b]133;A\x07prompt\r\n$ \x1b]133;B\x07cmd1\r\ncmd2\r\ncmd3",
        );
        assert_eq!(3, fixture.vterm.screen().grid().history_size());
        fixture.vterm.collect_changes().unwrap();

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(Scrolline(2), vterm.screen().scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(vec!["line 1", "line 2"], fixture.scrollback_rows());
    }

    #[test]
    fn clear_scrollback_with_ended_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        // Scrolline 0: "line 1"
        // Scrolline 1: "$ clear" (prompt start=1, end=2)
        // Scrollines 2..6: output scrolling into scrollback
        fixture.process_bytes(
            b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07clear\r\n\x1b]133;C\x07out 1\r\nout 2\r\nout 3\r\nout 4",
        );
        assert_eq!(3, fixture.vterm.screen().grid().history_size());
        fixture.vterm.collect_changes().unwrap();

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(Scrolline(2), vterm.screen().scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(vec!["line 1", "$ clear"], fixture.scrollback_rows());
    }

    #[test]
    fn clear_scrollback_with_ended_prompt_on_screen_bottom() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        // Scrollines 0, 1 in scrollback; scrollines 2, 3, 4 on screen.
        // Prompt starts at scrolline 4 and ends on the same line -> end = Scrolline(5),
        // which is past the bottom of the screen.
        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n\x1b]133;A\x07$ \x1b]133;B\x07clear\x1b]133;C\x07",
        );
        assert_eq!(2, fixture.vterm.screen().grid().history_size());
        fixture.vterm.collect_changes().unwrap();

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(5))],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(vec!["line 1", "line 2"], fixture.scrollback_rows());
    }

    #[test]
    fn clear_scrollback_allowed_clears_all_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.vterm.set_options(VTermOptions {
            allow_clearing_scrollback: true,
            ..Default::default()
        });

        fixture.process_bytes(
            b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07clear\r\n\x1b]133;C\x07out 1\r\nout 2\r\nout 3",
        );
        assert_eq!(2, fixture.vterm.screen().grid().history_size());
        fixture.vterm.collect_changes().unwrap();

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.screen().grid().history_size());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(0))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_in_alt_screen() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.vterm.set_options(VTermOptions {
            allow_clearing_scrollback: true,
            ..Default::default()
        });

        fixture.process_bytes(b"line 1\r\nline2\r\nline3\r\nline4\r\nline5\r\n");
        assert_eq!(3, fixture.vterm.screen().grid().history_size());

        fixture.process_bytes(b"\x1b[?1049h"); // alt screen
        fixture.vterm.collect_changes().unwrap(); // empty changes
        fixture.process_bytes(b"\x1b[3J"); // clear scrollback

        // scrollback shouldn't be cleared when in alt screen
        let vterm = &mut fixture.vterm;
        assert_eq!(3, vterm.screen().main_grid().history_size());
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn clear_screen_without_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");
        fixture.process_bytes(b"\x1b[2J");

        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            fixture.scrollback_rows()
        );
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.screen().grid().bottommost_line().0 {
            assert!(vterm.screen().grid()[Line(line)].is_clear());
        }
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn clear_screen_empty() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"\x1b[2J");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.screen().grid().history_size());
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_screen_with_prompt_at_top() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"\x1b]133;A\x07prompt\r\n$ \x1b]133;B\x07cmd");
        fixture.vterm.collect_changes().unwrap();
        fixture.process_bytes(b"\x1b[2J");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.screen().grid().history_size());
        for line in 0..=vterm.screen().grid().bottommost_line().0 {
            assert!(vterm.screen().grid()[Line(line)].is_clear());
        }
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn clear_screen_with_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\n\x1b]133;A\x07prompt\r\n$ \x1b]133;B\x07cmd");
        fixture.vterm.collect_changes().unwrap();
        fixture.process_bytes(b"\x1b[2J");

        assert_eq!(vec!["line 1"], fixture.scrollback_rows());
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.screen().grid().bottommost_line().0 {
            assert!(vterm.screen().grid()[Line(line)].is_clear());
        }
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn clear_screen_with_ended_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07clear\r\n\x1b]133;C\x07");
        fixture.vterm.collect_changes().unwrap();
        fixture.process_bytes(b"\x1b[2J");

        assert_eq!(vec!["$ clear"], fixture.scrollback_rows());
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.screen().grid().bottommost_line().0 {
            assert!(vterm.screen().grid()[Line(line)].is_clear());
        }
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn reset_clears_scrollback_without_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");

        // scrollback is initially empty
        assert_eq!(0, fixture.vterm.screen().grid().history_size());

        // reset clears the screen and clears scrollback from Scrolline(0)
        // when there has never been any prompt.
        fixture.handler().reset_state();

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.screen().grid().history_size());
        assert_eq!(Scrolline(3), vterm.screen().scrolline_at_screen_top());
        for line in 0..=vterm.screen().grid().bottommost_line().0 {
            assert!(vterm.screen().grid()[Line(line)].is_clear());
        }

        assert_eq!(
            vec![
                VTermChange::ClearScrollback(Scrolline(0)),
                VTermChange::Reset
            ],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn reset_preserves_scrollback_before_active_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07cmd");
        fixture.vterm.collect_changes().unwrap();
        fixture.process_bytes(b"\x1bc");

        assert_eq!(vec!["line 1"], fixture.scrollback_rows());
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.screen().grid().bottommost_line().0 {
            assert!(vterm.screen().grid()[Line(line)].is_clear());
        }

        assert_eq!(
            vec![
                VTermChange::ClearScrollback(Scrolline(1)),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Reset
            ],
            vterm.collect_changes().unwrap()
        );
        let prompt = fixture
            .vterm
            .current_prompt()
            .expect("prompt should be ended, not removed");
        assert!(prompt.is_ended());
        assert_eq!(prompt.end, Some(Scrolline(1)));
    }

    #[test]
    fn reset_preserves_scrollback_before_ended_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture
            .process_bytes(b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07reset\r\n\x1b]133;C\x07out");
        fixture.vterm.collect_changes().unwrap();
        fixture.process_bytes(b"\x1bc");

        assert_eq!(vec!["line 1", "$ reset"], fixture.scrollback_rows());
        assert_eq!(
            vec![
                VTermChange::ClearScrollback(Scrolline(2)),
                VTermChange::Reset
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        // A subsequent clear scrollback after reset still respects the ended prompt limit.
        fixture.process_bytes(b"\x1b[3J");
        assert_eq!(vec!["line 1", "$ reset"], fixture.scrollback_rows());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn reset_clears_scrollback_when_allowed() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.vterm.set_options(VTermOptions {
            allow_clearing_scrollback: true,
            ..Default::default()
        });

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");
        fixture.process_bytes(b"\x1bc");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.screen().grid().history_size());
        assert_eq!(Scrolline(3), vterm.screen().scrolline_at_screen_top());
        for line in 0..=vterm.screen().grid().bottommost_line().0 {
            assert!(vterm.screen().grid()[Line(line)].is_clear());
        }

        assert_eq!(
            vec![
                VTermChange::ClearScrollback(Scrolline(0)),
                VTermChange::Reset
            ],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn reset_resets_modes() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.process_bytes(
            b"\x1b[?1049h\x1b[?2004h\x1b[>1u\x1b[?1000h\x1b[?25l\x1b[?1004h]\x1b[?1h\x1b=",
        );
        assert_eq!(
            vec![
                VTermChange::KittyKeyboard(true),
                VTermChange::BracketedPaste(true),
                VTermChange::Fullscreen(true),
                VTermChange::Mouse(MouseMode::Click),
                VTermChange::ShowCursor(false),
                VTermChange::ReportFocus(true),
                VTermChange::AppCursor(true),
                VTermChange::AppKeypad(true),
                VTermChange::Prompt(PromptChange::Start(
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        fixture.process_bytes(b"\x1bc");
        assert_eq!(
            vec![
                VTermChange::KittyKeyboard(false),
                VTermChange::BracketedPaste(false),
                VTermChange::Fullscreen(false),
                VTermChange::Mouse(MouseMode::Off),
                VTermChange::ShowCursor(true),
                VTermChange::ReportFocus(false),
                VTermChange::AppCursor(false),
                VTermChange::AppKeypad(false),
                VTermChange::ClearScrollback(Scrolline(0)),
                VTermChange::Prompt(PromptChange::End(Scrolline(0))),
                VTermChange::Reset,
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn reset_preserves_scrollback_larger_than_screen_height() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n\x1b]133;A\x07$ \x1b]133;B\x07cmd",
        );
        fixture.process_bytes(b"\x1bc");

        assert_eq!(
            vec!["line 1", "line 2", "line 3", "line 4", "line 5"],
            fixture.scrollback_rows()
        );
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.screen().grid().bottommost_line().0 {
            assert!(vterm.screen().grid()[Line(line)].is_clear());
        }
    }

    #[test]
    fn reset_in_alt_screen_preserves_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\n\x1b]133;A\x07$ \x1b]133;B\x07vim\r\n\x1b]133;C\x07",
        );
        assert_eq!(vec!["line 1"], fixture.scrollback_rows());

        fixture.process_bytes(b"\x1b[?1049h\x1b[Halt content");
        fixture.process_bytes(b"\x1bc");
        assert!(!fixture.vterm.screen().mode().contains(TermMode::ALT_SCREEN));

        assert_eq!(vec!["line 1", "line 2", "$ vim"], fixture.scrollback_rows());
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.screen().grid().bottommost_line().0 {
            assert!(vterm.screen().grid()[Line(line)].is_clear());
        }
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
                    user_input_start: Some((Scrolline(6), Column(2))),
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
                    user_input_start: Some((Scrolline(4), Column(2))),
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
