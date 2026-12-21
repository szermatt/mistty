use crate::gridext::GridExt;
use crate::parser::Parser;
use crate::parser::osc133::{NewPromptOptions, Osc133Handler, PromptKind};
use crate::vterm::{VTerm, VTermChange};
use alacritty_terminal::event::EventListener;
use alacritty_terminal::term::TermMode;
use alacritty_terminal::term::cell::Flags;
use alacritty_terminal::vte::ansi::{
    self, Attr, ClearMode, Handler, KeyboardModes, KeyboardModesApplyBehavior, ModifyOtherKeys,
    NamedPrivateMode, PrivateMode,
};

pub(crate) struct VTermProcessor {
    parser: Parser,
}

impl VTermProcessor {
    pub(crate) fn new() -> Self {
        Self {
            parser: Parser::new(),
        }
    }

    /// Update the terminal and processor state from the given terminal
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
        self.parser.process_bytes(&mut handler, bytes);
        handler.flush_events();
    }

    #[cfg(test)]
    pub(crate) fn process_bytes_ignore_events(&mut self, vterm: &mut VTerm, bytes: &[u8]) {
        use alacritty_terminal::event::Event;

        struct IgnoreEvents {}
        impl EventListener for IgnoreEvents {
            fn send_event(&self, _event: Event) {}
        }

        self.process_bytes(vterm, bytes, IgnoreEvents {})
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
pub(super) struct HandlerProxy<'a, L: EventListener> {
    vterm: &'a mut VTerm,

    listener: L,
}

impl<'a, L: EventListener> HandlerProxy<'a, L> {
    pub(super) fn new(vterm: &'a mut VTerm, listener: L) -> Self {
        Self { vterm, listener }
    }

    fn flush_events(&mut self) {
        for ev in self.vterm.screen.collect_accumulated_events() {
            self.listener.send_event(ev);
        }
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
                self.vterm
                    .screen
                    .inner_mut()
                    .terminal_attribute(Attr::CancelBold);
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
        self.vterm
            .screen
            .inner_mut()
            .identify_terminal(intermediate);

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
                    self.vterm.clear_scrollback();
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
        self.vterm.clear_scrollback();

        let screen_top = self.vterm.screen.scrolline_at_screen_top();
        let saved_rows = self.vterm.screen.take_history();

        self.vterm.reset_prompts(screen_top);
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
        self.vterm
            .screen
            .inner_mut()
            .set_scrolling_region(top, bottom);
    }

    fn set_keypad_application_mode(&mut self) {
        self.vterm.screen.inner_mut().set_keypad_application_mode();
    }

    fn unset_keypad_application_mode(&mut self) {
        self.vterm
            .screen
            .inner_mut()
            .unset_keypad_application_mode();
    }

    fn set_active_charset(&mut self, index: ansi::CharsetIndex) {
        self.vterm.screen.inner_mut().set_active_charset(index);
    }

    fn configure_charset(&mut self, index: ansi::CharsetIndex, charset: ansi::StandardCharset) {
        self.vterm
            .screen
            .inner_mut()
            .configure_charset(index, charset);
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
        self.vterm
            .screen
            .inner_mut()
            .clipboard_store(clipboard, base64);

        self.flush_events();
    }

    fn clipboard_load(&mut self, clipboard: u8, terminator: &str) {
        self.vterm
            .screen
            .inner_mut()
            .clipboard_load(clipboard, terminator);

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
        self.vterm
            .screen
            .inner_mut()
            .push_keyboard_mode(if mode.is_empty() {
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
        self.vterm
            .screen
            .inner_mut()
            .set_scp(char_path, update_mode);
    }

    /// OSC 7
    fn set_cwd(&mut self, url: Option<&str>) {
        self.vterm.record(VTermChange::Cwd(url.map(str::to_string)));
    }
}

impl<'a, L: EventListener> Osc133Handler for HandlerProxy<'a, L> {
    fn new_prompt(&mut self, options: &NewPromptOptions) {
        self.vterm.new_prompt(options);
    }

    fn mark_prompt_start(&mut self, kind: Option<PromptKind>) {
        self.vterm.mark_prompt_start(kind);
    }

    fn user_input_start(&mut self) {
        self.vterm.user_input_start();
    }

    fn command_start(&mut self, cmdline: Option<String>) {
        self.vterm.command_start(cmdline);
    }

    fn command_finished(&mut self, exit_code: Option<i32>) {
        self.vterm.command_finished(exit_code);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::types::Scrolline;
    use crate::vterm::VTermOptions;
    use crate::vterm::changes::MouseMode;
    use crate::vterm::prompt::{PromptChange, PromptSource};
    use crate::vterm::testing::Fixture;
    use alacritty_terminal::grid::Dimensions;
    use alacritty_terminal::index::Line;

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
        assert!(vterm.current_prompt().is_some());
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
        assert_eq!(None, vterm.current_prompt());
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
                    1,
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
}
