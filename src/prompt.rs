use crate::{decode, gridext::RowExt, types::Scrolline, vterm::VTerm};
use alacritty_terminal::{
    grid::{Dimensions, Row},
    index::{Column, Line, Point},
    term::{
        TermMode,
        cell::{Cell, Flags},
    },
    vte::ansi,
};
use emacs::{IntoLisp, Result, Value};

emacs::use_functions! {
    append_fn => "append"
}

emacs::use_symbols! {
    osc133_sym => "osc133"
    regexp_sym => "regexp"
    start_prompt_sym => "start-prompt"
    end_prompt_sym => "end-prompt"
    update_prompt_sym => "update-prompt"
    command_finished_sym => "command-finished"
    bracketed_paste_sym => "bracketed-paste"
    line_sym => "line"
    multiline_sym => "multiline"
    vertical_sym => "vertical"
    click_sym => "click"
    colon_end => ":end"
    colon_user_input_start => ":user-input-start"
    colon_cmdline => ":cmdline"
    colon_movement_type => ":movement-type"
    colon_left_key => ":left-key"
    colon_right_key => ":right-key"
}

#[derive(PartialEq, Eq, Debug)]
pub(crate) enum PromptChange {
    /// Report a new prompt prompt start. Existing prompt is archived.
    Start(PromptSource, Scrolline),

    /// Report a prompt start. Existing prompt is replaced.
    StartOrReplace(PromptSource, Scrolline),

    /// End the current prompt, identified by its id.
    End(Scrolline),

    /// Update the current prompt, identified by its id.
    Update(PromptOptions),

    /// Report that the current command has finished and at what
    /// scrolline. The command line can be retrieved from the previous
    /// prompt, now ended.
    CommandFinished(Option<u8>, Scrolline),
}
#[derive(PartialEq, Eq, Debug, Copy, Clone)]
pub(crate) enum MovementType {
    /// move left and right, on a single line
    Line,
    /// move left and right, including through lines
    Multiline,
    /// move left, right, up, or down
    Vertical,
    /// to move the cursor, emit SGR click with terminal coordinates
    Click,
}

#[derive(PartialEq, Eq, Debug, Default)]
pub(crate) struct PromptOptions {
    /// Position of the start of user input within the prompt.
    pub(crate) user_input_start: Option<(Scrolline, Column)>,

    /// The final command-line, as reported by the shell.
    pub(crate) cmdline: Option<String>,

    /// Movement type requested by the shell for this prompt.
    pub(crate) movement_type: Option<MovementType>,

    /// Sequence to send to the app for moving left
    pub(crate) left_key: Option<String>,

    /// Sequence to send to the app for moving right
    pub(crate) right_key: Option<String>,
}

impl PromptOptions {
    /// Apply changes from another instances to the current one.
    ///
    /// Values that are not None from the other instance override the
    /// current values.
    fn apply(&mut self, other: &PromptOptions) {
        if other.user_input_start.is_some() {
            self.user_input_start = other.user_input_start;
        }
        if other.cmdline.is_some() {
            self.cmdline = other.cmdline.clone();
        }
        if other.movement_type.is_some() {
            self.movement_type = other.movement_type;
        }
        if other.left_key.is_some() {
            self.left_key = other.left_key.clone();
        }
        if other.right_key.is_some() {
            self.right_key = other.right_key.clone();
        }
    }
}

impl<'e> IntoLisp<'e> for PromptOptions {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        (&self).into_lisp(env)
    }
}
impl<'e> IntoLisp<'e> for &PromptOptions {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        let nil = ().into_lisp(env)?;
        env.call(
            append_fn,
            (
                if let Some((scrolline, col)) = &self.user_input_start {
                    env.list((colon_user_input_start, env.cons(scrolline, col.0)?))?
                } else {
                    nil
                },
                if let Some(cmdline) = &self.cmdline {
                    env.list((colon_cmdline, cmdline))?
                } else {
                    nil
                },
                if let Some(movement_type) = &self.movement_type {
                    env.list((colon_movement_type, *movement_type))?
                } else {
                    nil
                },
                if let Some(left_key) = &self.left_key {
                    env.list((colon_left_key, left_key))?
                } else {
                    nil
                },
                if let Some(right_key) = &self.right_key {
                    env.list((colon_right_key, right_key))?
                } else {
                    nil
                },
            ),
        )
    }
}

impl<'e> IntoLisp<'e> for MovementType {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        Ok(match self {
            MovementType::Line => line_sym,
            MovementType::Multiline => multiline_sym,
            MovementType::Vertical => vertical_sym,
            MovementType::Click => click_sym,
        }
        .bind(env))
    }
}

impl<'e> IntoLisp<'e> for PromptChange {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        match self {
            PromptChange::Start(source, start) => {
                env.list((start_prompt_sym, source, start, false))
            }
            PromptChange::StartOrReplace(source, start) => {
                env.list((start_prompt_sym, source, start, true))
            }
            PromptChange::End(end) => env.list((end_prompt_sym, end)),
            PromptChange::Update(opts) => env.cons(update_prompt_sym, opts),
            PromptChange::CommandFinished(exit_status, scrolline) => {
                env.list((command_finished_sym, exit_status, scrolline))
            }
        }
    }
}

/// Prompt source, ordered from less to most trustworthy.
#[derive(Copy, Clone, PartialEq, Eq, Debug, PartialOrd, Ord)]
pub(crate) enum PromptSource {
    Regexp,
    BracketedPaste,
    Osc133,
}

impl<'e> IntoLisp<'e> for PromptSource {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        match self {
            PromptSource::BracketedPaste => Ok(bracketed_paste_sym.bind(env)),
            PromptSource::Osc133 => Ok(osc133_sym.bind(env)),
            PromptSource::Regexp => Ok(regexp_sym.bind(env)),
        }
    }
}

pub(crate) struct PromptDetector {
    /// Scrolline at which the last PROMPT_SP hack was seen. This is
    /// the line below the one PROMPT_SP sign would be seen.
    last_prompt_sp: Scrolline,

    /// Number of consecutive spaces detected and the position right
    /// after the last of these spaces.
    spaces: Option<(usize, Point)>,

    /// Detected prompts, from the most ancient to the most recent.
    ///
    /// Add new prompts using PromptDetector::push.
    changes: Vec<PromptChange>,

    /// Current prompt.
    ///
    /// May be inactive. Check Prompt.end.
    current: Option<Prompt>,
}

/// Keep track of the current prompt.
#[derive(PartialEq, Eq, Debug)]
pub(crate) struct Prompt {
    pub(crate) start: Scrolline,
    pub(crate) end: Option<Scrolline>,
    pub(crate) source: PromptSource,
    pub(crate) options: PromptOptions,
}

impl Prompt {
    pub(crate) fn is_active(&self) -> bool {
        self.end.is_none()
    }

    pub(crate) fn is_ended(&self) -> bool {
        self.end.is_some()
    }
}

impl PromptDetector {
    pub(crate) fn new() -> Self {
        PromptDetector {
            changes: vec![],
            last_prompt_sp: Scrolline(0),
            spaces: None,
            current: None,
        }
    }

    /// Return the scrolline that marks the beginning of the current
    /// prompt or output.
    pub(crate) fn scrollback_boundary(&self) -> Scrolline {
        self.current_prompt()
            .map(|p| p.end.unwrap_or(p.start))
            .unwrap_or(Scrolline(0))
    }

    /// Return details about the current prompt
    pub(crate) fn current_prompt(&self) -> Option<&Prompt> {
        self.current.as_ref()
    }

    pub(crate) fn has_active_prompt(&self) -> bool {
        self.current.as_ref().is_some_and(|p| p.is_active())
    }

    /// Return the prompts that were detected since last collected.
    pub(crate) fn collect(&mut self) -> Vec<PromptChange> {
        std::mem::take(&mut self.changes)
    }

    /// Start a regexp prompt and make it current, return true if a
    /// prompt was created.
    ///
    /// The change will *not* be reported in the next call to
    /// [PromptDetector::collect].
    pub(crate) fn start_regexp_prompt(&mut self, vterm: &mut VTerm, start: Scrolline) -> bool {
        if self.has_active_prompt() {
            return false;
        }

        self.set_current(vterm, PromptSource::Regexp, start);

        true
    }

    /// End a regexp prompt.
    ///
    /// The change will *not* be reported in the next call to
    /// [PromptDetector::collect].
    pub(crate) fn end_regexp_prompt(&mut self, vterm: &mut VTerm) {
        if let Some(prompt) = &mut self.current
            && prompt.source == PromptSource::Regexp
            && prompt.is_active()
        {
            let end = prompt.start + 1;
            prompt.end = Some(end);
            vterm.track_modifications_above(end);
        }
    }

    /// Add a new prompt and update `last_prompt_scrolline`.
    fn push(&mut self, prompt: PromptChange) {
        self.changes.push(prompt);
    }

    /// Track consecutive spaces to detect a possible PROMPT_SP hack.
    ///
    /// `before` and `after` are the cursor positions right before and
    /// right after the space was written to the terminal.
    pub(crate) fn report_char(&mut self, c: char, before: Point, after: Point) {
        if c == ' ' {
            if let Some((count, prev_after)) = &mut self.spaces
                && *prev_after == before
            {
                *count += 1;
                *prev_after = after;
            } else {
                self.spaces = Some((1, after));
            }
        } else if self.spaces.is_some() {
            self.spaces = None;
        }
    }

    /// Handle a carriage return, detecting a possible PROMPT_SP hack.
    ///
    /// If a hack is detected, this function cleans up the terminal
    /// after a trick used to detect output that doesn't end in a
    /// newline is called prompt sp. That trick consists of outputing
    /// an optional end-of-line marker, then columns-1 spaces and a
    /// CR. If we end up still on the same line, the output ended with
    /// a NL and the whole line, and the marker, is then overwritten.
    /// If we end up on another line due to line wrap, the previous
    /// line and the marker stay in the previous line.
    ///
    /// This results in a continuation line that shouldn't be
    /// continued and a large number of newlines, both of which will
    /// look bad when they enter scrollback.
    ///
    /// To work around it, this call transform the fake newline into a
    /// real one and marks the spaces at the end of the previous line
    /// as blank.
    ///
    /// The cursor should be at the position where the CR is called in
    /// the prompt-sp sequence, but before it is added.
    pub(crate) fn report_carriage_return(&mut self, vterm: &mut VTerm) {
        let Some((seen_spaces, after)) = self.spaces.take() else {
            return;
        };
        if after != vterm.grid().cursor.point
            || vterm.mode().contains(TermMode::ALT_SCREEN)
            || seen_spaces < (vterm.columns() - 1)
        {
            return;
        }

        cleanup_prompt_sp(vterm);

        self.last_prompt_sp = vterm.scrolline_at_cursor();
    }

    /// React to bracketed paste being set or unset.
    pub(crate) fn set_bracketed_paste(&mut self, vterm: &mut VTerm, value: bool) {
        if value && !vterm.mode().intersects(TermMode::BRACKETED_PASTE) {
            let (mut start, column) = vterm.scrolline_position_at_cursor();

            // Handle the ZSH case, where BRACKETED_PASTE is turned on
            // where user input is expected and not at the beginning of
            // the prompt, like Bash or Fish.
            if self.last_prompt_sp < start && (start - self.last_prompt_sp) <= 2 && column.0 > 0 {
                start = self.last_prompt_sp;
            }

            self.report_prompt(vterm, PromptSource::BracketedPaste, start);
            return;
        }
        if !value && vterm.mode().intersects(TermMode::BRACKETED_PASTE) {
            let (at_cursor, cursor_column) = vterm.scrolline_position_at_cursor();
            let end = if cursor_column.0 == 0 {
                at_cursor
            } else {
                at_cursor + 1
            };
            self.end_prompt(vterm, PromptSource::BracketedPaste, end);
        }
    }

    pub(crate) fn osc133_prompt_start(&mut self, vterm: &mut VTerm, args: ansi::KeyValueArgs<'_>) {
        if vterm.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        let start = vterm.scrolline_at_cursor();
        self.report_prompt(vterm, PromptSource::Osc133, start);
        if Some("1") == args.get("click_events") {
            // kitty extension, from https://sw.kovidgoyal.net/kitty/shell-integration/#notes-for-shell-developers
            // click_events=2 is not supported here
            self.update_prompt(PromptOptions {
                movement_type: Some(MovementType::Click),
                ..PromptOptions::default()
            });
        } else if Some("1") == args.get("special_key") {
            // also a kitty extension
            self.update_prompt(PromptOptions {
                movement_type: Some(MovementType::Multiline),
                right_key: Some("\x1b[1u".to_string()),
                left_key: Some("\x1b[1;1u".to_string()),
                ..PromptOptions::default()
            });
        } else {
            // From https://gitlab.freedesktop.org/Per_Bothner/specifications/-/blob/master/proposals/semantic-prompts.md
            match args.get("cl") {
                Some("line") => self.update_prompt(PromptOptions {
                    movement_type: Some(MovementType::Line),
                    ..PromptOptions::default()
                }),
                Some("m") => self.update_prompt(PromptOptions {
                    movement_type: Some(MovementType::Multiline),
                    ..PromptOptions::default()
                }),
                Some("v") | Some("w") => self.update_prompt(PromptOptions {
                    movement_type: Some(MovementType::Vertical),
                    ..PromptOptions::default()
                }),
                _ => {}
            }
        }
    }

    pub(crate) fn osc133_command_start(&mut self, vterm: &VTerm) {
        if vterm.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        if self.has_active_prompt() {
            self.update_prompt(PromptOptions {
                user_input_start: Some(vterm.scrolline_position_at_cursor()),
                ..PromptOptions::default()
            });
        }
    }

    /// Handle OSC 133 C
    pub(crate) fn osc133_command_executed(
        &mut self,
        vterm: &mut VTerm,
        args: ansi::KeyValueArgs<'_>,
    ) {
        if vterm.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        if self.has_active_prompt() {
            if let Some(s) = args.get("cmdline_url")
                && let Ok(decoded) = percent_encoding::percent_decode_str(s).decode_utf8()
            {
                self.update_prompt(PromptOptions {
                    cmdline: Some(decoded.to_string()),
                    ..PromptOptions::default()
                });
            } else if let Some(s) = args.get("cmdline")
                && let Some(decoded) = decode::bash_printf_q(s)
            {
                self.update_prompt(PromptOptions {
                    cmdline: Some(decoded.to_string()),
                    ..PromptOptions::default()
                });
            }
        }
        self.osc133_command_end(vterm);
    }

    pub(crate) fn osc133_command_finished(&mut self, vterm: &mut VTerm, exit_status: Option<u8>) {
        if vterm.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        self.push(PromptChange::CommandFinished(
            exit_status,
            vterm.scrolline_at_cursor(),
        ));
        self.osc133_command_end(vterm);
    }

    pub(crate) fn osc133_command_end(&mut self, vterm: &mut VTerm) {
        if vterm.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        let end = vterm.scrolline_at_cursor();
        self.end_prompt(vterm, PromptSource::Osc133, end);
    }

    fn report_prompt(&mut self, vterm: &mut VTerm, source: PromptSource, start: Scrolline) {
        self.current.take_if(|p| p.is_ended());
        match &mut self.current {
            None => {
                // Create new
                self.set_current(vterm, source, start);
                self.push(PromptChange::Start(source, start));
            }
            Some(current) if current.source < source => {
                // Overwrite
                current.source = source;
                current.start = start;
                self.push(PromptChange::StartOrReplace(source, start));
            }
            Some(current) if current.source == source && start > current.start => {
                // Replace
                self.push(PromptChange::End(start));

                self.set_current(vterm, source, start);
                self.push(PromptChange::Start(source, start));
            }
            _ => {} // Ignore
        }
    }

    fn set_current(&mut self, vterm: &mut VTerm, source: PromptSource, start: Scrolline) {
        self.current = Some(Prompt {
            source,
            start,
            end: None,
            options: PromptOptions::default(),
        });
        vterm.track_modifications_above(start);
    }

    fn update_prompt(&mut self, options: PromptOptions) {
        if let Some(current) = &mut self.current
            && current.is_active()
        {
            current.options.apply(&options);
            self.push(PromptChange::Update(options));
        }
    }

    fn end_prompt(&mut self, vterm: &mut VTerm, source: PromptSource, mut end: Scrolline) {
        if let Some(prompt) = &mut self.current
            && prompt.is_active()
            && prompt.source == source
        {
            if prompt.start == end {
                end += 1;
            }
            prompt.end = Some(end);
            self.push(PromptChange::End(end));
            vterm.track_modifications_above(end);
        }
    }

    /// End any active prompt. This is called when the terminal is reset.
    pub(crate) fn reset(&mut self, end: Scrolline) {
        self.spaces = None;
        if let Some(prompt) = &mut self.current
            && prompt.is_active()
        {
            prompt.end = Some(end);
            self.push(PromptChange::End(end));
        }
    }
}

/// Cleanup after a shell's PROMPT-SP hack.
///
/// This change marks the spaces issued by the hack as blank, so as not to
/// confuse the display.
pub(crate) fn cleanup_prompt_sp(vterm: &mut VTerm) {
    let grid = vterm.grid_mut();
    let cursor_line = grid.cursor.point.line;
    if cursor_line == Line(0) {
        return;
    }

    let cursor_col = grid.cursor.point.column;
    let last_column = grid.last_column();
    let mut damaged_prev_line = false;
    let prev_line: Line = cursor_line - 1;
    if cursor_col != last_column {
        let prev_row = &mut grid[prev_line];
        if prev_row.is_wrapped() {
            prev_row[last_column].flags.remove(Flags::WRAPLINE);
            blank_trailing(prev_row);
            damaged_prev_line = true;
        }
    }

    let row = &mut grid[cursor_line];
    blank_trailing(row);

    vterm.add_damage(cursor_line);
    if damaged_prev_line {
        vterm.add_damage(prev_line);
    }
}

fn blank_trailing(row: &mut Row<Cell>) {
    for col in (0..row.len()).rev() {
        let col = Column(col);
        let cell = &mut row[col];
        if cell.c != ' ' {
            break;
        }
        cell.flags.set(Flags::DIM, false);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::testing;
    use crate::vterm::{VTerm, VTermChange, VTermOptions, VTermProcessor};

    struct Fixture {
        vterm: VTerm,
        processor: VTermProcessor,
    }

    impl Fixture {
        fn setup() -> Self {
            let vterm = VTerm::new(20, 10, VTermOptions::default());
            let processor = VTermProcessor::new();
            Self { vterm, processor }
        }

        fn process_bytes(&mut self, bytes: &[u8]) {
            self.processor
                .process_bytes_ignore_events(&mut self.vterm, bytes);
        }

        fn row_to_string(&self, line: Line) -> String {
            testing::row_to_string(&self.vterm.grid()[line])
        }
    }

    #[test]
    fn prompt_source_precedence() {
        assert!(PromptSource::Regexp < PromptSource::BracketedPaste);
        assert!(PromptSource::BracketedPaste < PromptSource::Osc133);
    }

    #[test]
    fn fix_prompt_sp_full_line() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes("text\r\n⏎                   \r$ ".as_bytes());

        assert_eq!("$ ", fixture.row_to_string(Line(1)));
    }

    #[test]
    fn fix_prompt_sp_split_line() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes("text⏎                   \r$ ".as_bytes());

        assert_eq!("text⏎", fixture.row_to_string(Line(0)));
        assert_eq!("$ ", fixture.row_to_string(Line(1)));
    }

    #[test]
    fn fix_prompt_sp_split_across_byte_arrays() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes("text⏎          ".as_bytes());
        fixture.process_bytes("         ".as_bytes());
        fixture.process_bytes("\r$ ".as_bytes());

        assert_eq!("text⏎", fixture.row_to_string(Line(0)));
        assert_eq!("$ ", fixture.row_to_string(Line(1)));
    }

    #[test]
    fn fix_multiple_prompt_sp() {
        let mut fixture = Fixture::setup();
        // This test cover the case where multiple prompt_sp are
        // processed in the same byte array.
        fixture.process_bytes(
            "ok⏎                   \r$ echo ok\nok⏎                   \r$ ".as_bytes(),
        );

        assert_eq!("ok⏎", fixture.row_to_string(Line(0)));
        assert_eq!("$ echo ok", fixture.row_to_string(Line(1)));
        assert_eq!("ok⏎", fixture.row_to_string(Line(2)));
        assert_eq!("$ ", fixture.row_to_string(Line(3)));
    }

    #[test]
    fn detect_bracketed_paste() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b[?2004h$ ");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b[?2004l");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b[?2004h$ ");

        assert_eq!("$ echo ok", fixture.row_to_string(Line(0)));
        assert_eq!("ok", fixture.row_to_string(Line(1)));
        assert_eq!("$ ", fixture.row_to_string(Line(2)));

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(0)),
                PromptChange::End(Scrolline(1)),
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(2)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_bracketed_paste_after_prompt_sp() {
        // This is what happens with zsh: first a prompt_sp, then the
        // prompt, and then, just before user input is expected,
        // bracketed paste is turned on. There is of course no
        // prompt_sp before the first prompt.
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"$ \x1b[?2004h");
        fixture.process_bytes(b"echo ok");
        fixture.process_bytes(b"\x1b[?2004l\r\n");
        fixture.process_bytes(b"ok\r\n#                   \r$ ");
        fixture.process_bytes(b"\x1b[?2004h");

        assert_eq!("$ echo ok", fixture.row_to_string(Line(0)));
        assert_eq!("ok", fixture.row_to_string(Line(1)));
        assert_eq!("$ ", fixture.row_to_string(Line(2)));

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(0)),
                PromptChange::End(Scrolline(1)),
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(2)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_bracketed_paste_after_prompt_sp_multiline() {
        // This is what happens with zsh: first a prompt_sp, then the
        // prompt, and then, just before user input is expected,
        // bracketed paste is turned on. There is of course no
        // prompt_sp before the first prompt.
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"prompt\r\n$ \x1b[?2004h");
        fixture.process_bytes(b"echo ok");
        fixture.process_bytes(b"\x1b[?2004l\r\n");
        fixture.process_bytes(b"ok\r\n#                   \rprompt\r\n$ ");
        fixture.process_bytes(b"\x1b[?2004h");

        assert_eq!("prompt", fixture.row_to_string(Line(0)));
        assert_eq!("$ echo ok", fixture.row_to_string(Line(1)));
        assert_eq!("ok", fixture.row_to_string(Line(2)));
        assert_eq!("prompt", fixture.row_to_string(Line(3)));
        assert_eq!("$ ", fixture.row_to_string(Line(4)));

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(0)),
                PromptChange::End(Scrolline(2)),
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(3)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_bracketed_paste_end_before_nl() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b[?2004h$ ");
        fixture.process_bytes(b"echo ok");
        // bracketed pasted is ended before the final newline of the
        // prompt is sent.
        fixture.process_bytes(b"\x1b[?2004l\r\n");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b[?2004h$ ");

        assert_eq!("$ echo ok", fixture.row_to_string(Line(0)));
        assert_eq!("ok", fixture.row_to_string(Line(1)));
        assert_eq!("$ ", fixture.row_to_string(Line(2)));

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(0)),
                PromptChange::End(Scrolline(1)),
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(2)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_bracketed_paste_multiline() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b[?2004hmyprompt\r\n> ");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b[?2004l");
        fixture.process_bytes(b"ok\r\n");

        assert_eq!("myprompt", fixture.row_to_string(Line(0)));
        assert_eq!("> echo ok", fixture.row_to_string(Line(1)));
        assert_eq!("ok", fixture.row_to_string(Line(2)));

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(0)),
                PromptChange::End(Scrolline(2)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_bracketed_paste_in_alt_screen() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\n$ ");

        fixture.process_bytes(b"\x1b[?1049h"); // alt_screen on
        fixture.process_bytes(b"\x1b[?2004h"); // bracketed paste on
        fixture.process_bytes(b"\x1b[?2004l"); // bracketed paste off

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(3)),
                PromptChange::End(Scrolline(4)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_bracketed_paste_close_in_alt_screen_uses_main_cursor() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b[?2004h$ echo ok\r\n");

        fixture.process_bytes(b"\x1b[?1049h"); // alt screen on
        fixture.process_bytes(b"a\r\n");
        fixture.process_bytes(b"b\r\n");
        fixture.process_bytes(b"c\r\n");
        fixture.process_bytes(b"d\r\n");
        fixture.process_bytes(b"\x1b[?2004l"); // bracketed paste off

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(0)),
                // Only the position on the main screen matter, not
                // the position on the alt screen.
                PromptChange::End(Scrolline(1)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b]133;C\x07");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b]133;D;0\x07");
        fixture.process_bytes(b"\x1b]133;A\x1b\\$ \x1b]133;B\x1b\\");

        assert_eq!("$ echo ok", fixture.row_to_string(Line(0)));
        assert_eq!("ok", fixture.row_to_string(Line(1)));
        assert_eq!("$ ", fixture.row_to_string(Line(2)));

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
                PromptChange::CommandFinished(Some(0), Scrolline(2)),
                PromptChange::Start(PromptSource::Osc133, Scrolline(2)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(2), Column(2))),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_multiline() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07myprompt\r\n> \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b]133;C\x07");

        assert_eq!("myprompt", fixture.row_to_string(Line(0)));
        assert_eq!("> echo ok", fixture.row_to_string(Line(1)));

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(2)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_replace_unended_prompt() {
        let mut fixture = Fixture::setup();
        // First prompt starts on line 0, never ended with C or D (e.g. Ctrl-C)
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07^C\r\n");
        // Duplicate A on the same line is ignored, A on a new line replaces prompt 1
        fixture.process_bytes(b"\x1b]133;A\x07\x1b]133;A\x07$ \x1b]133;B\x07");

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
                PromptChange::Start(PromptSource::Osc133, Scrolline(1)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_created_before_bracketed_paste() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07myprompt\r\n$ \x1b]133;B\x07\x1b[?2004h");
        fixture.process_bytes(b"echo ok\x1b[?2004l\r\n");
        fixture.process_bytes(b"\x1b]133;C\x07");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b]133;D\x07");

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(2)),
                PromptChange::CommandFinished(None, Scrolline(3)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_overwrites_bracketed_paste() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b[?2004hmyprompt\r\n\x1b]133;A\x07$ \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\x1b[?2004l\r\n");
        fixture.process_bytes(b"\x1b]133;C\x07");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b]133;D\x07");

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::BracketedPaste, Scrolline(0)),
                PromptChange::StartOrReplace(PromptSource::Osc133, Scrolline(1)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(2)),
                PromptChange::CommandFinished(None, Scrolline(3)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_click_events() {
        let mut fixture = Fixture::setup();
        assert_eq!(None, fixture.processor.current_prompt());

        // Start prompt with click_events=1
        fixture.process_bytes(b"\x1b]133;A;click_events=1\x07$ \x1b]133;B\x07");

        // click_events preserved after user_input_start
        let prompt = fixture
            .processor
            .current_prompt()
            .expect("should have current prompt");
        assert_eq!(prompt.source, PromptSource::Osc133);
        assert_eq!(prompt.start, Scrolline(0));
        assert_eq!(prompt.options.movement_type, Some(MovementType::Click));
        assert_eq!(
            prompt.options.user_input_start,
            Some((Scrolline(0), Column(2)))
        );

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Click),
                    ..PromptOptions::default()
                }),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );

        fixture.process_bytes(b"\x1b]133;C;cmdline_url=echo%20ok\x07echo ok\r\n\x1b]133;D\x07");
        let ended = fixture
            .processor
            .current_prompt()
            .expect("ended prompt should be kept");
        assert!(ended.is_ended());
        assert!(!ended.is_active());
        assert_eq!(ended.end, Some(Scrolline(1)));
        assert_eq!(
            vec![
                PromptChange::Update(PromptOptions {
                    cmdline: Some("echo ok".to_string()),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
                PromptChange::CommandFinished(None, Scrolline(1)),
            ],
            fixture.processor.collect_prompt_changes()
        );

        // new prompt
        fixture.process_bytes(b"\x1b]133;A;click_events=1\x07$ ");
        assert_eq!(
            Some(MovementType::Click),
            fixture
                .processor
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );

        // Replacing unended prompt on a new line with one without click_events
        fixture.process_bytes(b"\r\n\x1b]133;A\x07$ ");
        assert_eq!(
            None,
            fixture
                .processor
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );

        // Starting a prompt with click_events=0 on a new line
        fixture.process_bytes(b"\r\n\x1b]133;A;click_events=0\x07$ ");
        assert_eq!(
            None,
            fixture
                .processor
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );
    }

    #[test]
    fn detect_osc133_special_key() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A;special_key=1\x07$ \x1b]133;B\x07");

        let prompt = fixture
            .processor
            .current_prompt()
            .expect("should have current prompt");
        assert_eq!(prompt.options.movement_type, Some(MovementType::Multiline));
        assert_eq!(prompt.options.left_key.as_deref(), Some("\x1b[1;1u"));
        assert_eq!(prompt.options.right_key.as_deref(), Some("\x1b[1u"));
        assert_eq!(
            prompt.options.user_input_start,
            Some((Scrolline(0), Column(2)))
        );

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Multiline),
                    left_key: Some("\x1b[1;1u".to_string()),
                    right_key: Some("\x1b[1u".to_string()),
                    ..PromptOptions::default()
                }),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cl_line() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\x1b]133;A;cl=line\x07$ ");
        assert_eq!(
            Some(MovementType::Line),
            fixture
                .processor
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );
        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Line),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cl_multiline() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\r\n\x1b]133;A;cl=m\x07$ ");
        assert_eq!(
            Some(MovementType::Multiline),
            fixture
                .processor
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );
        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(1)),
                PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Multiline),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cl_vertical() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\r\n\x1b]133;A;cl=v\x07$ ");
        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(1)),
                PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Vertical),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cl_w() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\r\n\x1b]133;A;cl=w\x07$ ");
        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(1)),
                PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Vertical),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_ignore_unsupported_cl() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\r\n\x1b]133;A;cl=unknown\x07$ ");
        assert_eq!(
            None,
            fixture
                .processor
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );
    }

    #[test]
    fn detect_osc133_movement_type_prefer_click() {
        let mut fixture = Fixture::setup();

        // click_events=1 takes precedence over special_key=1 and cl=v
        fixture.process_bytes(b"\x1b]133;A;click_events=1;special_key=1;cl=v\x07$ ");
        let prompt = fixture.processor.current_prompt().unwrap();
        assert_eq!(prompt.options.movement_type, Some(MovementType::Click));
        assert_eq!(prompt.options.left_key, None);
        assert_eq!(prompt.options.right_key, None);
    }

    #[test]
    fn detect_osc133_ignores_alt_screen() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b[?1049h");
        assert!(fixture.vterm.mode().contains(TermMode::ALT_SCREEN));

        fixture.process_bytes(
            b"\x1b]133;A;click_events=1\x07$ \x1b]133;B\x07echo ok\r\n\x1b]133;C\x07",
        );
        assert!(!fixture.vterm.mode().contains(TermMode::MOUSE_REPORT_CLICK));
        assert_eq!(
            Vec::<PromptChange>::new(),
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cmdline() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline_url=echo%20ok\x07");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b]133;D\x07");

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::Update(PromptOptions {
                    cmdline: Some("echo ok".to_string()),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
                PromptChange::CommandFinished(None, Scrolline(2)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cmdline_percent_encoded_utf8() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        fixture.process_bytes(b"echo\r\n");
        fixture.process_bytes(
            b"\x1b]133;C;cmdline_url=echo%20%22hello%20%E4%B8%96%E7%95%8C%22%0A%25\x07",
        );

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::Update(PromptOptions {
                    cmdline: Some("echo \"hello 世界\"\n%".to_string()),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cmdline_invalid_utf8_and_no_prompt() {
        let mut fixture = Fixture::setup();
        // No active prompt: cmdline_url is ignored.
        fixture.process_bytes(b"\x1b]133;C;cmdline_url=echo%20ok\x07");
        assert_eq!(
            Vec::<PromptChange>::new(),
            fixture.processor.collect_prompt_changes()
        );

        // Invalid UTF-8 in cmdline_url: cmdline update is skipped, prompt still ends.
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline_url=%FF\x07");
        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cmdline_bash_q() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=echo\\ ok\x07");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b]133;D\x07");

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::Update(PromptOptions {
                    cmdline: Some("echo ok".to_string()),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
                PromptChange::CommandFinished(None, Scrolline(2)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cmdline_bash_q_decode() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(
            b"\x1b]133;C;cmdline=$'echo \"hello \\344\\270\\226\\347\\225\\214\"\\n%'\x07",
        );

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::Update(PromptOptions {
                    cmdline: Some("echo \"hello 世界\"\n%".to_string()),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cmdline_bash_q_empty() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=''\x07");

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::Update(PromptOptions {
                    cmdline: Some(String::new()),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cmdline_url_preferred_over_cmdline() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=from\\ q;cmdline_url=from%20url\x07");

        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::Update(PromptOptions {
                    cmdline: Some("from url".to_string()),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_osc133_cmdline_bash_q_invalid_and_no_prompt() {
        let mut fixture = Fixture::setup();
        // No active prompt: cmdline is ignored.
        fixture.process_bytes(b"\x1b]133;C;cmdline=echo\\ ok\x07");
        assert_eq!(
            Vec::<PromptChange>::new(),
            fixture.processor.collect_prompt_changes()
        );

        // Invalid UTF-8 in cmdline: cmdline update is skipped, prompt still ends.
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=$'\\377'\x07");
        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(1)),
            ],
            fixture.processor.collect_prompt_changes()
        );

        // Unterminated quote in cmdline: cmdline update is skipped, prompt still ends.
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=$'unterminated\x07");
        assert_eq!(
            vec![
                PromptChange::Start(PromptSource::Osc133, Scrolline(1)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                }),
                PromptChange::End(Scrolline(2)),
            ],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn move_change_up() -> Result<()> {
        let mut fixture = Fixture::setup();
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
                PromptChange::Start(PromptSource::Osc133, Scrolline(5)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(6), Column(2))),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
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
        let mut fixture = Fixture::setup();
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
                PromptChange::Start(PromptSource::Osc133, Scrolline(3)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(4), Column(2))),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );

        // Modifications detected on line 4/scrolline 2
        fixture.process_bytes(b"\x1b[5;5H!");

        assert_eq!(
            vec![VTermChange::Modified(Scrolline(2)),],
            fixture.vterm.collect_changes()?
        );

        Ok(())
    }

    #[test]
    fn regexp_prompt_start_and_end() {
        let mut fixture = Fixture::setup();

        let mut detector = PromptDetector::new();
        assert_eq!(None, detector.current_prompt());

        assert!(detector.start_regexp_prompt(&mut fixture.vterm, Scrolline(5)));
        let current = detector
            .current_prompt()
            .expect("should have current prompt");
        assert_eq!(current.source, PromptSource::Regexp);
        assert_eq!(current.start, Scrolline(5));
        assert_eq!(Vec::<PromptChange>::new(), detector.collect());

        // Ignore start_regexp_prompt if there already is one.
        assert!(!detector.start_regexp_prompt(&mut fixture.vterm, Scrolline(6)));
        assert_eq!(detector.current_prompt().unwrap().start, Scrolline(5));

        detector.end_regexp_prompt(&mut fixture.vterm);
        let ended = detector
            .current_prompt()
            .expect("ended regexp prompt should be kept");
        assert!(ended.is_ended());
        assert!(!ended.is_active());
        assert_eq!(ended.start, Scrolline(5));
        assert_eq!(ended.end, Some(Scrolline(6)));
        assert_eq!(Vec::<PromptChange>::new(), detector.collect());

        assert!(detector.start_regexp_prompt(&mut fixture.vterm, Scrolline(10)));
        let current = detector.current_prompt().unwrap();
        assert!(current.is_active());
        assert_eq!(current.start, Scrolline(10));
    }

    #[test]
    fn reset_with_ended_prompt() {
        let mut fixture = Fixture::setup();
        let mut detector = PromptDetector::new();

        fixture.process_bytes(b"one\r\n");
        fixture.process_bytes(b"> ");

        detector.report_prompt(&mut fixture.vterm, PromptSource::Osc133, Scrolline(1));
        assert_eq!(
            vec![PromptChange::Start(PromptSource::Osc133, Scrolline(1))],
            detector.collect()
        );
        fixture.process_bytes(b"echo ok\r\n");

        detector.osc133_command_end(&mut fixture.vterm);
        assert_eq!(vec![PromptChange::End(Scrolline(2))], detector.collect());

        detector.reset(Scrolline(10));
        let prompt = detector
            .current_prompt()
            .expect("ended prompt should be kept after reset");
        assert!(prompt.is_ended());
        assert_eq!(prompt.end, Some(Scrolline(2)));
        assert_eq!(Vec::<PromptChange>::new(), detector.collect());
    }

    #[test]
    fn reset_with_no_prompt() {
        let mut detector = PromptDetector::new();

        detector.reset(Scrolline(3));
        assert_eq!(None, detector.current_prompt());
        assert_eq!(Vec::<PromptChange>::new(), detector.collect());
    }

    #[test]
    fn reset_with_active_prompt() {
        let mut fixture = Fixture::setup();
        let mut detector = PromptDetector::new();

        detector.report_prompt(&mut fixture.vterm, PromptSource::Osc133, Scrolline(0));
        assert_eq!(
            vec![PromptChange::Start(PromptSource::Osc133, Scrolline(0))],
            detector.collect()
        );
        detector.reset(Scrolline(4));
        let prompt = detector
            .current_prompt()
            .expect("ended prompt should be kept after reset");
        // prompt should be ended be reset
        assert!(prompt.is_ended());
        assert_eq!(prompt.end, Some(Scrolline(4)));
        assert_eq!(vec![PromptChange::End(Scrolline(4))], detector.collect());
    }

    #[test]
    fn start_regexp_prompt_fails_when_prompt_active() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        assert!(
            !fixture
                .processor
                .start_regexp_prompt(&mut fixture.vterm, Scrolline(0))
        );

        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"\x1b[?2004h$ ");
        assert!(
            !fixture
                .processor
                .start_regexp_prompt(&mut fixture.vterm, Scrolline(0))
        );
    }

    #[test]
    fn detect_osc133_overwrites_regexp_prompt() {
        let mut fixture = Fixture::setup();
        assert!(
            fixture
                .processor
                .start_regexp_prompt(&mut fixture.vterm, Scrolline(0))
        );
        assert_eq!(
            Vec::<PromptChange>::new(),
            fixture.processor.collect_prompt_changes()
        );

        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        assert_eq!(
            vec![
                PromptChange::StartOrReplace(PromptSource::Osc133, Scrolline(0)),
                PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                }),
            ],
            fixture.processor.collect_prompt_changes()
        );

        fixture.processor.end_regexp_prompt(&mut fixture.vterm); // does nothing

        fixture.process_bytes(b"echo ok\r\n\x1b]133;C\x07");
        assert_eq!(
            vec![PromptChange::End(Scrolline(1))],
            fixture.processor.collect_prompt_changes()
        );
    }

    #[test]
    fn detect_bracketed_paste_overwrites_regexp_prompt() {
        let mut fixture = Fixture::setup();
        assert!(
            fixture
                .processor
                .start_regexp_prompt(&mut fixture.vterm, Scrolline(0))
        );
        assert_eq!(
            Vec::<PromptChange>::new(),
            fixture.processor.collect_prompt_changes()
        );

        fixture.process_bytes(b"\x1b[?2004h$ ");
        assert_eq!(
            vec![PromptChange::StartOrReplace(
                PromptSource::BracketedPaste,
                Scrolline(0)
            )],
            fixture.processor.collect_prompt_changes()
        );

        fixture.processor.end_regexp_prompt(&mut fixture.vterm); // does nothing

        fixture.process_bytes(b"echo ok\r\n\x1b[?2004l");
        assert_eq!(
            vec![PromptChange::End(Scrolline(1))],
            fixture.processor.collect_prompt_changes()
        );
    }
}
