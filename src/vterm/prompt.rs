use crate::gridext::{CellExt, RowExt};
use crate::parser::osc133::{ClickLine, NewPromptOptions, PromptKind};
use crate::types::{ScrollPoint, Scrolline};
use crate::vterm::changes::{ChangeCollector, VTermChange};
use crate::vterm::screen::Screen;
use alacritty_terminal::index::{Column, Point};
use alacritty_terminal::term::TermMode;
use emacs::{IntoLisp, Result, Value};
use std::collections::VecDeque;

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
    colon_user_input_start => ":user-input-start"
    colon_cmdline => ":cmdline"
    colon_movement_type => ":movement-type"
    colon_left_key => ":left-key"
    colon_right_key => ":right-key"
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) enum PromptChange {
    /// Report a new prompt start. Existing prompt is archived.
    Start(i32, PromptSource, Scrolline),

    /// Report a prompt start. Existing prompt is replaced.
    StartOrReplace(i32, PromptSource, Scrolline),

    /// End the current prompt, identified by its id.
    End(Scrolline),

    /// Update the current prompt, identified by its id.
    Update(PromptOptions),

    /// Report that the current command has finished and at what
    /// scrolline. The command line can be retrieved from the previous
    /// prompt, now ended.
    CommandFinished(Option<i32>, Scrolline),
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

#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub(crate) struct PromptOptions {
    /// Position of the start of user input within the prompt.
    pub(crate) user_input_start: Option<UserInputStart>,

    /// The final command-line, as reported by the shell.
    pub(crate) cmdline: Option<String>,

    /// Movement type requested by the shell for this prompt.
    pub(crate) movement_type: Option<MovementType>,

    /// Sequence to send to the app for moving left
    pub(crate) left_key: Option<String>,

    /// Sequence to send to the app for moving right
    pub(crate) right_key: Option<String>,
}

/// Start of user input reported through OSC 133.
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) struct UserInputStart {
    pub(crate) line: Scrolline,
    pub(crate) col: Column,

    /// Number of character from the beginning of the line. This is
    /// the value reported to the elisp side, which works with
    /// character count instead of columns.
    pub(crate) char_count: usize,
}

impl UserInputStart {
    pub(crate) fn new(line: Scrolline, col: Column, char_count: usize) -> Self {
        UserInputStart {
            line,
            col,
            char_count,
        }
    }

    pub(crate) fn to_point(&self) -> ScrollPoint {
        ScrollPoint::new(self.line, self.col)
    }
}

impl PromptOptions {
    /// Apply changes from another instance to the current one.
    ///
    /// Values that are not None from the other instance override the
    /// current values.
    pub(crate) fn apply(&mut self, other: &PromptOptions) {
        if other.user_input_start.is_some() {
            self.user_input_start = other.user_input_start.clone();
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
                if let Some(start) = &self.user_input_start {
                    env.list((
                        colon_user_input_start,
                        env.cons(start.line, start.char_count)?,
                    ))?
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
            PromptChange::Start(id, source, start) => {
                env.list((start_prompt_sym, id, source, start, false))
            }
            PromptChange::StartOrReplace(id, source, start) => {
                env.list((start_prompt_sym, id, source, start, true))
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

/// Keep track of the current prompt.
#[derive(PartialEq, Eq, Debug)]
pub(crate) struct Prompt {
    pub(crate) id: i32,
    pub(crate) start: Scrolline,
    pub(crate) end: Option<Scrolline>,
    pub(crate) source: PromptSource,
    pub(crate) options: PromptOptions,
    pub(crate) right: Option<ScrollPoint>,
    pub(crate) continue_prompts: Vec<ContinuePrompt>,

    /// What prompt the next `user_input_start` call applies to.
    open_prompt: Option<PromptKind>,
}

impl Prompt {
    pub(crate) fn new(id: i32, source: PromptSource, start: Scrolline) -> Self {
        Prompt {
            id,
            source,
            start,
            end: None,
            options: PromptOptions::default(),
            right: None,
            continue_prompts: vec![],
            open_prompt: Some(PromptKind::Initial),
        }
    }
}

/// Continue prompts, a.k.a. secondary prompts and continuation
/// prompts.
#[derive(PartialEq, Eq, Debug)]
pub(crate) struct ContinuePrompt {
    /// Line at which the prompt was declared.
    pub(crate) line: Scrolline,

    /// The column at which the prompt, ends, if known.
    pub(crate) end: Option<Column>,
}

impl ContinuePrompt {
    fn at_line(line: Scrolline) -> Self {
        ContinuePrompt { line, end: None }
    }
}

impl Prompt {
    pub(crate) fn is_active(&self) -> bool {
        self.end.is_none()
    }

    pub(crate) fn is_ended(&self) -> bool {
        self.end.is_some()
    }

    /// True if `line` is part of the current prompt.
    pub(crate) fn contains(&self, line: Scrolline) -> bool {
        line >= self.start && !self.ends_before(line)
    }

    /// True if `line` is at or after prompt end.
    pub(crate) fn ends_before(&self, line: Scrolline) -> bool {
        self.end.is_some_and(|end| end <= line)
    }
}

/// Tracks shell prompts (via OSC 133, bracketed paste, or regexp) and
/// detects/cleans up the shell `PROMPT_SP` hack.
pub(crate) struct PromptTracker {
    /// Prompt stack, from the older (front) to the most recent (back).
    ///
    /// Even the most recent prompt may have already been closed.
    stack: VecDeque<Prompt>,

    /// Number of consecutive spaces detected and the position right
    /// after the last of these spaces.
    spaces: Option<(usize, Point)>,

    /// Scrolline at which the last PROMPT_SP hack was seen. This is
    /// the line below the one PROMPT_SP sign would be seen.
    last_prompt_sp: Scrolline,

    /// Last number assigned as input-id for a prompt.
    ///
    /// Ids should be allocated using [PromptTracker::next_prompt_id].
    last_input_id: i32,
}

impl PromptTracker {
    pub(super) fn new() -> Self {
        Self {
            stack: VecDeque::new(),
            spaces: None,
            last_prompt_sp: Scrolline(0),
            last_input_id: 0,
        }
    }

    /// Return the scrolline that marks the beginning of the current
    /// prompt or output.
    pub(super) fn scrollback_boundary(&self) -> Scrolline {
        self.current()
            .map(|p| p.end.unwrap_or(p.start))
            .unwrap_or(Scrolline(0))
    }

    /// Forget all prompts ended at or above `limit`.
    pub(crate) fn delete_ended_above(&mut self, limit: Scrolline) {
        while self
            .stack
            .pop_front_if(|p| p.end.is_some_and(|end| end <= limit))
            .is_some()
        {}
    }

    /// Return true if there are any prompt.
    #[cfg(test)] // for now
    pub(crate) fn has_prompts(&self) -> bool {
        !self.stack.is_empty()
    }

    /// Return the number of prompts that would be returned by `all_prompt`.
    #[cfg(test)] // for now
    pub(crate) fn prompt_count(&self) -> usize {
        self.stack.len()
    }

    /// Return all tracked prompts, from oldest to most recent.
    pub(crate) fn iter(&self) -> impl DoubleEndedIterator<Item = &Prompt> {
        self.stack.iter()
    }

    /// Return details about the current prompt.
    #[inline]
    pub(super) fn current(&self) -> Option<&Prompt> {
        self.stack.back()
    }

    pub(super) fn has_active(&self) -> bool {
        self.current().is_some_and(|p| p.is_active())
    }

    /// Start a regexp prompt and make it current, returning `Some(start)`
    /// if a prompt was created.
    ///
    /// The change is *not* recorded in [ChangeCollector].
    pub(super) fn start_regexp_prompt(&mut self, start: Scrolline) -> Option<(i32, Scrolline)> {
        if self.has_active() {
            return None;
        }

        let id = self.next_prompt_id();
        self.stack
            .push_back(Prompt::new(id, PromptSource::Regexp, start));

        Some((id, start))
    }

    /// End a regexp prompt, returning `Some(end)` if an active regexp
    /// prompt was ended.
    ///
    /// The change is *not* recorded in [ChangeCollector].
    pub(super) fn end_regexp_prompt(&mut self) -> Option<Scrolline> {
        if let Some(prompt) = &mut self.stack.back_mut()
            && prompt.source == PromptSource::Regexp
            && prompt.is_active()
        {
            let end = prompt.start + 1;
            prompt.end = Some(end);
            return Some(end);
        }

        None
    }

    /// Track consecutive spaces to detect a possible PROMPT_SP hack.
    ///
    /// `before` and `after` are the cursor positions right before and
    /// right after the space was written to the terminal.
    pub(super) fn report_char(&mut self, c: char, before: Point, after: Point) {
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
    /// To work around it, this call transforms the fake newline into a
    /// real one and marks the spaces at the end of the previous line
    /// as blank.
    ///
    /// The cursor should be at the position where the CR is called in
    /// the prompt-sp sequence, but before it is added.
    pub(super) fn report_carriage_return(&mut self, screen: &mut Screen) {
        let Some((seen_spaces, after)) = self.spaces.take() else {
            return;
        };
        if after != screen.grid().cursor.point
            || screen.mode().contains(TermMode::ALT_SCREEN)
            || seen_spaces < (screen.columns() - 1)
        {
            return;
        }

        screen.cleanup_prompt_sp();

        self.last_prompt_sp = screen.scrolline_at_cursor();
    }

    /// React to bracketed paste being set or unset.
    ///
    /// Returns the new scrolline above which modifications should be watched, if any.
    pub(super) fn set_bracketed_paste(
        &mut self,
        screen: &Screen,
        value: bool,
        changes: &mut ChangeCollector,
    ) -> Option<Scrolline> {
        if value && !screen.mode().intersects(TermMode::BRACKETED_PASTE) {
            let (mut start, col) = screen.cursor_scrollpoint().explode();

            // Handle the ZSH case, where BRACKETED_PASTE is turned on
            // where user input is expected and not at the beginning of
            // the prompt, like Bash or Fish.
            if self.last_prompt_sp < start && (start - self.last_prompt_sp) <= 2 && col.0 > 0 {
                start = self.last_prompt_sp;
            }

            return self.report_prompt(PromptSource::BracketedPaste, start, changes);
        }
        if !value && screen.mode().intersects(TermMode::BRACKETED_PASTE) {
            let (at_cursor, cursor_column) = screen.cursor_scrollpoint().explode();
            let end = if cursor_column.0 == 0 {
                at_cursor
            } else {
                at_cursor + 1
            };
            return self.end_prompt(PromptSource::BracketedPaste, end, changes);
        }

        None
    }

    /// Handle OSC 133 A.
    ///
    /// Returns the new scrolline above which modifications should be watched, if any.
    pub(super) fn new_prompt(
        &mut self,
        screen: &Screen,
        options: &NewPromptOptions,
        changes: &mut ChangeCollector,
    ) -> Option<Scrolline> {
        if screen.mode().contains(TermMode::ALT_SCREEN) {
            return None;
        }
        let cursor = screen.cursor_scrollpoint();
        let kind = options.kind.unwrap_or(PromptKind::Initial);
        match kind {
            PromptKind::Initial => {
                let watch_target = self.report_prompt(PromptSource::Osc133, cursor.line, changes);

                if options.click_events {
                    self.update(
                        PromptOptions {
                            movement_type: Some(MovementType::Click),
                            ..PromptOptions::default()
                        },
                        changes,
                    );
                } else if options.special_key {
                    self.update(
                        PromptOptions {
                            movement_type: Some(MovementType::Multiline),
                            right_key: Some("\x1b[1u".to_string()),
                            left_key: Some("\x1b[1;1u".to_string()),
                            ..PromptOptions::default()
                        },
                        changes,
                    );
                } else if let Some(cl) = options.cl {
                    match cl {
                        ClickLine::Line => self.update(
                            PromptOptions {
                                movement_type: Some(MovementType::Line),
                                ..PromptOptions::default()
                            },
                            changes,
                        ),
                        ClickLine::Multiline => self.update(
                            PromptOptions {
                                movement_type: Some(MovementType::Multiline),
                                ..PromptOptions::default()
                            },
                            changes,
                        ),
                        ClickLine::Vertical => self.update(
                            PromptOptions {
                                movement_type: Some(MovementType::Vertical),
                                ..PromptOptions::default()
                            },
                            changes,
                        ),
                    }
                }

                watch_target
            }
            PromptKind::Secondary | PromptKind::Continuation => {
                if let Some(current) = self.stack.back_mut()
                    && current.is_active()
                {
                    current
                        .continue_prompts
                        .push(ContinuePrompt::at_line(cursor.line));
                    current.open_prompt = Some(kind);
                }

                None
            }
            PromptKind::Right => {
                if let Some(current) = self.stack.back_mut()
                    && current.is_active()
                {
                    current.right = Some(cursor);
                    current.open_prompt = Some(kind);
                }

                None
            }
        }
    }

    pub(super) fn mark_prompt_start(&mut self, screen: &Screen, kind: Option<PromptKind>) {
        if screen.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        let Some(current) = self.stack.back_mut() else {
            return;
        };
        if !current.is_active() {
            return;
        }
        let kind = kind.unwrap_or(PromptKind::Initial);
        current.open_prompt = Some(kind);

        match kind {
            PromptKind::Initial => {}

            PromptKind::Secondary | PromptKind::Continuation => {
                current
                    .continue_prompts
                    .push(ContinuePrompt::at_line(screen.scrolline_at_cursor()));
            }

            PromptKind::Right => {
                current.right = Some(screen.cursor_scrollpoint());
            }
        }
    }

    /// Handle OSC 133 B.
    ///
    /// Applies to the last prompt opened with A, N or P.
    pub(super) fn user_input_start(&mut self, screen: &Screen, changes: &mut ChangeCollector) {
        if screen.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        let Some(current) = self.stack.back_mut() else {
            return;
        };
        if !current.is_active() {
            return;
        }
        let Some(open_prompt) = current.open_prompt.take() else {
            return;
        };
        match open_prompt {
            PromptKind::Initial | PromptKind::Right => {
                let cursor = screen.cursor_scrollpoint();
                if open_prompt == PromptKind::Right
                    && current
                        .right
                        .is_some_and(|right| cursor.line == right.line && cursor.col >= right.col)
                {
                    // B after a right prompt could in theory mark the end of the right prompt, but
                    // usually mark the end of the initial prompt. This check is here to weed
                    // out the cases where it means the end of the right prompt, and we ignore it as
                    // the end of the right prompt is always EOL.
                    return;
                }
                let grid = screen.grid();
                let char_from_bol = grid[grid.cursor.point.line]
                    .iter_to(grid.cursor.point.column)
                    .map(|(_, cell)| cell.char_count())
                    .sum();
                self.update(
                    PromptOptions {
                        user_input_start: Some(UserInputStart::new(
                            cursor.line,
                            cursor.col,
                            char_from_bol,
                        )),
                        ..PromptOptions::default()
                    },
                    changes,
                );
            }
            PromptKind::Secondary | PromptKind::Continuation => {
                if let Some(prompt) = current.continue_prompts.last_mut() {
                    let cursor = screen.cursor_scrollpoint();
                    if prompt.line == cursor.line {
                        prompt.end = Some(cursor.col);
                    }
                }
            }
        }
    }

    /// Handle OSC 133 C.
    ///
    /// Returns the new scrolline above which modifications should be watched, if any.
    pub(super) fn command_start(
        &mut self,
        screen: &Screen,
        cmdline: Option<String>,
        changes: &mut ChangeCollector,
    ) -> Option<Scrolline> {
        if screen.mode().contains(TermMode::ALT_SCREEN) {
            return None;
        }
        if cmdline.is_some() && self.has_active() {
            self.update(
                PromptOptions {
                    cmdline,
                    ..PromptOptions::default()
                },
                changes,
            );
        }
        self.osc133_command_end(screen, changes)
    }

    /// Handle OSC 133 D.
    ///
    /// Returns the new scrolline above which modifications should be watched, if any.
    pub(super) fn command_finished(
        &mut self,
        screen: &Screen,
        exit_code: Option<i32>,
        changes: &mut ChangeCollector,
    ) -> Option<Scrolline> {
        if screen.mode().contains(TermMode::ALT_SCREEN) {
            return None;
        }
        let cursor = screen.scrolline_at_cursor();
        changes.record(VTermChange::Prompt(PromptChange::CommandFinished(
            exit_code, cursor,
        )));
        self.osc133_command_end(screen, changes)
    }

    /// End any active prompt. This is called when the terminal is reset.
    pub(super) fn reset(&mut self, end: Scrolline, changes: &mut ChangeCollector) {
        self.spaces = None;
        if let Some(prompt) = self.stack.back_mut()
            && prompt.is_active()
        {
            prompt.end = Some(end);
            changes.record(VTermChange::Prompt(PromptChange::End(end)));
        }
    }

    fn osc133_command_end(
        &mut self,
        screen: &Screen,
        changes: &mut ChangeCollector,
    ) -> Option<Scrolline> {
        if screen.mode().contains(TermMode::ALT_SCREEN) {
            return None;
        }

        let end = screen.scrolline_at_cursor();
        self.end_prompt(PromptSource::Osc133, end, changes)
    }

    fn report_prompt(
        &mut self,
        source: PromptSource,
        start: Scrolline,
        changes: &mut ChangeCollector,
    ) -> Option<Scrolline> {
        match self.stack.back_mut().filter(|p| !p.is_ended()) {
            None => {
                // Create new
                let id = self.next_prompt_id();
                self.stack.push_back(Prompt::new(id, source, start));
                changes.record(VTermChange::Prompt(PromptChange::Start(id, source, start)));
                Some(start)
            }
            Some(current) if current.source < source => {
                // Overwrite
                current.source = source;
                current.start = start;
                changes.record(VTermChange::Prompt(PromptChange::StartOrReplace(
                    current.id, source, start,
                )));
                None
            }
            Some(current) if current.source == source && start > current.start => {
                // Replace
                current.end = Some(start);
                changes.record(VTermChange::Prompt(PromptChange::End(start)));

                let id = self.next_prompt_id();
                self.stack.push_back(Prompt::new(id, source, start));
                changes.record(VTermChange::Prompt(PromptChange::Start(id, source, start)));
                Some(start)
            }
            _ => None, // Ignore
        }
    }

    fn update(&mut self, options: PromptOptions, changes: &mut ChangeCollector) {
        if let Some(current) = self.stack.back_mut()
            && current.is_active()
        {
            current.options.apply(&options);
            changes.record(VTermChange::Prompt(PromptChange::Update(options)));
        }
    }

    fn end_prompt(
        &mut self,
        source: PromptSource,
        mut end: Scrolline,
        changes: &mut ChangeCollector,
    ) -> Option<Scrolline> {
        if let Some(prompt) = self.stack.back_mut()
            && prompt.is_active()
            && prompt.source == source
        {
            if prompt.start == end {
                end += 1;
            }
            prompt.end = Some(end);
            changes.record(VTermChange::Prompt(PromptChange::End(end)));
            return Some(end);
        }

        None
    }

    /// Allocate a new ID for a prompt.
    fn next_prompt_id(&mut self) -> i32 {
        let mut id = self.last_input_id + 1;
        if id >= 1 << 29 {
            // roll-over
            id = 0;
        }
        self.last_input_id = id;

        id
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::testing::row_to_string;
    use crate::vterm::testing::Fixture;
    use alacritty_terminal::index::{Column, Line};

    #[test]
    fn prompt_source_precedence() {
        assert!(PromptSource::Regexp < PromptSource::BracketedPaste);
        assert!(PromptSource::BracketedPaste < PromptSource::Osc133);
    }

    #[test]
    fn process_bytes_multiple_prompt_sp() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.process_bytes("a⏎         \r$ b⏎         \r$ ".as_bytes());

        assert_eq!("a⏎", row_to_string(&fixture.vterm.screen().grid()[Line(0)]));
        assert_eq!(
            "$ b⏎",
            row_to_string(&fixture.vterm.screen().grid()[Line(1)])
        );
        assert_eq!("$ ", row_to_string(&fixture.vterm.screen().grid()[Line(2)]));
    }

    #[test]
    fn fix_prompt_sp_full_line() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes("text\r\n⏎                   \r$ ".as_bytes());

        assert_eq!("$ ", fixture.row_to_string(Line(1)));
    }

    #[test]
    fn fix_prompt_sp_split_line() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes("text⏎                   \r$ ".as_bytes());

        assert_eq!("text⏎", fixture.row_to_string(Line(0)));
        assert_eq!("$ ", fixture.row_to_string(Line(1)));
    }

    #[test]
    fn fix_prompt_sp_split_across_byte_arrays() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes("text⏎          ".as_bytes());
        fixture.process_bytes("         ".as_bytes());
        fixture.process_bytes("\r$ ".as_bytes());

        assert_eq!("text⏎", fixture.row_to_string(Line(0)));
        assert_eq!("$ ", fixture.row_to_string(Line(1)));
    }

    #[test]
    fn fix_multiple_prompt_sp() {
        let mut fixture = Fixture::setup(20, 10);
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
        let mut fixture = Fixture::setup(20, 10);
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
                VTermChange::BracketedPaste(true),
                VTermChange::Prompt(PromptChange::Start(
                    1,
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::Start(
                    2,
                    PromptSource::BracketedPaste,
                    Scrolline(2)
                )),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_bracketed_paste_after_prompt_sp() {
        // This is what happens with zsh: first a prompt_sp, then the
        // prompt, and then, just before user input is expected,
        // bracketed paste is turned on. There is of course no
        // prompt_sp before the first prompt.
        let mut fixture = Fixture::setup(20, 10);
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
                VTermChange::BracketedPaste(true),
                VTermChange::Prompt(PromptChange::Start(
                    1,
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::Start(
                    2,
                    PromptSource::BracketedPaste,
                    Scrolline(2)
                )),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
        assert_eq!(
            vec![
                (PromptSource::BracketedPaste, 0, Some(1)),
                (PromptSource::BracketedPaste, 2, None)
            ],
            fixture.prompts()
        );
    }

    #[test]
    fn detect_bracketed_paste_after_prompt_sp_multiline() {
        // This is what happens with zsh: first a prompt_sp, then the
        // prompt, and then, just before user input is expected,
        // bracketed paste is turned on. There is of course no
        // prompt_sp before the first prompt.
        let mut fixture = Fixture::setup(20, 10);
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
                VTermChange::BracketedPaste(true),
                VTermChange::Prompt(PromptChange::Start(
                    1,
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
                VTermChange::Prompt(PromptChange::Start(
                    2,
                    PromptSource::BracketedPaste,
                    Scrolline(3)
                )),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
        assert_eq!(
            vec![
                (PromptSource::BracketedPaste, 0, Some(2)),
                (PromptSource::BracketedPaste, 3, None)
            ],
            fixture.prompts()
        );
    }

    #[test]
    fn detect_bracketed_paste_end_before_nl() {
        let mut fixture = Fixture::setup(20, 10);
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
                VTermChange::BracketedPaste(true),
                VTermChange::Prompt(PromptChange::Start(
                    1,
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::Start(
                    2,
                    PromptSource::BracketedPaste,
                    Scrolline(2)
                )),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_bracketed_paste_multiline() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b[?2004hmyprompt\r\n> ");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b[?2004l");
        fixture.process_bytes(b"ok\r\n");

        assert_eq!("myprompt", fixture.row_to_string(Line(0)));
        assert_eq!("> echo ok", fixture.row_to_string(Line(1)));
        assert_eq!("ok", fixture.row_to_string(Line(2)));

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(
                    1,
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_bracketed_paste_in_alt_screen() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\n$ ");

        fixture.process_bytes(b"\x1b[?1049h"); // alt_screen on
        fixture.process_bytes(b"\x1b[?2004h"); // bracketed paste on
        fixture.process_bytes(b"\x1b[?2004l"); // bracketed paste off

        assert_eq!(
            vec![
                VTermChange::Fullscreen(true),
                VTermChange::Prompt(PromptChange::Start(
                    1,
                    PromptSource::BracketedPaste,
                    Scrolline(3)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(4))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_bracketed_paste_close_in_alt_screen_uses_main_cursor() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b[?2004h$ echo ok\r\n");

        fixture.process_bytes(b"\x1b[?1049h"); // alt screen on
        fixture.process_bytes(b"a\r\n");
        fixture.process_bytes(b"b\r\n");
        fixture.process_bytes(b"c\r\n");
        fixture.process_bytes(b"d\r\n");
        fixture.process_bytes(b"\x1b[?2004l"); // bracketed paste off

        assert_eq!(
            vec![
                VTermChange::Fullscreen(true),
                VTermChange::Prompt(PromptChange::Start(
                    1,
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                // Only the position on the main screen matter, not
                // the position on the alt screen.
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133() {
        let mut fixture = Fixture::setup(20, 10);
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
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::CommandFinished(Some(0), Scrolline(2))),
                VTermChange::Prompt(PromptChange::Start(2, PromptSource::Osc133, Scrolline(2))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(2), Column(2), 2)),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
        assert_eq!(
            vec![
                (PromptSource::Osc133, 0, Some(1)),
                (PromptSource::Osc133, 2, None)
            ],
            fixture.prompts()
        );
    }

    #[test]
    fn detect_osc133_multiline() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07myprompt\r\n> \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b]133;C\x07");

        assert_eq!("myprompt", fixture.row_to_string(Line(0)));
        assert_eq!("> echo ok", fixture.row_to_string(Line(1)));

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(1), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
        assert_eq!(vec![(PromptSource::Osc133, 0, Some(2)),], fixture.prompts());
    }

    #[test]
    fn detect_osc133_replace_unended_prompt() {
        let mut fixture = Fixture::setup(20, 10);
        // First prompt starts on line 0, never ended with C or D (e.g. Ctrl-C)
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07^C\r\n");
        // Duplicate A on the same line is ignored, A on a new line replaces prompt 1
        fixture.process_bytes(b"\x1b]133;A\x07\x1b]133;A\x07$ \x1b]133;B\x07");

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::Start(2, PromptSource::Osc133, Scrolline(1))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(1), Column(2), 2)),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        assert_eq!(
            vec![
                (PromptSource::Osc133, 0, Some(1)),
                (PromptSource::Osc133, 1, None)
            ],
            fixture.prompts()
        );
    }

    #[test]
    fn detect_osc133_created_before_bracketed_paste() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07myprompt\r\n$ \x1b]133;B\x07\x1b[?2004h");
        fixture.process_bytes(b"echo ok\x1b[?2004l\r\n");
        fixture.process_bytes(b"\x1b]133;C\x07");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b]133;D\x07");

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(1), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
                VTermChange::Prompt(PromptChange::CommandFinished(None, Scrolline(3))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
        assert_eq!(vec![(PromptSource::Osc133, 0, Some(2)),], fixture.prompts());
    }

    #[test]
    fn detect_osc133_overwrites_bracketed_paste() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b[?2004hmyprompt\r\n\x1b]133;A\x07$ \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\x1b[?2004l\r\n");
        fixture.process_bytes(b"\x1b]133;C\x07");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b]133;D\x07");

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(
                    1,
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::StartOrReplace(
                    1,
                    PromptSource::Osc133,
                    Scrolline(1)
                )),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(1), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
                VTermChange::Prompt(PromptChange::CommandFinished(None, Scrolline(3))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        assert_eq!(vec![(PromptSource::Osc133, 1, Some(2)),], fixture.prompts());
    }

    #[test]
    fn detect_osc133_click_events() {
        let mut fixture = Fixture::setup(20, 10);
        assert_eq!(None, fixture.vterm.current_prompt());

        // Start prompt with click_events=1
        fixture.process_bytes(b"\x1b]133;A;click_events=1\x07$ \x1b]133;B\x07");

        // click_events preserved after user_input_start
        let prompt = fixture
            .vterm
            .current_prompt()
            .expect("should have current prompt");
        assert_eq!(prompt.source, PromptSource::Osc133);
        assert_eq!(prompt.start, Scrolline(0));
        assert_eq!(prompt.options.movement_type, Some(MovementType::Click));
        assert_eq!(
            prompt.options.user_input_start,
            Some(UserInputStart::new(Scrolline(0), Column(2), 2))
        );

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Click),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        fixture.process_bytes(b"\x1b]133;C;cmdline_url=echo%20ok\x07echo ok\r\n\x1b]133;D\x07");
        let ended = fixture
            .vterm
            .current_prompt()
            .expect("ended prompt should be kept");
        assert!(ended.is_ended());
        assert!(!ended.is_active());
        assert_eq!(ended.end, Some(Scrolline(1)));
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    cmdline: Some("echo ok".to_string()),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::CommandFinished(None, Scrolline(1))),
                VTermChange::Modified(Scrolline(0)),
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        // new prompt
        fixture.process_bytes(b"\x1b]133;A;click_events=1\x07$ ");
        assert_eq!(
            Some(MovementType::Click),
            fixture
                .vterm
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
                .vterm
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
                .vterm
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );
    }

    #[test]
    fn detect_osc133_special_key() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A;special_key=1\x07$ \x1b]133;B\x07");

        let prompt = fixture
            .vterm
            .current_prompt()
            .expect("should have current prompt");
        assert_eq!(prompt.options.movement_type, Some(MovementType::Multiline));
        assert_eq!(prompt.options.left_key.as_deref(), Some("\x1b[1;1u"));
        assert_eq!(prompt.options.right_key.as_deref(), Some("\x1b[1u"));
        assert_eq!(
            prompt.options.user_input_start,
            Some(UserInputStart::new(Scrolline(0), Column(2), 2))
        );

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Multiline),
                    left_key: Some("\x1b[1;1u".to_string()),
                    right_key: Some("\x1b[1u".to_string()),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cl_line() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.process_bytes(b"\x1b]133;A;cl=line\x07$ ");
        assert_eq!(
            Some(MovementType::Line),
            fixture
                .vterm
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Line),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cl_multiline() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.process_bytes(b"\r\n\x1b]133;A;cl=m\x07$ ");
        assert_eq!(
            Some(MovementType::Multiline),
            fixture
                .vterm
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(1))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Multiline),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cl_vertical() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.process_bytes(b"\r\n\x1b]133;A;cl=v\x07$ ");
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(1))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Vertical),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cl_w() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.process_bytes(b"\r\n\x1b]133;A;cl=w\x07$ ");
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(1))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Vertical),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_ignore_unsupported_cl() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\r\n\x1b]133;A;cl=unknown\x07$ ");
        assert_eq!(
            None,
            fixture
                .vterm
                .current_prompt()
                .unwrap()
                .options
                .movement_type
        );
    }

    #[test]
    fn detect_osc133_movement_type_prefer_click() {
        let mut fixture = Fixture::setup(20, 10);

        // click_events=1 takes precedence over special_key=1 and cl=v
        fixture.process_bytes(b"\x1b]133;A;click_events=1;special_key=1;cl=v\x07$ ");
        let prompt = fixture.vterm.current_prompt().unwrap();
        assert_eq!(prompt.options.movement_type, Some(MovementType::Click));
        assert_eq!(prompt.options.left_key, None);
        assert_eq!(prompt.options.right_key, None);
    }

    #[test]
    fn detect_osc133_ignores_alt_screen() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b[?1049h");
        assert!(fixture.vterm.screen().mode().contains(TermMode::ALT_SCREEN));
        fixture.vterm.collect_changes().unwrap();

        fixture.process_bytes(
            b"\x1b]133;A;click_events=1\x07$ \x1b]133;B\x07echo ok\r\n\x1b]133;C\x07",
        );
        assert!(
            !fixture
                .vterm
                .screen()
                .mode()
                .contains(TermMode::MOUSE_REPORT_CLICK)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cmdline() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline_url=echo%20ok\x07");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b]133;D\x07");

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    cmdline: Some("echo ok".to_string()),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::CommandFinished(None, Scrolline(2))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cmdline_percent_encoded_utf8() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        fixture.process_bytes(b"echo\r\n");
        fixture.process_bytes(
            b"\x1b]133;C;cmdline_url=echo%20%22hello%20%E4%B8%96%E7%95%8C%22%0A%25\x07",
        );

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    cmdline: Some("echo \"hello 世界\"\n%".to_string()),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cmdline_invalid_utf8_and_no_prompt() {
        let mut fixture = Fixture::setup(20, 10);
        // No active prompt: cmdline_url is ignored.
        fixture.process_bytes(b"\x1b]133;C;cmdline_url=echo%20ok\x07");
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );

        // Invalid UTF-8 in cmdline_url: cmdline update is skipped, prompt still ends.
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline_url=%FF\x07");
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cmdline_bash_q() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        fixture.process_bytes(b"echo ok\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=echo\\ ok\x07");
        fixture.process_bytes(b"ok\r\n");
        fixture.process_bytes(b"\x1b]133;D\x07");

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    cmdline: Some("echo ok".to_string()),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::CommandFinished(None, Scrolline(2))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cmdline_bash_q_decode() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(
            b"\x1b]133;C;cmdline=$'echo \"hello \\344\\270\\226\\347\\225\\214\"\\n%'\x07",
        );

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    cmdline: Some("echo \"hello 世界\"\n%".to_string()),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cmdline_bash_q_empty() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=''\x07");

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    cmdline: Some(String::new()),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn detect_osc133_cmdline_bash_q_invalid_and_no_prompt() {
        let mut fixture = Fixture::setup(20, 10);
        // No active prompt: cmdline is ignored.
        fixture.process_bytes(b"\x1b]133;C;cmdline=echo\\ ok\x07");
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );

        // Invalid UTF-8 in cmdline: cmdline update is skipped, prompt still ends.
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=$'\\377'\x07");
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        // Unterminated quote in cmdline: cmdline update is skipped, prompt still ends.
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=$'unterminated\x07");
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(2, PromptSource::Osc133, Scrolline(1))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(1), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn regexp_prompt_start_and_end() {
        let mut fixture = Fixture::setup(20, 10);

        assert_eq!(None, fixture.vterm.current_prompt());

        assert_eq!(Some(1), fixture.vterm.start_regexp_prompt(Scrolline(5)));
        let current = fixture
            .vterm
            .current_prompt()
            .expect("should have current prompt");
        assert_eq!(current.source, PromptSource::Regexp);
        assert_eq!(current.start, Scrolline(5));
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );

        // Ignore start_regexp_prompt if there already is one.
        assert_eq!(None, fixture.vterm.start_regexp_prompt(Scrolline(6)));
        assert_eq!(fixture.vterm.current_prompt().unwrap().start, Scrolline(5));

        fixture.vterm.end_regexp_prompt();
        let ended = fixture
            .vterm
            .current_prompt()
            .expect("ended regexp prompt should be kept");
        assert!(ended.is_ended());
        assert!(!ended.is_active());
        assert_eq!(ended.start, Scrolline(5));
        assert_eq!(ended.end, Some(Scrolline(6)));
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );

        assert_eq!(Some(2), fixture.vterm.start_regexp_prompt(Scrolline(10)));
        let current = fixture.vterm.current_prompt().unwrap();
        assert!(current.is_active());
        assert_eq!(current.start, Scrolline(10));

        assert_eq!(
            vec![
                (PromptSource::Regexp, 5, Some(6)),
                (PromptSource::Regexp, 10, None)
            ],
            fixture.prompts()
        );
    }

    #[test]
    fn reset_with_ended_prompt() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.process_bytes(b"one\r\n");
        fixture.process_bytes(b"> ");

        fixture.vterm.prompts.report_prompt(
            PromptSource::Osc133,
            Scrolline(1),
            &mut fixture.vterm.changes,
        );
        assert_eq!(
            vec![VTermChange::Prompt(PromptChange::Start(
                1,
                PromptSource::Osc133,
                Scrolline(1)
            ))],
            fixture.vterm.collect_changes().unwrap()
        );
        fixture.process_bytes(b"echo ok\r\n");

        fixture
            .vterm
            .prompts
            .osc133_command_end(&fixture.vterm.screen, &mut fixture.vterm.changes);
        assert_eq!(
            vec![VTermChange::Prompt(PromptChange::End(Scrolline(2)))],
            fixture.vterm.collect_changes().unwrap()
        );

        fixture
            .vterm
            .prompts
            .reset(Scrolline(10), &mut fixture.vterm.changes);
        let prompt = fixture
            .vterm
            .current_prompt()
            .expect("ended prompt should be kept after reset");
        assert!(prompt.is_ended());
        assert_eq!(prompt.end, Some(Scrolline(2)));
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );

        assert_eq!(vec![(PromptSource::Osc133, 1, Some(2)),], fixture.prompts());
    }

    #[test]
    fn reset_with_no_prompt() {
        let mut fixture = Fixture::setup(20, 10);

        fixture
            .vterm
            .prompts
            .reset(Scrolline(3), &mut fixture.vterm.changes);
        assert_eq!(None, fixture.vterm.current_prompt());
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn reset_with_active_prompt() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.vterm.prompts.report_prompt(
            PromptSource::Osc133,
            Scrolline(0),
            &mut fixture.vterm.changes,
        );
        assert_eq!(
            vec![VTermChange::Prompt(PromptChange::Start(
                1,
                PromptSource::Osc133,
                Scrolline(0)
            ))],
            fixture.vterm.collect_changes().unwrap()
        );
        fixture
            .vterm
            .prompts
            .reset(Scrolline(4), &mut fixture.vterm.changes);
        let prompt = fixture
            .vterm
            .current_prompt()
            .expect("ended prompt should be kept after reset");
        // prompt should be ended by reset
        assert!(prompt.is_ended());
        assert_eq!(prompt.end, Some(Scrolline(4)));
        assert_eq!(
            vec![VTermChange::Prompt(PromptChange::End(Scrolline(4)))],
            fixture.vterm.collect_changes().unwrap()
        );

        assert_eq!(vec![(PromptSource::Osc133, 0, Some(4)),], fixture.prompts());
    }

    #[test]
    fn start_regexp_prompt_fails_when_prompt_active() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        assert_eq!(None, fixture.vterm.start_regexp_prompt(Scrolline(0)));

        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b[?2004h$ ");
        assert_eq!(None, fixture.vterm.start_regexp_prompt(Scrolline(0)));
    }

    #[test]
    fn detect_osc133_overwrites_regexp_prompt() {
        let mut fixture = Fixture::setup(20, 10);
        assert_eq!(Some(1), fixture.vterm.start_regexp_prompt(Scrolline(0)));
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );

        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::StartOrReplace(
                    1,
                    PromptSource::Osc133,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        fixture.vterm.end_regexp_prompt(); // does nothing

        fixture.process_bytes(b"echo ok\r\n\x1b]133;C\x07");
        assert_eq!(
            vec![VTermChange::Prompt(PromptChange::End(Scrolline(1)))],
            fixture.vterm.collect_changes().unwrap()
        );

        assert_eq!(vec![(PromptSource::Osc133, 0, Some(1)),], fixture.prompts());
    }

    #[test]
    fn detect_bracketed_paste_overwrites_regexp_prompt() {
        let mut fixture = Fixture::setup(20, 10);
        assert_eq!(Some(1), fixture.vterm.start_regexp_prompt(Scrolline(0)));
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );

        fixture.process_bytes(b"\x1b[?2004h$ ");
        assert_eq!(
            vec![
                VTermChange::BracketedPaste(true),
                VTermChange::Prompt(PromptChange::StartOrReplace(
                    1,
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        fixture.vterm.end_regexp_prompt(); // does nothing

        fixture.process_bytes(b"echo ok\r\n\x1b[?2004l");
        assert_eq!(
            vec![
                VTermChange::BracketedPaste(false),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
        assert_eq!(
            vec![(PromptSource::BracketedPaste, 0, Some(1)),],
            fixture.prompts()
        );
    }

    #[test]
    fn keep_ended_prompts() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07cmd1\r\n\x1b]133;C\x07out1\r\n");
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07cmd2\r\nmore\r\n\x1b]133;C\x07");
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");

        let history: Vec<_> = fixture
            .vterm
            .prompts
            .iter()
            .map(|p| (p.source, p.start, p.end))
            .collect();
        assert_eq!(
            vec![
                (PromptSource::Osc133, Scrolline(0), Some(Scrolline(1))),
                (PromptSource::Osc133, Scrolline(2), Some(Scrolline(4))),
                (PromptSource::Osc133, Scrolline(4), None),
            ],
            history
        );
        assert_eq!(Scrolline(4), fixture.vterm.current_prompt().unwrap().start);
    }

    #[test]
    fn replace_active_prompt() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.vterm.prompts.report_prompt(
            PromptSource::Osc133,
            Scrolline(0),
            &mut fixture.vterm.changes,
        );
        fixture.vterm.prompts.report_prompt(
            PromptSource::Osc133,
            Scrolline(3),
            &mut fixture.vterm.changes,
        );

        assert_eq!(
            vec![
                (PromptSource::Osc133, 0, Some(3)),
                (PromptSource::Osc133, 3, None),
            ],
            fixture.prompts()
        );

        fixture.vterm.prompts.delete_ended_above(Scrolline(3));
        assert_eq!(1, fixture.vterm.prompts.prompt_count());
        assert_eq!(Scrolline(3), fixture.vterm.current_prompt().unwrap().start);
    }

    #[test]
    fn delete_ended_above() {
        let mut tracker = PromptTracker::new();
        let mut changes = ChangeCollector::new();

        tracker.report_prompt(PromptSource::Osc133, Scrolline(0), &mut changes);
        tracker.end_prompt(PromptSource::Osc133, Scrolline(1), &mut changes);
        tracker.report_prompt(PromptSource::Osc133, Scrolline(2), &mut changes);
        tracker.end_prompt(PromptSource::Osc133, Scrolline(4), &mut changes);
        tracker.report_prompt(PromptSource::Osc133, Scrolline(5), &mut changes);
        tracker.end_prompt(PromptSource::Osc133, Scrolline(7), &mut changes);

        tracker.delete_ended_above(Scrolline(4));

        assert_eq!(
            vec![(5, Some(7))],
            tracker
                .iter()
                .map(|p| (p.start.0, p.end.map(|e| e.0)))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn delete_ended_above_keeps_prompt_spanning_limit() {
        let mut tracker = PromptTracker::new();
        let mut changes = ChangeCollector::new();

        tracker.report_prompt(PromptSource::Osc133, Scrolline(1), &mut changes);
        tracker.end_prompt(PromptSource::Osc133, Scrolline(4), &mut changes);

        tracker.delete_ended_above(Scrolline(3));
        assert_eq!(1, tracker.prompt_count());

        tracker.delete_ended_above(Scrolline(4));
        assert!(tracker.iter().next().is_none());
    }

    #[test]
    fn delete_ended_above_keeps_active_prompt() {
        let mut tracker = PromptTracker::new();
        let mut changes = ChangeCollector::new();

        tracker.report_prompt(PromptSource::Osc133, Scrolline(0), &mut changes);

        tracker.delete_ended_above(Scrolline(10));

        assert_eq!(1, tracker.prompt_count());
        assert_eq!(Scrolline(0), tracker.current().unwrap().start);
        assert!(tracker.current().unwrap().is_active());
    }

    #[test]
    fn delete_ended_above_removes_ended_current_prompt() {
        let mut tracker = PromptTracker::new();
        let mut changes = ChangeCollector::new();

        tracker.report_prompt(PromptSource::Osc133, Scrolline(0), &mut changes);
        tracker.end_prompt(PromptSource::Osc133, Scrolline(2), &mut changes);

        tracker.delete_ended_above(Scrolline(2));

        assert!(tracker.iter().next().is_none());
        assert_eq!(None, tracker.current());
        assert_eq!(Scrolline(0), tracker.scrollback_boundary());
    }

    #[test]
    fn prompt_contains_for_ended_prompt() {
        let mut prompt = Prompt::new(1, PromptSource::Osc133, Scrolline(2));
        prompt.end = Some(Scrolline(5));

        assert!(!prompt.contains(Scrolline(1)));
        assert!(prompt.contains(Scrolline(2)));
        assert!(prompt.contains(Scrolline(4)));
        assert!(!prompt.contains(Scrolline(5)));
    }

    #[test]
    fn prompt_ends_for_ended_prompt() {
        let mut prompt = Prompt::new(1, PromptSource::Osc133, Scrolline(2));
        prompt.end = Some(Scrolline(5));

        assert!(!prompt.ends_before(Scrolline(4)));
        assert!(prompt.ends_before(Scrolline(5)));
        assert!(prompt.ends_before(Scrolline(6)));
    }

    #[test]
    fn prompt_contains_for_active_prompt() {
        let prompt = Prompt::new(1, PromptSource::Osc133, Scrolline(2));

        assert!(!prompt.contains(Scrolline(1)));
        assert!(prompt.contains(Scrolline(2)));
        assert!(prompt.contains(Scrolline(100)));
    }

    #[test]
    fn prompt_ends_before_for_active_prompt() {
        let prompt = Prompt::new(1, PromptSource::Osc133, Scrolline(2));

        assert!(!prompt.ends_before(Scrolline(0)));
        assert!(!prompt.ends_before(Scrolline(100)));
    }

    #[test]
    fn prompt_contains_for_empty_prompt() {
        let mut prompt = Prompt::new(1, PromptSource::Osc133, Scrolline(3));
        prompt.end = Some(Scrolline(3));

        assert!(!prompt.contains(Scrolline(2)));
        assert!(!prompt.contains(Scrolline(3)));
        assert!(!prompt.contains(Scrolline(4)));
    }

    #[test]
    fn prompt_ends_before_for_empty_prompt() {
        let mut prompt = Prompt::new(1, PromptSource::Osc133, Scrolline(3));
        prompt.end = Some(Scrolline(3));

        assert!(!prompt.ends_before(Scrolline(2)));
        assert!(prompt.ends_before(Scrolline(3)));
    }

    #[test]
    fn command_finished_ends_active_prompt() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07\r\n\x1b]133;D;0\x07");

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(1, PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::CommandFinished(Some(0), Scrolline(1))),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn osc133_right_prompt_before_user_input_start() {
        let mut fixture = Fixture::setup(20, 10);
        // Nushell emits A;k=i, left prompt, saves cursor, moves to right edge,
        // emits P;k=r and right prompt, restores cursor, then emits B.
        fixture.process_bytes(
            b"\x1b]133;A;k=i\x1b\\$ \x1b7\x1b[1;15H\x1b]133;P;k=r\x1b\\<right\x1b8\x1b]133;B\x1b\\",
        );

        let prompt = fixture.vterm.current_prompt().unwrap();
        assert_eq!(
            Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
            prompt.options.user_input_start
        );
        assert_eq!(
            Some(ScrollPoint::new(Scrolline(0), Column(14))),
            prompt.right
        );
    }

    #[test]
    fn osc133_right_prompt_closed_with_b_at_eol() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(
            b"\x1b]133;A\x07$ \x1b]133;B\x07\x1b7\x1b[1;15H\x1b]133;P;k=r\x07<right\x1b]133;B\x07\x1b8",
        );

        let prompt = fixture.vterm.current_prompt().unwrap();
        assert_eq!(
            Some(UserInputStart::new(Scrolline(0), Column(2), 2)),
            prompt.options.user_input_start
        );
        assert_eq!(
            Some(ScrollPoint::new(Scrolline(0), Column(14))),
            prompt.right
        );
    }

    #[test]
    fn next_prompt_id_rollover() {
        let mut tracker = PromptTracker::new();
        assert_eq!(1, tracker.next_prompt_id());
        assert_eq!(2, tracker.next_prompt_id());

        tracker.last_input_id = (1 << 29) - 2;
        assert_eq!((1 << 29) - 1, tracker.next_prompt_id());
        assert_eq!(0, tracker.next_prompt_id());
        assert_eq!(1, tracker.next_prompt_id());
    }
}
