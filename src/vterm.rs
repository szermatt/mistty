//! Define [VTerm], a wrapper type for
// [alacritty_terminal::term::Term] and
// [alacritty_terminal::term::Grid].

use crate::damage::GridDamage;
use crate::gridext::{CellExt, GridExt, RowExt};
use crate::prompt::{Prompt, PromptChange, PromptDetector};
use crate::render;
use crate::types::Scrolline;
use alacritty_terminal::vte::ansi::{
    ClearMode, KeyboardModes, KeyboardModesApplyBehavior, ModifyOtherKeys,
};
use alacritty_terminal::{
    Grid, Term,
    event::{Event, EventListener},
    grid::{Dimensions, Row},
    index::{Column, Line, Point},
    term::{
        ClipboardType, Config, Osc52, TermMode,
        cell::{Cell, Flags},
    },
    vte::ansi::{self, Attr, Color, Handler, NamedPrivateMode, PrivateMode, Processor},
};
use either::Either;
use emacs::{Env, IntoLisp, Result, Value};
use std::cmp::min;
use std::{cell::RefCell, collections::VecDeque, rc::Rc};

emacs::use_functions! {
    nreverse_func => "nreverse"
    current_kill
    kill_new
    plist_member
    cadr
}
emacs::use_symbols! {
    bracketed_paste_sym => "bracketed-paste"
    title_sym => "title"
    kkp_sym => "kkp"
    app_cursor_sym => "app-cursor"
    app_keypad_sym => "app-keypad"
    mouse_sym => "mouse"
    click_sym => "click"
    drag_sym => "drag"
    motion_sym => "motion"
    nil_sym => "nil"
    cwd_sym => "cwd"
    cursor_sym => "cursor"
    report_focus_sym => "report-focus"
    fullscreen_sym => "fullscreen"
    cleared_screen_sym => "cleared-screen"
    clear_scrollback_sym => "clear-scrollback"
    modified_sym => "modified"
    reset_sym => "reset"
    colon_allow_clearing_scrollback => ":allow-clearing-scrollback"
    colon_osc52 => ":osc52"
    only_copy
    only_paste
    copy_paste
}

/// Size of the scrollback, in lines. There needs to be enough space
/// to keep scrollback between calls to `write_scrollback`, to not lose data.
const SCROLLBACK_SIZE: usize = 100000;

/// Tag identifying a render operation, stored in an Emacs text
/// property to check whether it's safe to render only the damaged
/// portions of the terminal.
#[derive(Copy, Clone, Debug, Default)]
pub(crate) struct RenderIndex {
    count: usize,
}

impl RenderIndex {
    /// Check whether another tag matches the current one
    pub(crate) fn matches(&self, other: &Self) -> bool {
        self.count == other.count
    }

    /// Increment the tag count.
    fn increment(&mut self) {
        self.count = self.count.wrapping_add(1);
    }
}

pub(crate) struct VTermProcessor {
    processor: Processor,
    prompt_detector: PromptDetector,
}

impl VTermProcessor {
    pub(crate) fn new() -> Self {
        Self {
            processor: Processor::new(),
            prompt_detector: PromptDetector::new(),
        }
    }

    /// Return a reference to the current prompt.
    pub(crate) fn current_prompt(&self) -> Option<&Prompt> {
        self.prompt_detector.current_prompt()
    }

    /// Collect all prompts detected in previous calls to [process_bytes].
    pub(crate) fn collect_prompt_changes(&mut self) -> Vec<PromptChange> {
        self.prompt_detector.collect()
    }

    /// Start a regexp prompt and make it current, return true if a
    /// prompt was created.
    ///
    /// The change will *not* be reported in the next call to
    /// [collect_prompt_change].
    pub(crate) fn start_regexp_prompt(&mut self, vterm: &mut VTerm, start: Scrolline) -> bool {
        self.prompt_detector.start_regexp_prompt(vterm, start)
    }

    /// End a regexp prompt.
    ///
    /// The change will *not* be reported in the next call to
    /// [collect_prompt_change].
    pub(crate) fn end_regexp_prompt(&mut self, vterm: &mut VTerm) {
        self.prompt_detector.end_regexp_prompt(vterm)
    }

    /// Update the terminal and processor state from the given teminal
    /// sequence.
    pub(crate) fn process_bytes(&mut self, vterm: &mut VTerm, bytes: &[u8]) {
        let cols = vterm.columns();
        let mut start = 0;
        loop {
            match self
                .prompt_detector
                .detect_prompt_sp(cols, &bytes[start..])
                .map(|idx| start + idx)
            {
                Some(breakpoint) => {
                    self.process_bytes_internal(vterm, &bytes[start..breakpoint]);
                    self.prompt_detector.handle_prompt_sp(vterm);
                    start = breakpoint;
                    continue;
                }
                None => {
                    self.process_bytes_internal(vterm, &bytes[start..]);
                    break;
                }
            }
        }
    }

    fn process_bytes_internal(&mut self, vterm: &mut VTerm, bytes: &[u8]) {
        if bytes.is_empty() {
            return;
        }
        self.processor.advance(
            &mut HandlerProxy::new(vterm, &mut self.prompt_detector),
            bytes,
        );
    }
}

/// Changes reported by
#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) enum VTermChange {
    /// Kitty Keyboard protocol enabled or disabled.
    KittyKeyboard(bool),

    /// Bracketed paste enabled or disabled.
    BracketedPaste(bool),

    /// Fullscreen (alt screen) mode enabled or disabled.
    Fullscreen(bool),

    /// Toggle mouse support
    Mouse(MouseMode),

    /// Set or clear window title.
    Title(Option<String>),

    /// Set or clear working directory.
    ///
    /// The working directory is set as a file: URL
    Cwd(Option<String>),

    /// Screen has been cleared
    ClearedScreen,

    /// Scrollback should be cleared from the given scrolline.
    ClearScrollback(Scrolline),

    /// Terminal has been reset. This is generally accompanied by
    /// changes for clearing state, such as keyboard mode, bracketed
    /// paste or clearing the scrollback.
    Reset,

    /// Show or hide the cursor.
    ShowCursor(bool),

    /// If true, the application wants focus in/out reported.
    ReportFocus(bool),

    /// Report that a scrolline above the target scrolline has been
    /// unexpectedly modified.
    ///
    /// The target scrolline is set with
    /// [VTerm::track_modifications_above].
    Modified(Scrolline),

    /// Enable or disable Cursor Key Application Mode (DECCKM)
    ///
    /// This changes the sequences issued for the arrow keys.
    AppCursor(bool),

    /// Enable or disable Keypad Application Mode (DECKPAM / DECKPNM)
    ///
    /// This changes the sequences issued for the keypad keys.
    AppKeypad(bool),
}

/// Mouse mode reported to the lisp side
#[derive(Copy, Clone, PartialEq, Eq, Debug)]
pub(crate) enum MouseMode {
    Off,
    Click,
    Drag,
    Motion,
}

impl<'e> IntoLisp<'e> for VTermChange {
    fn into_lisp(self, env: &'e Env) -> Result<Value<'e>> {
        match self {
            VTermChange::KittyKeyboard(on) => env.cons(kkp_sym, on),
            VTermChange::BracketedPaste(on) => env.cons(bracketed_paste_sym, on),
            VTermChange::Fullscreen(on) => env.cons(fullscreen_sym, on),
            VTermChange::Mouse(MouseMode::Motion) => env.cons(mouse_sym, motion_sym),
            VTermChange::Mouse(MouseMode::Drag) => env.cons(mouse_sym, drag_sym),
            VTermChange::Mouse(MouseMode::Click) => env.cons(mouse_sym, click_sym),
            VTermChange::Mouse(MouseMode::Off) => env.cons(mouse_sym, nil_sym),
            VTermChange::Title(None) => env.cons(title_sym, nil_sym),
            VTermChange::Title(Some(title)) => env.cons(title_sym, title),
            VTermChange::Cwd(None) => env.cons(cwd_sym, nil_sym),
            VTermChange::Cwd(Some(url)) => env.cons(cwd_sym, url),
            VTermChange::ClearedScreen => env.cons(cleared_screen_sym, ()),
            VTermChange::ClearScrollback(limit) => env.cons(clear_scrollback_sym, limit),
            VTermChange::Reset => env.cons(reset_sym, ()),
            VTermChange::ShowCursor(on) => env.cons(cursor_sym, on),
            VTermChange::ReportFocus(on) => env.cons(report_focus_sym, on),
            VTermChange::Modified(scrolline) => env.cons(modified_sym, scrolline),
            VTermChange::AppCursor(on) => env.cons(app_cursor_sym, on),
            VTermChange::AppKeypad(on) => env.cons(app_keypad_sym, on),
        }
    }
}

#[derive(Default, Clone, Debug)]
pub(crate) struct VTermOptions {
    pub(crate) osc52: Osc52,
    pub(crate) allow_clearing_scrollback: bool,
}

impl VTermOptions {
    /// Update options from an property list.
    ///
    /// Properties:
    ///  - :osc52 nil|'only-copy|'only-paste|'copy-paste
    ///  - :allow-clearing-scrollback bool
    ///
    /// Unknown properties are ignored.
    pub(crate) fn apply_plist(&mut self, plist: Value<'_>) -> Result<()> {
        let env = plist.env;

        let member = env.call(plist_member, (plist, colon_osc52))?;
        if member.is_not_nil() {
            let osc52 = env.call(cadr, (member,))?;
            if !osc52.is_not_nil() {
                self.osc52 = Osc52::Disabled;
            } else if osc52 == *only_copy {
                self.osc52 = Osc52::OnlyCopy;
            } else if osc52 == *only_paste {
                self.osc52 = Osc52::OnlyPaste;
            } else if osc52 == *copy_paste {
                self.osc52 = Osc52::CopyPaste;
            } else {
                let _ = env.call("mistty-log", ("Unknown value for :osc52: '%s'", osc52));
            };
        }

        let member = env.call(plist_member, (plist, colon_allow_clearing_scrollback))?;
        if member.is_not_nil() {
            self.allow_clearing_scrollback = env.call(cadr, (member,))?.is_not_nil();
        }

        Ok(())
    }
}

/// Virtual Terminal for MisTTY that keeps its data in memory.
pub(crate) struct VTerm {
    inner: Term<EventAccumulator>,
    events: Rc<RefCell<VecDeque<Event>>>,

    /// Current option values.
    options: VTermOptions,

    scrollback_enabled: bool,
    render_index: RenderIndex,

    /// Scrolline that corresponds to the first terminal line
    ///
    /// This is the scrolline of the first line of scrollback, or, if
    /// it is empty, grid history or, if it is empty the terminal.
    ///
    /// This is incremented by `clear_scrollback`.
    base_scrolline: Scrolline,

    /// Rows of scrollback, taken from the grid. These rows
    /// come before the ones in the current grid, if any.
    scrollback: Vec<Row<Cell>>,

    /// Damage made by functions at the VTerm level that directly
    /// modify the grid. Such changes don't register as part of
    /// [Term::damage].
    ///
    /// Always call [VTerm::damaged_lines] and [VTerm::_damage]
    /// instead of the [Term] equivalent.
    extra_damage: GridDamage,

    /// State kept for mouse_encode
    last_cell: Option<(i64, i64)>,

    /// Changes to return to the next call to [VTerm::collect_changes].
    changes: Vec<VTermChange>,

    /// Terminal mode at the time of the last call to [VTerm::collect_changes].
    last_collected_mode: TermMode,

    /// Track terminal modifications above a given scrolline.
    modification_tracker: Option<ModificationTracker>,
}

/// Track changes above a given scrolline
struct ModificationTracker {
    target: Scrolline,

    /// Hashes of scrollines above the target.
    ///
    /// The hash is computed using fnv1a_32.
    ///
    /// - index 0 is the hash of scrolline target-1
    /// - index 1 is the hash of scrolline target-2
    ///
    /// and so one. These hashes are captured when the target is set,
    /// based on the scrolline currently visible on the terminal.
    ///
    /// Note that the hashes might reach scrolline below the current
    /// scrolline at screen top, depending on when it was created.
    /// These should be ignored.
    hashes: Vec<u32>,
}

impl VTerm {
    /// Create a new terminal with the given dimensions
    pub(crate) fn new(width: usize, height: usize, options: VTermOptions) -> Self {
        let events = Rc::new(RefCell::new(VecDeque::new()));
        let acc = EventAccumulator {
            events: Rc::clone(&events),
        };
        let config = build_config(&options, false);
        let dims = VTermDimensions::new(width, height, config.scrolling_history);
        let mut inner = Term::new(config, &dims, acc);

        // See comment on HandlerProxy
        init_grid(inner.grid_mut());

        Self {
            inner,
            events,
            base_scrolline: Scrolline(0),
            scrollback_enabled: false,
            render_index: RenderIndex::default(),
            scrollback: vec![],
            extra_damage: GridDamage::new(),
            last_cell: None,
            last_collected_mode: TermMode::default(),
            changes: vec![],
            options,
            modification_tracker: None,
        }
    }

    /// Current terminal mode.
    #[inline]
    pub(crate) fn mode(&self) -> &TermMode {
        self.inner.mode()
    }

    /// Return the current options
    #[inline]
    pub(crate) fn options(&self) -> &VTermOptions {
        &self.options
    }

    /// Update the current options.
    pub(crate) fn set_options(&mut self, options: VTermOptions) {
        if options.osc52 != self.options.osc52 {
            let config = build_config(&options, self.scrollback_enabled);
            self.inner.set_options(config);
        }
        self.options = options;
    }

    /// Read-only access to the terminal grid.
    ///
    /// WARNING: history is incomplete in the grid. To access
    /// scrollback/history, do not access rows below 0 directly but
    /// instead go through functions such as [VTerm::scrollback] that
    /// include both the scrollback in [VTerm] as the scrollback in
    /// the grid.
    #[inline]
    pub(crate) fn grid(&self) -> &Grid<Cell> {
        self.inner.grid()
    }

    /// Terminal column count.
    #[inline]
    pub(crate) fn columns(&self) -> usize {
        self.inner.columns()
    }

    /// Terminal line count.
    #[inline]
    pub(crate) fn screen_lines(&self) -> usize {
        self.inner.screen_lines()
    }

    /// Return a modifiable reference to the terminal grid.
    /// modified lines as extra damage.
    #[inline]
    pub(crate) fn grid_mut(&mut self) -> &mut Grid<Cell> {
        self.inner.grid_mut()
    }

    /// Enable scrollback.
    pub(crate) fn enable_scrollback(&mut self) {
        if !self.scrollback_enabled {
            self.inner.grid_mut().update_history(SCROLLBACK_SIZE);
            self.scrollback_enabled = true;
        }
    }

    /// Disable scrollback.
    pub(crate) fn disable_scrollback(&mut self) {
        if self.scrollback_enabled {
            self.inner.grid_mut().update_history(0);
            self.scrollback.clear();
            self.scrollback_enabled = false;
        }
    }

    /// Scrolline that correspond to the first line in the terminal,
    /// including history.
    pub(crate) fn base_scrolline(&self) -> Scrolline {
        self.base_scrolline
    }

    /// Scrolline at the top of the screen, `Line(0)`.
    pub(crate) fn scrolline_at_screen_top(&self) -> Scrolline {
        self.base_scrolline + self.scrollback_rows().filter(|r| !r.is_wrapped()).count()
    }

    /// Scrolline that correspond to the line the cursor is on.
    ///
    /// Note that this refers to a scrolline on the main screen, even
    /// when the current buffer is the alt buffer, so the scrolline might not be shown at the time
    // this is called.
    pub(crate) fn scrolline_at_cursor(&mut self) -> Scrolline {
        self.with_main_screen(|this| {
            let cursor = this.grid().cursor.point;

            this.scrolline_at_screen_top() + this.grid().count_scrollines(Line(0), cursor.line)
        })
    }

    /// Scrolline and column that correspond to the point the cursor is on.
    ///
    /// The returned column start at the beginning of the returned scrolline. If the cursor is currently
    /// on a wrapped line, the total column value may be larger than the screen width.
    ///
    /// Note that this refers to a position on the main screen, even
    /// when the current buffer is the alt buffer.
    pub(crate) fn scrolline_position_at_cursor(&mut self) -> (Scrolline, Column) {
        self.with_main_screen(|this| {
            let screen_top = this.scrolline_at_screen_top();
            let grid = this.grid();
            let cursor = grid.cursor.point;
            let scrolline = screen_top + grid.count_scrollines(Line(0), cursor.line);

            let top_line = this.top_line();
            let wrapped_lines = this
                .row_range(top_line, cursor.line)
                .rev()
                .take_while(|(_, row)| row.is_wrapped())
                .count();
            let column = cursor.column + wrapped_lines * grid.columns();

            (scrolline, column)
        })
    }

    /// Return the line that currently corresponds to the given
    /// scrolline.
    ///
    /// The returned line may be part of scrollback, with a negative
    /// index, or part of the screen with an index >= 0.
    ///
    /// If there's no corresponding line on the terminal or in the
    /// history, return None.
    pub(crate) fn terminal_line_for_scrolline(&self, scrolline: Scrolline) -> Option<Line> {
        if scrolline < self.base_scrolline {
            return None;
        }
        let mut current = self.base_scrolline();
        for (line, row) in self.all_rows() {
            if current == scrolline {
                return Some(line);
            }
            if !row.is_wrapped() {
                current += 1
            }
        }

        None
    }

    /// Change terminal size.
    pub(crate) fn resize(&mut self, width: usize, height: usize) {
        let history_size = if self.scrollback_enabled {
            SCROLLBACK_SIZE
        } else {
            0
        };
        self.inner
            .resize(VTermDimensions::new(width, height, history_size));
    }

    /// Clear scrollback from `limit` onwards.
    ///
    /// This clears both the scrollback stored in [VTerm] and the
    /// history stored in the grid, and records a
    /// [VTermChange::ClearScrollback] change for the elisp side.
    pub(crate) fn clear_scrollback(&mut self, limit: Scrolline) {
        let terminal_start = Line(0);
        let limit_line = if limit <= self.base_scrolline() {
            self.top_line()
        } else {
            self.terminal_line_for_scrolline(limit)
                .unwrap_or(terminal_start)
        };
        self.erase_scrollback_range(min(limit_line, terminal_start), terminal_start);

        // Report the call to the elisp side, so it can delete
        // whatever needs to be deleted from the scrollback on that side.
        self.changes.push(VTermChange::ClearScrollback(limit));
    }

    /// Remove everything but the beginning of the first scrolline
    /// from scrollback.
    pub(crate) fn flush_scrollback(&mut self) {
        let mut unfinished_lines = 0;
        for row in self.scrollback_rows().rev() {
            if row.is_wrapped() {
                unfinished_lines += 1;
            } else {
                break;
            }
        }
        self.erase_scrollback_range(self.top_line(), Line(-unfinished_lines));
    }

    /// Erase arbitrary lines from scrollback.
    ///
    /// If lines are erased at the beginning of scrollback, the base
    /// scrolline might be moved.
    fn erase_scrollback_range(&mut self, start: Line, end: Line) {
        assert!(start <= end, "Invalid row range {start} > {end}");
        let top_line = self.top_line();
        assert!(
            start >= top_line,
            "Invalid range start {start} < {top_line}"
        );
        assert!(end <= Line(0), "Invalid range end {end} > 0");
        if start == end {
            return;
        }

        let mut removed_scrollines = 0;
        let track_removed_scrolline = start == top_line;
        let grid_topmost = self.inner.grid().topmost_line();

        if start < grid_topmost {
            let sb_start = (start.0 - top_line.0) as usize;
            let sb_end = (end.min(grid_topmost).0 - top_line.0) as usize;
            if track_removed_scrolline {
                removed_scrollines += self.scrollback[sb_start..sb_end]
                    .iter()
                    .filter(|r| !r.is_wrapped())
                    .count();
            }
            self.scrollback.drain(sb_start..sb_end);
        }

        // Drop from the grid. It's worth it to keep scrollback lines
        // in the grid as much as possible, rather than calling
        // move_history() at the beginning of this function, as
        // alacritty will then re-flow these lines when the terminal
        // is resized.
        if end > grid_topmost {
            let grid_start = start.max(grid_topmost);
            let grid_end = end;
            let grid = self.inner.grid_mut();
            let grid_history_size = grid.history_size();

            if track_removed_scrolline {
                removed_scrollines += grid
                    .ranged_iter(grid_start, grid_end)
                    .filter(|(_, r)| !r.is_wrapped())
                    .count();
            }

            let drop_count = grid_end.0 - grid_start.0;
            let new_history_size = grid_history_size - drop_count as usize;
            if new_history_size == 0 {
                grid.clear_history();
            } else {
                if grid_start > grid_topmost {
                    let mut tmp = Row::new(grid.columns());
                    for line in (grid_topmost.0..grid_start.0).rev() {
                        std::mem::swap(&mut grid[Line(line)], &mut tmp);
                        std::mem::swap(&mut grid[Line(line + drop_count)], &mut tmp);
                    }
                }
                grid.update_history(new_history_size);
                grid.update_history(SCROLLBACK_SIZE);
            }
        }

        if track_removed_scrolline {
            self.base_scrolline += removed_scrollines;
        }
    }

    /// Store grid history into [VTerm]'s scrollback buffer.
    ///
    /// Call this before making a change that would otherwise lose or
    /// hide grid history, such as reset or swapping to the alt
    /// buffer.
    fn move_history(&mut self) {
        let grid: &mut Grid<Cell> = self.inner.grid_mut();
        for line in grid.topmost_line().0..0 {
            let line = Line(line);
            let row = &mut grid[line];
            let mut copy = Row::new(row.len());
            std::mem::swap(row, &mut copy);
            self.scrollback.push(copy);
        }
        grid.clear_history();
    }

    /// Number of terminal lines in the scrollback.
    pub(crate) fn scrollback_row_count(&self) -> usize {
        self.scrollback.len() + self.inner.grid().history_size()
    }

    /// First line of scrollback or the terminal.
    ///
    /// This is the first line returned by [VTerm::all_rows].
    pub(crate) fn top_line(&self) -> Line {
        Line(-(self.scrollback_row_count() as i32))
    }

    /// Return all scrollback rows.
    ///
    /// This returns the rows from [Self::scrollback] then the rows
    /// from the grid, before line 0. There are
    /// [VTerm::scrollback_row_count] rows.
    pub(crate) fn scrollback_rows(&self) -> impl DoubleEndedIterator<Item = &Row<Cell>> {
        self.scrollback
            .iter()
            .chain(self.inner.grid().history_iter().map(|(_, row)| row))
    }

    /// Return all rows, from scrollback to the end of the screen.
    ///
    /// Note that negative lines may reference lines in scrollback
    /// which might not exist in the grid. Positive lines always
    /// reference existing screen lines.
    fn all_rows(&self) -> impl DoubleEndedIterator<Item = (Line, &Row<Cell>)> {
        let top_line = self.top_line();

        self.scrollback
            .iter()
            .enumerate()
            .map(move |(i, r)| (top_line + (i as i32), r))
            .chain(
                self.grid()
                    .ranged_iter(self.grid().topmost_line(), self.bottommost_line() + 1),
            )
    }

    /// Return a subset of the rows.
    ///
    /// This includes rows in scrollback as well as rows on the screen. Rows in scrollback are indexed
    /// as [Line] with negative values, even when they're not on the grid anymore.
    ///
    /// Panics if give invalid or out-of-bounds `start` and `end`.
    pub(crate) fn row_range(
        &self,
        start: Line,
        end: Line,
    ) -> impl DoubleEndedIterator<Item = (Line, &Row<Cell>)> {
        assert!(start <= end, "Invalid row range {start} > {end}");
        let grid_topmost = self.grid().topmost_line();
        if start >= grid_topmost {
            Either::Left(self.grid().ranged_iter(start, end))
        } else {
            let min_start = Line(-(self.scrollback_row_count() as i32));
            assert!(start >= min_start, "Invalid row range {start} too low");
            let sb_start = (start.0 - min_start.0) as usize;
            let sb_end = (end.min(grid_topmost).0 - min_start.0) as usize;
            let sb_iter = self.scrollback[sb_start..sb_end]
                .iter()
                .enumerate()
                .map(move |(i, r)| (start + (i as i32), r));
            let grid_iter = self.grid().ranged_iter(grid_topmost, end.max(grid_topmost));
            Either::Right(sb_iter.chain(grid_iter))
        }
    }

    /// Return lines within the given scrolline ranges.
    ///
    /// Panics if given invalid or out-of-bounds `start` and `end`.
    pub(crate) fn scrolline_range(
        &self,
        start: Scrolline,
        end: Scrolline,
    ) -> impl Iterator<Item = (Line, &Row<Cell>)> {
        assert!(start <= end, "Invalid scrolline range {start} > {end}");
        assert!(
            start >= self.base_scrolline,
            "Invalid scrolline {start}, before base."
        );

        let mut cur = self.base_scrolline();
        self.all_rows()
            .map(move |(l, r)| {
                let sl = cur;
                if !r.is_wrapped() {
                    cur += 1;
                }

                (sl, l, r)
            })
            .skip_while(move |(sl, _, _)| *sl < start)
            .take_while(move |(sl, _, _)| *sl < end)
            .map(|(_, l, r)| (l, r))
    }

    /// Return the last line available in the virtual terminal, that
    /// corresponds to the bottom of the screen.
    #[inline]
    pub(crate) fn bottommost_line(&self) -> Line {
        self.inner.grid().bottommost_line()
    }

    /// Return the current position of the cursor in the terminal.
    #[inline]
    pub(crate) fn cursor_point(&self) -> Point {
        self.inner.grid().cursor.point
    }

    /// Process accumulated events and prepare data to send to the PTY.
    ///
    /// Returns response data to be sent to the PTY.
    ///
    /// Some other events, like window Title events are stored for
    /// later and returned as part of [VTerm::collect_changes].
    ///
    /// This should be called right after calling 'process_bytes' to
    /// avoid delaying responses.
    pub(crate) fn prepare_responses(&mut self, env: &Env) -> Result<Vec<String>> {
        let mut pty_writes = vec![];
        let mut changes = vec![];
        let mut events = self.events.borrow_mut();
        while let Some(event) = events.pop_front() {
            match event {
                Event::PtyWrite(data) => {
                    pty_writes.push(data);
                }
                Event::ColorRequest(index, rgb_to_seq) => {
                    if let Some(named) = render::named_color_for_color_request(index)
                        && let Some(color) =
                            render::to_emacs_color_rgb(env, Color::Named(named), true)?
                    {
                        pty_writes.push(rgb_to_seq(color));
                    }
                }
                Event::Title(title) => {
                    changes.push(VTermChange::Title(Some(title)));
                }
                Event::ResetTitle => {
                    changes.push(VTermChange::Title(None));
                }

                Event::ClipboardStore(clipboard, data) => match clipboard {
                    ClipboardType::Clipboard => {
                        env.call(kill_new, (data,))?;
                    }
                    ClipboardType::Selection => {}
                },
                Event::ClipboardLoad(clipboard, formatter) => match clipboard {
                    ClipboardType::Clipboard => {
                        let data: Option<String> = env
                            .call(current_kill, (0,))
                            .and_then(|v| v.into_rust())
                            .unwrap_or(None);
                        if let Some(data) = data {
                            pty_writes.push(formatter(&data));
                        }
                    }
                    ClipboardType::Selection => {}
                },
                Event::MouseCursorDirty | Event::CursorBlinkingChange => {}
                Event::TextAreaSizeRequest(_) => {}
                Event::Wakeup | Event::Bell | Event::Exit | Event::ChildExit(_) => {}
            };
        }

        self.changes.append(&mut changes);

        Ok(pty_writes)
    }

    /// Tell VTerm to report modifications above the given `target` scrolline.
    ///
    /// Tracking modification only applies to the main buffer.
    pub(crate) fn track_modifications_above(&mut self, target: Scrolline) {
        let screen_top = self.scrolline_at_screen_top();
        if target <= screen_top {
            self.modification_tracker = None;
            return;
        }

        self.with_main_screen(|this| {
            this.modification_tracker = Some(match this.modification_tracker.take() {
                // create new
                None => ModificationTracker {
                    target,
                    hashes: this.hash_lines(screen_top, target),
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
                    let mut new_hashes = this.hash_lines(t.target, target);
                    t.hashes.truncate(t.target - screen_top);
                    new_hashes.append(&mut t.hashes);
                    std::mem::swap(&mut t.hashes, &mut new_hashes);
                    t.target = target;

                    t
                }
                // replace existing
                Some(t) if t.target < target => ModificationTracker {
                    target,
                    hashes: this.hash_lines(screen_top, target),
                },
                // tracker.target = target, keep it
                Some(t) => t,
            });
        });
    }

    /// Collect events to send back to the lisp side.
    pub(crate) fn collect_changes(&mut self) -> Result<Vec<VTermChange>> {
        let mut changes = self.collect_mode_changes();
        changes.append(&mut self.changes);

        if let Some(modified) = self.detect_modifications() {
            changes.push(VTermChange::Modified(modified));
        }

        Ok(changes)
    }

    /// Report current terminal modes as [VTermChange] that can be turned into an alist.
    ///
    /// The result is a subset of what [collect_changes] returns.
    pub(crate) fn mode_alist(&self) -> Vec<VTermChange> {
        mode_diff(TermMode::NONE, *self.mode())
    }

    /// Report changes to [TermMode] since the last call to [VTerm::collect_mode_changes].
    fn collect_mode_changes(&mut self) -> Vec<VTermChange> {
        let before = self.last_collected_mode;
        let mode = *self.mode();
        self.last_collected_mode = mode;

        mode_diff(before, mode)
    }

    /// Return the tag that identifies the last render operation.
    pub(crate) fn current_render_index(&self) -> RenderIndex {
        self.render_index
    }

    /// Increment and return a tag that identifies a render operation.
    pub(crate) fn next_render_index(&mut self) -> RenderIndex {
        self.render_index.increment();

        self.render_index
    }

    /// Clear dead trailing spaces left on `scrolline` after inserting `content`
    /// at character position `pos_in_line` within `scrolline`.
    pub(crate) fn detect_dead_spaces_after_insert(
        &mut self,
        content: &str,
        scrolline: Scrolline,
        pos_in_line: usize,
    ) {
        let Some((first_line, _)) = content.split_once('\n') else {
            return;
        };
        let real_trailing_ws = first_line.chars().rev().take_while(|&c| c == ' ').count();

        let Some(line) = self.terminal_line_for_scrolline(scrolline) else {
            return;
        };
        if line < Line(0) {
            return;
        }

        let row = &self.grid()[line];
        let Some((end_col, _)) = row.iter().rev().find(|(_, cell)| !cell.is_clear()) else {
            return;
        };

        let mut chars: usize = row
            .iter_to(end_col + 1)
            .map(|(_, cell)| cell.char_count())
            .sum();
        let mut clear_from = end_col + 1;
        for (col, cell) in row.iter_to(end_col + 1).rev() {
            let cell_chars = cell.char_count();
            if cell.c == ' ' && cell_chars == 1 && chars - cell_chars >= pos_in_line {
                chars -= cell_chars;
                clear_from = col;
            } else {
                break;
            }
        }

        clear_from = (clear_from + real_trailing_ws).min(end_col + 1);
        if clear_from <= end_col {
            let row = &mut self.grid_mut()[line];
            for col in clear_from.0..=end_col.0 {
                let cell = &mut row[Column(col)];
                if cell.c == ' ' {
                    cell.flags.set(Flags::DIM, false);
                }
            }
            self.extra_damage.add(line);
        }
    }

    /// Return the set of lines to refresh, `None` to refresh the whole screen.
    ///
    /// If there are no changes, return an empty vector.
    ///
    /// This returns the terminal lines modified since last call to [VTerm::reset_damage].
    pub(crate) fn damaged_lines(&mut self) -> Option<Vec<Line>> {
        self.extra_damage.damaged_lines(self.inner.damage())
    }

    /// Reset damage, so the next call to [VTerm::damaged_lines]
    /// returns an empty vector.
    pub(crate) fn reset_damage(&mut self) {
        self.extra_damage.reset();
        self.inner.reset_damage();
    }

    pub(crate) fn add_damage(&mut self, line: Line) {
        self.extra_damage.add(line);
    }

    /// Return state for mouse_encode
    pub(crate) fn last_cell(&mut self) -> &mut Option<(i64, i64)> {
        &mut self.last_cell
    }

    /// Record a change to report to the next call to [VTerm::collect_changes].
    fn record(&mut self, change: VTermChange) {
        self.changes.push(change)
    }

    /// Hashes of scrollines betwen start (inclusive) and end
    /// (exclusive).
    ///
    /// The hash is computed using fnv1a_32.
    ///
    /// The hashes are returned in the reverse order, from end to start:
    ///
    /// - index 0 is the hash of scrolline end-1
    /// - index 1 is the hash of scrolline end-2
    /// - ...
    /// - index N is the hash of scrolline end
    fn hash_lines(&self, start: Scrolline, end: Scrolline) -> Vec<u32> {
        assert!(!self.mode().intersects(TermMode::ALT_SCREEN));

        let mut hashes = vec![];
        let mut hasher = Fnv1aHasher::new();
        let mut buf = String::new();
        for (_, row) in self.scrolline_range(start, end) {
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

    /// If tracking modification, check the current buffer and report the earliest
    /// tracked scrolline that was modified.
    fn detect_modifications(&mut self) -> Option<Scrolline> {
        if !self.mode().intersects(TermMode::ALT_SCREEN)
            && let Some(tracker) = &self.modification_tracker
        {
            let screen_top = self.scrolline_at_screen_top();
            if tracker.target > screen_top {
                let hashes = self.hash_lines(screen_top, tracker.target);
                if let Some(index) = std::iter::zip(&tracker.hashes, hashes)
                    .enumerate()
                    .rfind(|(_, (h1, h2))| **h1 != *h2)
                    .map(|(index, _)| index)
                {
                    let modified = tracker.target - index - 1;

                    self.track_modifications_above(modified);
                    return Some(modified);
                }
            }
        }

        None
    }

    fn with_main_screen<F, T>(&mut self, func: F) -> T
    where
        F: FnOnce(&mut Self) -> T,
    {
        let alt_buf = self.mode().intersects(TermMode::ALT_SCREEN);
        if alt_buf {
            self.inner.swap_alt();
        }

        let ret = func(self);

        if alt_buf {
            self.inner.swap_alt();
        }
        assert_eq!(alt_buf, self.mode().intersects(TermMode::ALT_SCREEN));

        ret
    }
}

/// Report changes between `before` and `mode`.
fn mode_diff(before: TermMode, mode: TermMode) -> Vec<VTermChange> {
    let mut reports = vec![];
    let kkp_on = mode.intersects(TermMode::KITTY_KEYBOARD_PROTOCOL);
    if kkp_on != before.intersects(TermMode::KITTY_KEYBOARD_PROTOCOL) {
        reports.push(VTermChange::KittyKeyboard(kkp_on));
    }

    let bp_on = mode.intersects(TermMode::BRACKETED_PASTE);
    if bp_on != before.intersects(TermMode::BRACKETED_PASTE) {
        reports.push(VTermChange::BracketedPaste(bp_on));
    }

    let fs_on = mode.intersects(TermMode::ALT_SCREEN);
    if fs_on != before.intersects(TermMode::ALT_SCREEN) {
        reports.push(VTermChange::Fullscreen(fs_on));
    }

    let mouse_flags = TermMode::MOUSE_REPORT_CLICK | TermMode::MOUSE_DRAG | TermMode::MOUSE_MOTION;
    let mouse = mode.intersection(mouse_flags);
    if mouse != before.intersection(mouse_flags) {
        reports.push(VTermChange::Mouse(
            if mouse.intersects(TermMode::MOUSE_MOTION) {
                MouseMode::Motion
            } else if mouse.intersects(TermMode::MOUSE_DRAG) {
                MouseMode::Drag
            } else if mouse.intersects(TermMode::MOUSE_REPORT_CLICK) {
                MouseMode::Click
            } else {
                MouseMode::Off
            },
        ));
    }

    let on = mode.intersects(TermMode::SHOW_CURSOR);
    if on != before.intersects(TermMode::SHOW_CURSOR) {
        reports.push(VTermChange::ShowCursor(on));
    }

    let on = mode.intersects(TermMode::FOCUS_IN_OUT);
    if on != before.intersects(TermMode::FOCUS_IN_OUT) {
        reports.push(VTermChange::ReportFocus(on));
    }

    let on = mode.intersects(TermMode::APP_CURSOR);
    if on != before.intersects(TermMode::APP_CURSOR) {
        reports.push(VTermChange::AppCursor(on));
    }

    let on = mode.intersects(TermMode::APP_KEYPAD);
    if on != before.intersects(TermMode::APP_KEYPAD) {
        reports.push(VTermChange::AppKeypad(on));
    }

    reports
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

/// Set flags on a newly-created or reset grid.
fn init_grid(grid: &mut alacritty_terminal::Grid<Cell>) {
    grid.cursor.template.flags |= Flags::DIM;
}

/// Simple dimensions for VTerm.
struct VTermDimensions {
    width: usize,
    height: usize,
    history_size: usize,
}

impl VTermDimensions {
    fn new(width: usize, height: usize, history_size: usize) -> Self {
        Self {
            width,
            height,
            history_size,
        }
    }
}

impl Dimensions for VTermDimensions {
    fn total_lines(&self) -> usize {
        self.height + self.history_size
    }

    fn screen_lines(&self) -> usize {
        self.height
    }

    fn columns(&self) -> usize {
        self.width
    }
}

/// Accumulate terminal events and return when needed.
pub(crate) struct EventAccumulator {
    events: Rc<RefCell<VecDeque<Event>>>,
}

impl EventListener for EventAccumulator {
    fn send_event(&self, event: Event) {
        self.events.borrow_mut().push_back(event);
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
struct HandlerProxy<'a> {
    vterm: &'a mut VTerm,
    prompt_detector: &'a mut PromptDetector,
}

impl<'a> HandlerProxy<'a> {
    fn new(vterm: &'a mut VTerm, prompt_detector: &'a mut PromptDetector) -> Self {
        Self {
            vterm,
            prompt_detector,
        }
    }

    fn clear_scrollback(self: &mut Self) {
        let origin = Scrolline(0);
        let limit = if self.vterm.options.allow_clearing_scrollback {
            origin
        } else {
            self.prompt_detector
                .current_prompt()
                .map(|p| p.end.unwrap_or(p.start))
                .unwrap_or(origin)
        };
        self.vterm.clear_scrollback(limit);
    }
}

impl<'a> Handler for HandlerProxy<'a> {
    fn terminal_attribute(&mut self, attr: Attr) {
        match attr {
            Attr::Reset => {
                self.vterm.inner.terminal_attribute(attr);
                self.vterm
                    .grid_mut()
                    .cursor
                    .template
                    .flags
                    .set(Flags::DIM, true);
            }
            Attr::Dim => {}
            Attr::CancelBoldDim => {
                self.vterm.inner.terminal_attribute(Attr::CancelBold);
            }
            _ => {
                self.vterm.inner.terminal_attribute(attr);
            }
        }
    }

    //=== everything below this point just delegates to inner
    //
    // WARNING: if a new method is added to Handler in a new version
    // of the vte crate, it needs to be delegated here, too.

    fn set_title(&mut self, title: Option<String>) {
        self.vterm.inner.set_title(title);
    }

    fn set_cursor_style(&mut self, s: Option<ansi::CursorStyle>) {
        self.vterm.inner.set_cursor_style(s);
    }

    fn set_cursor_shape(&mut self, shape: ansi::CursorShape) {
        self.vterm.inner.set_cursor_shape(shape);
    }

    fn input(&mut self, c: char) {
        self.vterm.inner.input(c);
    }

    fn goto(&mut self, line: i32, col: usize) {
        self.vterm.inner.goto(line, col);
    }

    fn goto_line(&mut self, line: i32) {
        self.vterm.inner.goto_line(line);
    }

    fn goto_col(&mut self, col: usize) {
        self.vterm.inner.goto_col(col);
    }

    fn insert_blank(&mut self, n: usize) {
        self.vterm.inner.insert_blank(n);
    }

    fn move_up(&mut self, n: usize) {
        self.vterm.inner.move_up(n);
    }

    fn move_down(&mut self, n: usize) {
        self.vterm.inner.move_down(n);
    }

    fn identify_terminal(&mut self, intermediate: Option<char>) {
        self.vterm.inner.identify_terminal(intermediate);
    }

    fn device_status(&mut self, n: usize) {
        self.vterm.inner.device_status(n);
    }

    fn move_forward(&mut self, col: usize) {
        self.vterm.inner.move_forward(col);
    }

    fn move_backward(&mut self, col: usize) {
        self.vterm.inner.move_backward(col);
    }

    fn move_down_and_cr(&mut self, row: usize) {
        self.vterm.inner.move_down_and_cr(row);
    }

    fn move_up_and_cr(&mut self, row: usize) {
        self.vterm.inner.move_up_and_cr(row);
    }

    fn put_tab(&mut self, count: u16) {
        self.vterm.inner.put_tab(count);
    }

    fn backspace(&mut self) {
        self.vterm.inner.backspace();
    }

    fn carriage_return(&mut self) {
        self.vterm.inner.carriage_return();
    }

    fn linefeed(&mut self) {
        self.vterm.inner.linefeed();
    }

    fn bell(&mut self) {
        self.vterm.inner.bell();
    }

    fn substitute(&mut self) {
        self.vterm.inner.substitute();
    }

    fn newline(&mut self) {
        self.vterm.inner.newline();
    }

    fn set_horizontal_tabstop(&mut self) {
        self.vterm.inner.set_horizontal_tabstop();
    }

    fn scroll_up(&mut self, n: usize) {
        self.vterm.inner.scroll_up(n);
    }

    fn scroll_down(&mut self, n: usize) {
        self.vterm.inner.scroll_down(n);
    }

    fn insert_blank_lines(&mut self, n: usize) {
        self.vterm.inner.insert_blank_lines(n);
    }

    fn delete_lines(&mut self, n: usize) {
        self.vterm.inner.delete_lines(n);
    }

    fn erase_chars(&mut self, n: usize) {
        self.vterm.inner.erase_chars(n);
    }

    fn delete_chars(&mut self, n: usize) {
        self.vterm.inner.delete_chars(n);
    }

    fn move_backward_tabs(&mut self, count: u16) {
        self.vterm.inner.move_backward_tabs(count);
    }

    fn move_forward_tabs(&mut self, count: u16) {
        self.vterm.inner.move_forward_tabs(count);
    }

    fn save_cursor_position(&mut self) {
        self.vterm.inner.save_cursor_position();
    }

    fn restore_cursor_position(&mut self) {
        self.vterm.inner.restore_cursor_position();
    }

    fn clear_line(&mut self, mode: ansi::LineClearMode) {
        self.vterm.inner.clear_line(mode);
    }

    fn clear_screen(&mut self, mode: ClearMode) {
        match mode {
            ClearMode::Saved => {
                if !self.vterm.mode().intersects(TermMode::ALT_SCREEN) {
                    self.clear_scrollback();
                }
            }
            ClearMode::All => {
                if self.vterm.mode().intersects(TermMode::ALT_SCREEN) {
                    self.vterm.inner.clear_screen(ClearMode::All);
                    return;
                }
                // If there is an active prompt, discard everything in
                // or below the prompt
                // TODO: Handle prompts starting in scrollback (terminal_line < Line(0)).
                if let Some(prompt) = self.prompt_detector.current_prompt()
                    && prompt.is_active()
                    && let Some(terminal_line) =
                        self.vterm.terminal_line_for_scrolline(prompt.start)
                {
                    self.vterm.grid_mut().reset_region(terminal_line..)
                }
                // Avoid calling ClearMode::All (clear_viewport) on an
                // empty screen, as alacritty_terminal scrolls 1 blank
                // line into history when history_size() == 0.
                if self.vterm.grid().screen_iter().any(|(_, r)| !r.is_clear()) {
                    self.vterm.inner.clear_screen(ClearMode::All);
                }
                self.vterm.record(VTermChange::ClearedScreen);
            }
            ClearMode::Below | ClearMode::Above => {
                self.vterm.inner.clear_screen(mode);
            }
        }
    }

    fn clear_tabs(&mut self, mode: ansi::TabulationClearMode) {
        self.vterm.inner.clear_tabs(mode);
    }

    fn set_tabs(&mut self, interval: u16) {
        self.vterm.inner.set_tabs(interval);
    }

    fn reset_state(&mut self) {
        self.vterm.inner.clear_screen(ClearMode::All);
        // move history to VTerm.scrollback for safekeeping, as
        // reset_state() would erase everything.
        self.vterm.move_history();
        self.clear_scrollback();

        self.prompt_detector
            .reset(self.vterm.scrolline_at_screen_top());
        self.vterm.inner.reset_state();
        init_grid(self.vterm.inner.grid_mut());
        self.vterm.record(VTermChange::Reset);
        self.vterm.modification_tracker = None;
    }

    fn reverse_index(&mut self) {
        self.vterm.inner.reverse_index();
    }

    fn set_mode(&mut self, mode: ansi::Mode) {
        self.vterm.inner.set_mode(mode);
    }

    fn unset_mode(&mut self, mode: ansi::Mode) {
        self.vterm.inner.unset_mode(mode);
    }

    fn report_mode(&mut self, mode: ansi::Mode) {
        self.vterm.inner.report_mode(mode);
    }

    fn set_private_mode(&mut self, mode: PrivateMode) {
        match mode {
            PrivateMode::Named(NamedPrivateMode::SwapScreenAndSetRestoreCursor) => {
                if !self.vterm.inner.mode().contains(TermMode::ALT_SCREEN) {
                    self.vterm.move_history();
                }
            }
            PrivateMode::Named(NamedPrivateMode::BracketedPaste) => {
                self.prompt_detector.set_bracketed_paste(self.vterm, true);
            }
            _ => {}
        }
        self.vterm.inner.set_private_mode(mode);
    }

    fn unset_private_mode(&mut self, mode: PrivateMode) {
        if let PrivateMode::Named(NamedPrivateMode::BracketedPaste) = mode {
            self.prompt_detector.set_bracketed_paste(self.vterm, false);
        }

        self.vterm.inner.unset_private_mode(mode);
    }

    fn report_private_mode(&mut self, mode: PrivateMode) {
        self.vterm.inner.report_private_mode(mode);
    }

    fn set_scrolling_region(&mut self, top: usize, bottom: Option<usize>) {
        self.vterm.inner.set_scrolling_region(top, bottom);
    }

    fn set_keypad_application_mode(&mut self) {
        self.vterm.inner.set_keypad_application_mode();
    }

    fn unset_keypad_application_mode(&mut self) {
        self.vterm.inner.unset_keypad_application_mode();
    }

    fn set_active_charset(&mut self, index: ansi::CharsetIndex) {
        self.vterm.inner.set_active_charset(index);
    }

    fn configure_charset(&mut self, index: ansi::CharsetIndex, charset: ansi::StandardCharset) {
        self.vterm.inner.configure_charset(index, charset);
    }

    fn set_color(&mut self, index: usize, color: ansi::Rgb) {
        self.vterm.inner.set_color(index, color);
    }

    fn dynamic_color_sequence(&mut self, prefix: String, index: usize, terminator: &str) {
        self.vterm
            .inner
            .dynamic_color_sequence(prefix, index, terminator);
    }

    fn reset_color(&mut self, index: usize) {
        self.vterm.inner.reset_color(index);
    }

    fn clipboard_store(&mut self, clipboard: u8, base64: &[u8]) {
        self.vterm.inner.clipboard_store(clipboard, base64);
    }

    fn clipboard_load(&mut self, clipboard: u8, terminator: &str) {
        self.vterm.inner.clipboard_load(clipboard, terminator);
    }

    fn decaln(&mut self) {
        self.vterm.inner.decaln();
    }

    fn push_title(&mut self) {
        self.vterm.inner.push_title();
    }

    fn pop_title(&mut self) {
        self.vterm.inner.pop_title();
    }

    fn text_area_size_pixels(&mut self) {
        self.vterm.inner.text_area_size_pixels();
    }

    fn text_area_size_chars(&mut self) {
        self.vterm.inner.text_area_size_chars();
    }

    fn set_hyperlink(&mut self, hyperlink: Option<ansi::Hyperlink>) {
        self.vterm.inner.set_hyperlink(hyperlink);
    }

    fn set_mouse_cursor_icon(&mut self, icon: ansi::cursor_icon::CursorIcon) {
        self.vterm.inner.set_mouse_cursor_icon(icon);
    }

    fn report_keyboard_mode(&mut self) {
        self.vterm.inner.report_keyboard_mode();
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
        self.vterm.inner.set_keyboard_mode(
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
        self.vterm.inner.push_keyboard_mode(if mode.is_empty() {
            KeyboardModes::empty()
        } else {
            KeyboardModes::DISAMBIGUATE_ESC_CODES
        });
    }

    fn pop_keyboard_modes(&mut self, to_pop: u16) {
        self.vterm.inner.pop_keyboard_modes(to_pop);
    }

    fn set_modify_other_keys(&mut self, _mode: ModifyOtherKeys) {
        // unsupported
        self.vterm
            .inner
            .set_modify_other_keys(ModifyOtherKeys::Reset);
    }

    fn report_modify_other_keys(&mut self) {
        self.vterm.inner.report_modify_other_keys();
    }

    fn set_scp(&mut self, char_path: ansi::ScpCharPath, update_mode: ansi::ScpUpdateMode) {
        self.vterm.inner.set_scp(char_path, update_mode);
    }

    /// OSC 133 A
    fn prompt_start(&mut self, args: ansi::KeyValueArgs<'_>) {
        self.prompt_detector
            .osc133_prompt_start(self.vterm, args.get("click_events") == Some("1"));
    }

    /// OSC 133 B
    fn command_start(&mut self) {
        self.prompt_detector.osc133_command_start(self.vterm);
    }

    /// OSC 133 C
    fn command_executed(&mut self, args: ansi::KeyValueArgs<'_>) {
        if let Some(cmdline) = args.get("cmdline_url") {
            self.prompt_detector.osc_133_cmdline(cmdline);
        }
        self.prompt_detector.osc133_command_end(self.vterm);
    }

    /// OSC 133 D
    fn command_finished(&mut self, exit_status: Option<u8>) {
        self.prompt_detector
            .osc133_command_finished(self.vterm, exit_status);
    }

    /// OSC 7
    fn set_cwd(&mut self, url: Option<&str>) {
        self.vterm.record(VTermChange::Cwd(url.map(str::to_string)));
    }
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
    use super::*;
    use crate::testing::row_to_string;

    struct Fixture {
        vterm: VTerm,
        processor: VTermProcessor,
    }

    impl Fixture {
        fn setup() -> Self {
            Self {
                vterm: VTerm::new(10, 3, VTermOptions::default()),
                processor: VTermProcessor::new(),
            }
        }

        fn handler(&mut self) -> HandlerProxy<'_> {
            HandlerProxy::new(&mut self.vterm, &mut self.processor.prompt_detector)
        }

        fn process_bytes(&mut self, bytes: &[u8]) {
            self.processor.process_bytes(&mut self.vterm, bytes);
        }
    }

    #[test]
    fn scrollback_empty() {
        let mut fixture = Fixture::setup();
        let vterm = &mut fixture.vterm;

        vterm.enable_scrollback();

        assert_eq!(0, vterm.scrollback_row_count());
        assert_eq!(0, vterm.scrollback_rows().count());
    }

    #[test]
    fn disabled_scrollback() {
        let mut fixture = Fixture::setup();

        fixture.vterm.disable_scrollback();

        // fill and scroll terminal
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        // scrollback remains empty
        let vterm = &fixture.vterm;
        assert_eq!(0, vterm.scrollback_row_count());
        assert_eq!(0, vterm.scrollback_rows().count());
    }

    #[test]
    fn scrollback_from_grid() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // fill and scroll terminal
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        // the first three lines are no included into history
        let vterm = &fixture.vterm;
        assert_eq!(3, vterm.scrollback_row_count());
        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn scrollback_after_move() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // fill and scroll terminal, putting 3 rows into history
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &mut fixture.vterm;
        vterm.move_history();

        // grid history is empty
        assert_eq!(0, vterm.grid().history_size());

        // the three lines are still available in VTerm.scrollback
        assert_eq!(3, vterm.scrollback_row_count());
        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn scrollback_merged() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // fill and scroll terminal, putting 3 rows into history
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();

        fixture.process_bytes(b"line 6\r\nline 7\r\n");
        let vterm = &fixture.vterm;
        assert_eq!(2, vterm.grid().history_size());

        // 3 rows are in VTerm.scrollback, 2 in grid history
        assert_eq!(5, vterm.scrollback_row_count());
        assert_eq!(
            vec!["line 1", "line 2", "line 3", "line 4", "line 5"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn scrollback_append() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();

        fixture.process_bytes(b"line 6\r\nline 7\r\n");
        let vterm = &mut fixture.vterm;

        assert_eq!(2, vterm.grid().history_size());
        vterm.move_history();

        // Everything is now in VTerm::scrollback; make sure it was
        // handled properly.

        assert_eq!(5, vterm.scrollback_row_count());
        assert_eq!(
            vec!["line 1", "line 2", "line 3", "line 4", "line 5"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn clear_scrollback() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();

        fixture.process_bytes(b"line 6\r\nline 7\r\n");
        let vterm = &mut fixture.vterm;
        assert_eq!(2, vterm.grid().history_size());

        // this should clear both the scrollback in VTerm::scrollback and the grid history
        vterm.clear_scrollback(Scrolline(0));

        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(0, vterm.scrollback_row_count());
    }

    #[test]
    fn erase_scrollback_range_empty() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // Empty range on empty scrollback
        fixture.vterm.erase_scrollback_range(Line(0), Line(0));
        assert_eq!(0, fixture.vterm.scrollback_row_count());
        assert_eq!(Scrolline(0), fixture.vterm.base_scrolline());

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 6\r\nline 7\r\n");

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-5), Line(-5));
        vterm.erase_scrollback_range(Line(-2), Line(-2));
        vterm.erase_scrollback_range(Line(0), Line(0));

        assert_eq!(5, vterm.scrollback_row_count());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(
            vec!["line 1", "line 2", "line 3", "line 4", "line 5"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_all() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 6\r\nline 7\r\n");

        let vterm = &mut fixture.vterm;
        assert_eq!(5, vterm.scrollback_row_count());
        vterm.erase_scrollback_range(vterm.top_line(), Line(0));

        assert_eq!(0, vterm.scrollback_row_count());
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(5), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
    }

    #[test]
    fn erase_scrollback_range_scrollback_prefix() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 4 rows in VTerm.scrollback ("line 1".."line 4"), 2 in grid history ("line 5", "line 6")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 7\r\nline 8\r\n");

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-6), Line(-4));

        assert_eq!(2, vterm.scrollback.len());
        assert_eq!(2, vterm.grid().history_size());
        assert_eq!(Scrolline(2), vterm.base_scrolline());
        assert_eq!(Scrolline(6), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 3", "line 4", "line 5", "line 6"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_scrollback_middle() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 4 rows in VTerm.scrollback ("line 1".."line 4"), 2 in grid history ("line 5", "line 6")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 7\r\nline 8\r\n");

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-5), Line(-3));

        assert_eq!(2, vterm.scrollback.len());
        assert_eq!(2, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(4), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 4", "line 5", "line 6"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_scrollback_suffix() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 4 rows in VTerm.scrollback ("line 1".."line 4"), 2 in grid history ("line 5", "line 6")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 7\r\nline 8\r\n");

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-4), Line(-2));

        assert_eq!(2, vterm.scrollback.len());
        assert_eq!(2, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(4), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 2", "line 5", "line 6"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_scrollback_all() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 4 rows in VTerm.scrollback ("line 1".."line 4"), 2 in grid history ("line 5", "line 6")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 7\r\nline 8\r\n");

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-6), Line(-2));

        assert_eq!(0, vterm.scrollback.len());
        assert_eq!(2, vterm.grid().history_size());
        assert_eq!(Scrolline(4), vterm.base_scrolline());
        assert_eq!(Scrolline(6), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 5", "line 6"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_grid_prefix() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 2 rows in VTerm.scrollback ("line 1", "line 2"), 5 in grid history ("line 3".."line 7")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 5\r\nline 6\r\nline 7\r\nline 8\r\nline 9\r\n");

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-5), Line(-3));

        assert_eq!(2, vterm.scrollback.len());
        assert_eq!(3, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 2", "line 5", "line 6", "line 7"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(
            vec!["line 8", "line 9", ""],
            vterm
                .grid()
                .screen_iter()
                .map(|(_, r)| row_to_string(r))
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_grid_middle() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 2 rows in VTerm.scrollback ("line 1", "line 2"), 5 in grid history ("line 3".."line 7")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 5\r\nline 6\r\nline 7\r\nline 8\r\nline 9\r\n");

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-4), Line(-2));

        assert_eq!(2, vterm.scrollback.len());
        assert_eq!(3, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 2", "line 3", "line 6", "line 7"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(
            vec!["line 8", "line 9", ""],
            vterm
                .grid()
                .screen_iter()
                .map(|(_, r)| row_to_string(r))
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_grid_suffix() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 2 rows in VTerm.scrollback ("line 1", "line 2"), 5 in grid history ("line 3".."line 7")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 5\r\nline 6\r\nline 7\r\nline 8\r\nline 9\r\n");

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-2), Line(0));

        assert_eq!(2, vterm.scrollback.len());
        assert_eq!(3, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 2", "line 3", "line 4", "line 5"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(
            vec!["line 8", "line 9", ""],
            vterm
                .grid()
                .screen_iter()
                .map(|(_, r)| row_to_string(r))
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_grid_all() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 2 rows in VTerm.scrollback ("line 1", "line 2"), 5 in grid history ("line 3".."line 7")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 5\r\nline 6\r\nline 7\r\nline 8\r\nline 9\r\n");

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-5), Line(0));

        assert_eq!(2, vterm.scrollback.len());
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 2"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(
            vec!["line 8", "line 9", ""],
            vterm
                .grid()
                .screen_iter()
                .map(|(_, r)| row_to_string(r))
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_spanning_scrollback_and_grid() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 3 rows in VTerm.scrollback ("line 1".."line 3"), 3 rows in grid history ("line 4".."line 6")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 6\r\nline 7\r\nline 8\r\n");

        let vterm = &mut fixture.vterm;
        assert_eq!(3, vterm.scrollback.len());
        assert_eq!(3, vterm.grid().history_size());

        // Erase across boundary: Line(-5)..Line(-1) ("line 2", "line 3", "line 4", "line 5")
        vterm.erase_scrollback_range(Line(-5), Line(-1));
        assert_eq!(1, vterm.scrollback.len());
        assert_eq!(1, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 6"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_spanning_to_end() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 3 rows in VTerm.scrollback ("line 1".."line 3"), 2 rows in grid history ("line 4", "line 5")
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 6\r\nline 7\r\n");

        let vterm = &mut fixture.vterm;
        // Erase from middle of scrollback to Line(0): "line 2".."line 5"
        vterm.erase_scrollback_range(Line(-4), Line(0));
        assert_eq!(1, vterm.scrollback.len());
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(1), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_with_wrapped_lines() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        // "1234567890" (wrapped), "12345" (not wrapped), "line 2" (not wrapped) in grid history
        fixture.process_bytes(b"123456789012345\r\nline 2\r\nline 3\r\nline 4\r\nline 5");
        let vterm = &mut fixture.vterm;
        assert_eq!(3, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());

        // Erase only the wrapped part "1234567890" at Line(-3)
        vterm.erase_scrollback_range(Line(-3), Line(-2));
        assert_eq!(2, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["12345", "line 2"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );

        // Erase "line 2" at Line(-1) (non-wrapped)
        vterm.erase_scrollback_range(Line(-1), Line(0));
        assert_eq!(1, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(1), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["12345"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn erase_scrollback_range_preserves_grid_reflow() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        // History: "line 1" (Line(-3)), "line 2" (Line(-2)), "1234567890" (wrapped, Line(-1))
        // Screen: "12345" (Line(0)), "line 3" (Line(1)), "line 4" (Line(2))
        fixture.process_bytes(b"line 1\r\nline 2\r\n123456789012345\r\nline 3\r\nline 4");
        assert_eq!(3, fixture.vterm.grid().history_size());

        // Erase middle row "line 2" at Line(-2)
        fixture.vterm.erase_scrollback_range(Line(-2), Line(-1));
        assert_eq!(2, fixture.vterm.grid().history_size());
        assert_eq!(
            vec!["line 1", "1234567890"],
            fixture
                .vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );

        // Resizing wider should still reflow the wrapped line from grid history
        fixture.vterm.resize(20, 3);
        assert_eq!(1, fixture.vterm.grid().history_size());
        assert_eq!(
            "123456789012345",
            row_to_string(&fixture.vterm.grid()[Line(0)])
        );
    }

    #[test]
    #[should_panic(expected = "Invalid row range")]
    fn erase_scrollback_range_invalid_order() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.erase_scrollback_range(Line(-1), Line(-2));
    }

    #[test]
    #[should_panic(expected = "Invalid range start")]
    fn erase_scrollback_range_start_too_low() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.erase_scrollback_range(Line(-10), Line(0));
    }

    #[test]
    #[should_panic(expected = "Invalid range end")]
    fn erase_scrollback_range_end_positive() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.erase_scrollback_range(Line(-1), Line(1));
    }

    #[test]
    fn test_update_history_shrinks_oldest() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        assert_eq!(3, fixture.vterm.grid().history_size());
        assert_eq!("line 1", row_to_string(&fixture.vterm.grid()[Line(-3)]));
        assert_eq!("line 2", row_to_string(&fixture.vterm.grid()[Line(-2)]));
        assert_eq!("line 3", row_to_string(&fixture.vterm.grid()[Line(-1)]));

        fixture.vterm.inner.grid_mut().update_history(1);
        fixture
            .vterm
            .inner
            .grid_mut()
            .update_history(SCROLLBACK_SIZE);

        assert_eq!(1, fixture.vterm.grid().history_size());
        assert_eq!("line 3", row_to_string(&fixture.vterm.grid()[Line(-1)]));
    }

    #[test]
    fn test_reflow_wrapped_in_history_on_resize() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"123456789012345\r\nline 2\r\nline 3");
        assert_eq!(1, fixture.vterm.grid().history_size());
        assert_eq!("1234567890", row_to_string(&fixture.vterm.grid()[Line(-1)]));

        fixture.vterm.resize(20, 3);
        assert_eq!(0, fixture.vterm.grid().history_size());
        assert_eq!(
            "123456789012345",
            row_to_string(&fixture.vterm.grid()[Line(0)])
        );
        assert_eq!("line 2", row_to_string(&fixture.vterm.grid()[Line(1)]));
        assert_eq!("line 3", row_to_string(&fixture.vterm.grid()[Line(2)]));
    }

    #[test]
    fn clear_scrollback_with_limit() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        // 3 rows in VTerm.scrollback (scrollines 0..3), 2 rows in grid history (scrollines 3..5)
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 6\r\nline 7\r\n");

        let vterm = &mut fixture.vterm;
        assert_eq!(5, vterm.scrollback_row_count());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());

        // Limit on screen: nothing erased in scrollback, change still reported.
        vterm.clear_scrollback(Scrolline(5));
        assert_eq!(5, vterm.scrollback_row_count());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(5))],
            vterm.collect_changes().unwrap()
        );

        // Limit beyond bottom of screen: nothing erased in scrollback, change still reported.
        vterm.clear_scrollback(Scrolline(20));
        assert_eq!(5, vterm.scrollback_row_count());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(20))],
            vterm.collect_changes().unwrap()
        );

        // Limit in middle of scrollback (scrolline 2): keeps "line 1" and "line 2".
        vterm.clear_scrollback(Scrolline(2));
        assert_eq!(2, vterm.scrollback_row_count());
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 2"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_limit_before_base_scrolline() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.flush_scrollback();
        assert_eq!(Scrolline(3), fixture.vterm.base_scrolline());

        fixture.process_bytes(b"line 6\r\nline 7\r\n");
        let vterm = &mut fixture.vterm;
        assert_eq!(2, vterm.scrollback_row_count());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());

        // Limit before base_scrolline clears all remaining scrollback.
        vterm.clear_scrollback(Scrolline(1));
        assert_eq!(0, vterm.scrollback_row_count());
        assert_eq!(Scrolline(5), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(1))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_with_wrapped_limit() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        // Scrolline 0: "line 1"
        // Scrolline 1: "1234567890" (wrapped) + "12345"
        // Scrolline 2: "line 2"
        fixture.process_bytes(b"line 1\r\n123456789012345\r\nline 2\r\nline 3\r\nline 4\r\n");
        let vterm = &mut fixture.vterm;
        assert_eq!(4, vterm.scrollback_row_count());
        assert_eq!(Scrolline(3), vterm.scrolline_at_screen_top());

        // Clearing from scrolline 1 removes both wrapped rows of scrolline 1 and scrolline 2.
        vterm.clear_scrollback(Scrolline(1));
        assert_eq!(1, vterm.scrollback_row_count());
        assert_eq!(Scrolline(1), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(1))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_without_prompt() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        assert_eq!(3, fixture.vterm.grid().history_size());

        fixture.handler().clear_screen(ansi::ClearMode::Saved);
        assert_eq!(0, fixture.vterm.grid().history_size());
        assert_eq!(0, fixture.vterm.scrollback_row_count());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(0))],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_with_active_prompt() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        // Scrollines 0, 1 before prompt; active prompt starts at scrolline 2 and spans into scrollback
        fixture.process_bytes(
            b"line 1\r\nline 2\r\n\x1b]133;A\x07prompt\r\n$ \x1b]133;B\x07cmd1\r\ncmd2\r\ncmd3",
        );
        assert_eq!(3, fixture.vterm.scrollback_row_count());

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(
            vec!["line 1", "line 2"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_with_ended_prompt() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        // Scrolline 0: "line 1"
        // Scrolline 1: "$ clear" (prompt start=1, end=2)
        // Scrollines 2..6: output scrolling into scrollback
        fixture.process_bytes(
            b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07clear\r\n\x1b]133;C\x07out 1\r\nout 2\r\nout 3\r\nout 4",
        );
        assert_eq!(3, fixture.vterm.scrollback_row_count());

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(
            vec!["line 1", "$ clear"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_with_ended_prompt_on_screen_bottom() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        // Scrollines 0, 1 in scrollback; scrollines 2, 3, 4 on screen.
        // Prompt starts at scrolline 4 and ends on the same line -> end = Scrolline(5),
        // which is past the bottom of the screen.
        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n\x1b]133;A\x07$ \x1b]133;B\x07clear\x1b]133;C\x07",
        );
        assert_eq!(2, fixture.vterm.scrollback_row_count());

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(
            vec!["line 1", "line 2"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(5))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_allowed_clears_all_scrollback() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();
        fixture.vterm.set_options(VTermOptions {
            allow_clearing_scrollback: true,
            ..Default::default()
        });

        fixture.process_bytes(
            b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07clear\r\n\x1b]133;C\x07out 1\r\nout 2\r\nout 3",
        );
        assert_eq!(2, fixture.vterm.scrollback_row_count());

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.scrollback_row_count());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(0))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_in_alt_screen() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.vterm.set_options(VTermOptions {
            allow_clearing_scrollback: true,
            ..Default::default()
        });

        fixture.process_bytes(b"line 1\r\nline2\r\nline3\r\nline4\r\nline5\r\n");
        assert_eq!(3, fixture.vterm.scrollback_row_count());

        fixture.process_bytes(b"\x1b[?1049h"); // alt screen
        fixture.vterm.collect_changes().unwrap(); // empty changes
        fixture.process_bytes(b"\x1b[3J"); // clear scrollback

        // scrollback shouldn't be cleared when in alt screen
        let vterm = &mut fixture.vterm;
        assert_eq!(3, vterm.scrollback_row_count());
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn clear_screen_without_prompt() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");
        fixture.process_bytes(b"\x1b[2J");

        let vterm = &mut fixture.vterm;
        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        for line in 0..=vterm.bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
        }
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn clear_screen_empty() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"\x1b[2J");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.scrollback_row_count());
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_screen_with_prompt_at_top() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"\x1b]133;A\x07prompt\r\n$ \x1b]133;B\x07cmd");
        fixture.process_bytes(b"\x1b[2J");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.scrollback_row_count());
        for line in 0..=vterm.bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
        }
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn clear_screen_with_prompt() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\n\x1b]133;A\x07prompt\r\n$ \x1b]133;B\x07cmd");
        fixture.process_bytes(b"\x1b[2J");

        let vterm = &mut fixture.vterm;
        assert_eq!(
            vec!["line 1"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        for line in 0..=vterm.bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
        }
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn clear_screen_with_ended_prompt() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07clear\r\n\x1b]133;C\x07");
        fixture.process_bytes(b"\x1b[2J");

        let vterm = &mut fixture.vterm;
        assert_eq!(
            vec!["$ clear"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        for line in 0..=vterm.bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
        }
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn reset_clears_scrollback_without_prompt() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");

        // scrollback is initially empty
        assert_eq!(0, fixture.vterm.scrollback_row_count());
        assert_eq!(0, fixture.vterm.scrollback_rows().count());

        // reset clears the screen and clears scrollback from Scrolline(0)
        // when there has never been any prompt.
        fixture.handler().reset_state();

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.scrollback_row_count());
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(3), vterm.scrolline_at_screen_top());
        for line in 0..=vterm.bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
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
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07cmd");
        fixture.process_bytes(b"\x1bc");

        let vterm = &mut fixture.vterm;
        assert_eq!(1, vterm.scrollback_row_count());
        assert_eq!(
            vec!["line 1"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(0, vterm.grid().history_size());
        for line in 0..=vterm.bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
        }

        assert_eq!(
            vec![
                VTermChange::ClearScrollback(Scrolline(1)),
                VTermChange::Reset
            ],
            vterm.collect_changes().unwrap()
        );
        let prompt = fixture
            .processor
            .current_prompt()
            .expect("prompt should be ended, not removed");
        assert!(prompt.is_ended());
        assert_eq!(prompt.end, Some(Scrolline(1)));
    }

    #[test]
    fn reset_preserves_scrollback_before_ended_prompt() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture
            .process_bytes(b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07reset\r\n\x1b]133;C\x07out");
        fixture.process_bytes(b"\x1bc");

        assert_eq!(
            vec!["line 1", "$ reset"],
            fixture
                .vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(
            vec![
                VTermChange::ClearScrollback(Scrolline(2)),
                VTermChange::Reset
            ],
            fixture.vterm.collect_changes().unwrap()
        );

        // A subsequent clear scrollback after reset still respects the ended prompt limit.
        fixture.process_bytes(b"\x1b[3J");
        assert_eq!(
            vec!["line 1", "$ reset"],
            fixture
                .vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn reset_clears_scrollback_when_allowed() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.vterm.set_options(VTermOptions {
            allow_clearing_scrollback: true,
            ..Default::default()
        });

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");
        fixture.process_bytes(b"\x1bc");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.scrollback_row_count());
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(3), vterm.scrolline_at_screen_top());
        for line in 0..=vterm.bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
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
        let mut fixture = Fixture::setup();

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
                VTermChange::Reset,
            ],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn save_scrollback_before_switching_to_alt_buf() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        assert_eq!(3, fixture.vterm.scrollback_row_count());

        fixture.handler().set_private_mode(PrivateMode::Named(
            NamedPrivateMode::SwapScreenAndSetRestoreCursor,
        ));

        // scrollback is still available, even after the swap
        let vterm = &fixture.vterm;
        assert_eq!(3, vterm.scrollback_row_count());
        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            vterm
                .scrollback_rows()
                .map(row_to_string)
                .collect::<Vec<String>>()
        );
    }

    #[test]
    fn screen_top_scrolline_empty() {
        let vterm = VTerm::new(10, 3, VTermOptions::default());
        assert_eq!(Scrolline(0), vterm.scrolline_at_screen_top());
    }

    #[test]
    fn screen_top_scrolline_with_history() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        // 3 scrollines/5 terminal lines
        fixture.process_bytes(b"line 1 is long\r\nline 2\r\nline 3 is long\r\n");
        // writing 3 terminal lines puts everything above into history
        fixture.process_bytes(b"line 4\r\nline 5\r\n");
        assert_eq!(Scrolline(3), fixture.vterm.scrolline_at_screen_top());
        assert_eq!(5, fixture.vterm.scrollback_row_count());

        // 2 more scrollines scroll into history
        fixture.process_bytes(b"line 6 is long\r\nline 7");
        let vterm = &fixture.vterm;
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(7, vterm.scrollback_row_count());
    }

    #[test]
    fn screen_top_scrolline_after_clear_scrollback() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        assert_eq!(Scrolline(3), fixture.vterm.scrolline_at_screen_top());

        fixture.vterm.clear_scrollback(Scrolline(0));
        assert_eq!(Scrolline(3), fixture.vterm.base_scrolline());
        assert_eq!(Scrolline(3), fixture.vterm.scrolline_at_screen_top());

        fixture.process_bytes(b"line 6\r\nline 7\r\n");
        assert_eq!(Scrolline(5), fixture.vterm.scrolline_at_screen_top());
    }

    #[test]
    fn scrolline_at_cursor_empty() {
        let mut vterm = VTerm::new(10, 3, VTermOptions::default());
        assert_eq!(Scrolline(0), vterm.scrolline_at_cursor());
        assert_eq!(
            (Scrolline(0), Column(0)),
            vterm.scrolline_position_at_cursor()
        );
    }

    #[test]
    fn scrolline_at_cursor_with_wrapped_lines() {
        let mut fixture = Fixture::setup(); // 10x3

        fixture.process_bytes(b"line 1\r\n12345");
        assert_eq!(Scrolline(1), fixture.vterm.scrolline_at_cursor());
        assert_eq!(
            (Scrolline(1), Column(5)),
            fixture.vterm.scrolline_position_at_cursor()
        );

        // Wrap onto the next line
        fixture.process_bytes(b"67890abc");
        assert_eq!(Scrolline(1), fixture.vterm.scrolline_at_cursor());
        assert_eq!(
            (Scrolline(1), Column(13)),
            fixture.vterm.scrolline_position_at_cursor()
        );
    }

    #[test]
    fn scrolline_position_at_cursor_wrapped_into_scrollback() {
        let mut fixture = Fixture::setup(); // 10x3
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"a\r\nb\r\n12345678901234567890abc");
        assert_eq!(Scrolline(2), fixture.vterm.scrolline_at_cursor());
        assert_eq!(
            (Scrolline(2), Column(23)),
            fixture.vterm.scrolline_position_at_cursor()
        );
    }

    #[test]
    fn scrolline_at_cursor_in_alt_screen() {
        let mut fixture = Fixture::setup(); // 10x3

        fixture.process_bytes(b"line 1\r\n1234567890abc");
        assert_eq!(Scrolline(1), fixture.vterm.scrolline_at_cursor());
        assert_eq!(
            (Scrolline(1), Column(13)),
            fixture.vterm.scrolline_position_at_cursor()
        );

        // Switch to alt screen and move cursor there
        fixture.process_bytes(b"\x1b[?1049h\x1b[1;1Halt");
        assert!(fixture.vterm.mode().contains(TermMode::ALT_SCREEN));

        // Should still report the main screen cursor position and preserve ALT_SCREEN
        assert_eq!(Scrolline(1), fixture.vterm.scrolline_at_cursor());
        assert_eq!(
            (Scrolline(1), Column(13)),
            fixture.vterm.scrolline_position_at_cursor()
        );
        assert!(fixture.vterm.mode().contains(TermMode::ALT_SCREEN));

        // Switch back to main screen
        fixture.process_bytes(b"\x1b[?1049l");
        assert!(!fixture.vterm.mode().contains(TermMode::ALT_SCREEN));
        assert_eq!(Scrolline(1), fixture.vterm.scrolline_at_cursor());
        assert_eq!(
            (Scrolline(1), Column(13)),
            fixture.vterm.scrolline_position_at_cursor()
        );
    }

    #[test]
    fn terminal_line_for_scrolline_screen() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"line 1\r\nline 2\r\n");

        let vterm = &fixture.vterm;
        assert_eq!(
            Some(Line(0)),
            vterm.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(1)),
            vterm.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(2)),
            vterm.terminal_line_for_scrolline(Scrolline(2))
        );

        // We're past the end of the screen
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(3)));
    }

    #[test]
    fn terminal_line_for_scrolline_within_history() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &fixture.vterm;
        assert_eq!(Scrolline(3), vterm.scrolline_at_screen_top());
        assert_eq!(
            Some(Line(-3)),
            vterm.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(-2)),
            vterm.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(-1)),
            vterm.terminal_line_for_scrolline(Scrolline(2))
        );
        assert_eq!(
            Some(Line(0)),
            vterm.terminal_line_for_scrolline(Scrolline(3))
        );
        assert_eq!(
            Some(Line(1)),
            vterm.terminal_line_for_scrolline(Scrolline(4))
        );
        assert_eq!(
            Some(Line(2)),
            vterm.terminal_line_for_scrolline(Scrolline(5))
        );
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(6)));
    }

    #[test]
    fn terminal_line_for_scrolline_within_scrollback() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();

        fixture.process_bytes(b"line 6\r\nline 7\r\n");
        let vterm = &fixture.vterm;
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());

        assert_eq!(
            Some(Line(-5)),
            vterm.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(-4)),
            vterm.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(-3)),
            vterm.terminal_line_for_scrolline(Scrolline(2))
        );
        assert_eq!(
            Some(Line(-2)),
            vterm.terminal_line_for_scrolline(Scrolline(3))
        );
        assert_eq!(
            Some(Line(-1)),
            vterm.terminal_line_for_scrolline(Scrolline(4))
        );
        assert_eq!(
            Some(Line(0)),
            vterm.terminal_line_for_scrolline(Scrolline(5))
        );
        assert_eq!(
            Some(Line(1)),
            vterm.terminal_line_for_scrolline(Scrolline(6))
        );
        assert_eq!(
            Some(Line(2)),
            vterm.terminal_line_for_scrolline(Scrolline(7))
        );
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(8)));
    }

    #[test]
    fn terminal_line_for_scrolline_out_of_bounds() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        let vterm = &mut fixture.vterm;
        vterm.clear_scrollback(Scrolline(0));

        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(0)));
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(1)));
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(2)));
        assert_eq!(
            Some(Line(0)),
            vterm.terminal_line_for_scrolline(Scrolline(3))
        );
    }

    #[test]
    fn scrolline_with_wrapped_lines() {
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 4);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"A long line....\r\nline 2\r\n");

        let vterm = &mut fixture.vterm;
        assert_eq!(Scrolline(0), vterm.scrolline_at_screen_top());
        assert_eq!(
            Some(Line(0)),
            vterm.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(2)),
            vterm.terminal_line_for_scrolline(Scrolline(1))
        );

        // Put screen content into scrollback, make sure it still works.
        vterm.inner.clear_screen(ansi::ClearMode::All);
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            Some(Line(-3)),
            vterm.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(-1)),
            vterm.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(0)),
            vterm.terminal_line_for_scrolline(Scrolline(2))
        );
    }

    #[test]
    fn row_range_screen() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");

        let vterm = &fixture.vterm;
        assert_eq!(
            vec![
                (Line(0), "line 1".to_string()),
                (Line(1), "line 2".to_string()),
            ],
            vterm
                .row_range(Line(0), Line(2))
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![(Line(1), "line 2".to_string())],
            vterm
                .row_range(Line(1), Line(2))
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn row_range_scrollback() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 6\r\nline 7\r\n");

        let vterm = &fixture.vterm;
        // Scrollback has 5 lines: -5 to -1.
        // Lines -5..-3 are in VTerm.scrollback, -2..-1 in grid history.
        assert_eq!(
            vec![
                (Line(-5), "line 1".to_string()),
                (Line(-4), "line 2".to_string()),
            ],
            vterm
                .row_range(Line(-5), Line(-3))
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![
                (Line(-4), "line 2".to_string()),
                (Line(-5), "line 1".to_string()),
            ],
            vterm
                .row_range(Line(-5), Line(-3))
                .rev()
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![
                (Line(-3), "line 3".to_string()),
                (Line(-2), "line 4".to_string()),
                (Line(-1), "line 5".to_string()),
            ],
            vterm
                .row_range(Line(-3), Line(0))
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![
                (Line(-1), "line 5".to_string()),
                (Line(-2), "line 4".to_string()),
                (Line(-3), "line 3".to_string()),
            ],
            vterm
                .row_range(Line(-3), Line(0))
                .rev()
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn row_range_spanning_scrollback_and_screen() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 6\r\nline 7\r\n");

        let vterm = &fixture.vterm;
        assert_eq!(
            vec![
                (Line(-2), "line 4".to_string()),
                (Line(-1), "line 5".to_string()),
                (Line(0), "line 6".to_string()),
                (Line(1), "line 7".to_string()),
            ],
            vterm
                .row_range(Line(-2), Line(2))
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![
                (Line(1), "line 7".to_string()),
                (Line(0), "line 6".to_string()),
                (Line(-1), "line 5".to_string()),
                (Line(-2), "line 4".to_string()),
            ],
            vterm
                .row_range(Line(-2), Line(2))
                .rev()
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        let forward: Vec<_> = vterm
            .all_rows()
            .map(|(l, r)| (l, row_to_string(r)))
            .collect();
        let mut backward: Vec<_> = vterm
            .all_rows()
            .rev()
            .map(|(l, r)| (l, row_to_string(r)))
            .collect();
        backward.reverse();
        assert_eq!(forward, backward);
    }

    #[test]
    fn row_range_empty() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &fixture.vterm;
        assert_eq!(0, vterm.row_range(Line(1), Line(1)).count());
        assert_eq!(0, vterm.row_range(Line(-2), Line(-2)).count());
    }

    #[test]
    #[should_panic]
    fn row_range_inverted() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &fixture.vterm;
        vterm.row_range(Line(2), Line(-1)).count();
    }

    #[test]
    #[should_panic]
    fn row_range_out_of_bounds_upper() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &fixture.vterm;
        vterm.row_range(Line(0), Line(100)).count();
    }

    #[test]
    #[should_panic]
    fn row_range_out_of_bounds_lower() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &fixture.vterm;
        vterm.row_range(Line(-100), Line(1)).count();
    }

    #[test]
    fn scrolline_range() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.move_history();
        fixture.process_bytes(b"line 6\r\nline 7\r\n");

        let vterm = &fixture.vterm;
        assert_eq!(
            vec![
                (Line(-2), "line 4".to_string()),
                (Line(-1), "line 5".to_string()),
                (Line(0), "line 6".to_string()),
                (Line(1), "line 7".to_string()),
            ],
            vterm
                .scrolline_range(Scrolline(3), Scrolline(7))
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn scrolline_range_with_wrapped_lines() {
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 4);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"A long line....\r\nline 2\r\n");

        let vterm = &fixture.vterm;
        assert_eq!(
            vec![
                (Line(0), "A long lin".to_string()),
                (Line(1), "e....".to_string()),
            ],
            vterm
                .scrolline_range(Scrolline(0), Scrolline(1))
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![(Line(2), "line 2".to_string())],
            vterm
                .scrolline_range(Scrolline(1), Scrolline(2))
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![
                (Line(0), "A long lin".to_string()),
                (Line(1), "e....".to_string()),
                (Line(2), "line 2".to_string()),
            ],
            vterm
                .scrolline_range(Scrolline(0), Scrolline(2))
                .map(|(l, r)| (l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn scrolline_range_empty() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &fixture.vterm;
        assert_eq!(0, vterm.scrolline_range(Scrolline(1), Scrolline(1)).count());
        assert_eq!(0, vterm.scrolline_range(Scrolline(3), Scrolline(3)).count());
    }

    #[test]
    fn scrolline_range_end_beyond_available() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes(b"line 1\r\nline 2\r\n");

        // return available rows up to the end
        let vterm = &fixture.vterm;
        let rows = vterm
            .scrolline_range(Scrolline(0), Scrolline(100))
            .map(|(l, r)| (l, row_to_string(r)))
            .collect::<Vec<_>>();
        assert_eq!(
            vec![
                (Line(0), "line 1".to_string()),
                (Line(1), "line 2".to_string()),
                (Line(2), "".to_string()),
            ],
            rows
        );
    }

    #[test]
    #[should_panic]
    fn scrolline_range_inverted() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &fixture.vterm;
        vterm.scrolline_range(Scrolline(3), Scrolline(1)).count();
    }

    #[test]
    #[should_panic]
    fn scrolline_range_before_base() {
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.clear_scrollback(Scrolline(0));

        let vterm = &fixture.vterm;
        assert_eq!(Scrolline(3), vterm.base_scrolline());
        vterm.scrolline_range(Scrolline(0), Scrolline(4)).count();
    }

    #[test]
    fn collect_mode_changes_kkp() {
        let mut fixture = Fixture::setup();
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[>1u");
        assert_eq!(
            vec![VTermChange::KittyKeyboard(true)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[>8u");
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[<u");
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[<u");
        assert_eq!(
            vec![VTermChange::KittyKeyboard(false)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );
    }

    #[test]
    fn collect_mode_changes_bracketed_paste() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\x1b[?2004h");
        assert_eq!(
            vec![VTermChange::BracketedPaste(true)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?2004l");
        assert_eq!(
            vec![VTermChange::BracketedPaste(false)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );
    }

    #[test]
    fn collect_mode_changes_fullscreen() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\x1b[?1049h");
        assert_eq!(
            vec![VTermChange::Fullscreen(true)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?1049l");
        assert_eq!(
            vec![VTermChange::Fullscreen(false)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );
    }

    #[test]
    fn collect_mode_changes_mouse() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\x1b[?1000h");
        assert_eq!(
            vec![VTermChange::Mouse(MouseMode::Click)],
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?1002h");
        assert_eq!(
            vec![VTermChange::Mouse(MouseMode::Drag)],
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?1003h");
        assert_eq!(
            vec![VTermChange::Mouse(MouseMode::Motion)],
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?1003l");
        assert_eq!(
            vec![VTermChange::Mouse(MouseMode::Off)],
            fixture.vterm.collect_mode_changes()
        );
    }

    #[test]
    fn collect_mode_changes_show_cursor() {
        let mut fixture = Fixture::setup();

        // Cursor is shown by default; enabling it again produces no change.
        fixture.process_bytes(b"\x1b[?25h");
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?25l");
        assert_eq!(
            vec![VTermChange::ShowCursor(false)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?25h");
        assert_eq!(
            vec![VTermChange::ShowCursor(true)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );
    }

    #[test]
    fn collect_mode_changes_app_cursor() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\x1b[?1h");
        assert_eq!(
            vec![VTermChange::AppCursor(true)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?1l");
        assert_eq!(
            vec![VTermChange::AppCursor(false)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );
    }

    #[test]
    fn collect_mode_changes_app_keypad() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\x1b=");
        assert_eq!(
            vec![VTermChange::AppKeypad(true)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b>");
        assert_eq!(
            vec![VTermChange::AppKeypad(false)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );
    }

    #[test]
    fn collect_mode_changes_report_focus() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\x1b[?1004l");
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?1004h");
        assert_eq!(
            vec![VTermChange::ReportFocus(true)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );

        fixture.process_bytes(b"\x1b[?1004l");
        assert_eq!(
            vec![VTermChange::ReportFocus(false)],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );
    }

    #[test]
    fn collect_mode_changes_across_multiple_process_bytes() {
        let mut fixture = Fixture::setup();

        fixture.process_bytes(b"\x1b[?1000h");
        fixture.process_bytes(b"\x1b[?1002h");
        fixture.process_bytes(b"\x1b[>1u");

        assert_eq!(
            vec![
                VTermChange::KittyKeyboard(true),
                VTermChange::Mouse(MouseMode::Drag),
            ],
            fixture.vterm.collect_mode_changes()
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_mode_changes()
        );
    }

    #[test]
    fn process_bytes_multiple_prompt_sp() {
        let mut fixture = Fixture::setup();
        fixture.process_bytes("a⏎         \r$ b⏎         \r$ ".as_bytes());

        assert_eq!("a⏎", row_to_string(&fixture.vterm.grid()[Line(0)]));
        assert_eq!("$ b⏎", row_to_string(&fixture.vterm.grid()[Line(1)]));
        assert_eq!("$ ", row_to_string(&fixture.vterm.grid()[Line(2)]));
    }

    #[test]
    fn track_modifications_above() -> Result<()> {
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 4);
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 5);
        fixture.process_bytes(b"0123456789wrapped\r\nshort 1\r\nshort 2");

        assert_eq!(
            Some(Line(0)),
            fixture.vterm.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(2)),
            fixture.vterm.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(3)),
            fixture.vterm.terminal_line_for_scrolline(Scrolline(2))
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 4);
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 5);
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 6);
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 6);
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 6);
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 6);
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 6);
        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5");

        fixture.vterm.track_modifications_above(Scrolline(2));
        fixture.vterm.track_modifications_above(Scrolline(5));
        fixture.vterm.track_modifications_above(Scrolline(3));
        fixture.vterm.track_modifications_above(Scrolline(4));
        fixture.vterm.track_modifications_above(Scrolline(3));

        fixture.process_bytes(b"\x1b[4;1HX"); // line 3, igored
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 7);
        fixture.process_bytes(b"0123456789wrap0\r\n0123456789wrap1\r\nline 2\r\nline 3");
        assert_eq!(
            Some(Line(0)),
            fixture.vterm.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(2)),
            fixture.vterm.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(4)),
            fixture.vterm.terminal_line_for_scrolline(Scrolline(2))
        );
        assert_eq!(
            Some(Line(5)),
            fixture.vterm.terminal_line_for_scrolline(Scrolline(3))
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
        let mut fixture = Fixture::setup();
        fixture.vterm.enable_scrollback();
        fixture.vterm.resize(10, 3);

        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2");
        assert_eq!(Scrolline(0), fixture.vterm.scrolline_at_screen_top());

        fixture.vterm.track_modifications_above(Scrolline(2));

        // scroll screen
        fixture.process_bytes(b"\r\nline 3\r\nline 4\r\nline 5");
        let screen_top = fixture.vterm.scrolline_at_screen_top();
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
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(10, 4);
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

    #[test]
    fn detect_dead_spaces_after_insert_newline() {
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(40, 4);
        // Simulate "$ echo \"hello, " followed by 18 dead spaces
        fixture.process_bytes(b"$ echo \"hello,                   \r\nworld, andthe rest");
        fixture.vterm.damaged_lines();
        fixture.vterm.reset_damage();

        fixture
            .vterm
            .detect_dead_spaces_after_insert("\n", Scrolline(0), 15);

        assert_eq!(
            "$ echo \"hello, ",
            row_to_string(&fixture.vterm.grid()[Line(0)])
        );
        assert_eq!(Some(vec![Line(0), Line(1)]), fixture.vterm.damaged_lines());
    }

    #[test]
    fn detect_dead_spaces_after_insert_keeps_real_trailing_spaces() {
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(40, 4);
        // Simulate "world, and" followed by 8 spaces (1 real, 7 dead)
        fixture.process_bytes(b"$ echo \"hello, \r\nworld, and        \r\nthe rest");
        fixture.vterm.damaged_lines();
        fixture.vterm.reset_damage();

        fixture
            .vterm
            .detect_dead_spaces_after_insert(" \n", Scrolline(1), 10);

        assert_eq!("world, and ", row_to_string(&fixture.vterm.grid()[Line(1)]));
        assert_eq!(Some(vec![Line(1), Line(2)]), fixture.vterm.damaged_lines());
    }

    #[test]
    fn detect_dead_spaces_after_insert_with_text_before_newline() {
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(40, 4);
        fixture.process_bytes(b"$ echo foo     \r\nbar");
        fixture.vterm.damaged_lines();
        fixture.vterm.reset_damage();

        fixture
            .vterm
            .detect_dead_spaces_after_insert("foo \nbar", Scrolline(0), 7);

        assert_eq!("$ echo foo ", row_to_string(&fixture.vterm.grid()[Line(0)]));
        assert_eq!(Some(vec![Line(0), Line(1)]), fixture.vterm.damaged_lines());
    }

    #[test]
    fn detect_dead_spaces_after_insert_no_newline_is_noop() {
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(40, 4);
        fixture.process_bytes(b"$ echo \"hello,    \r\nnext");
        fixture.vterm.damaged_lines();
        fixture.vterm.reset_damage();

        fixture
            .vterm
            .detect_dead_spaces_after_insert("   ", Scrolline(0), 15);

        assert_eq!(
            "$ echo \"hello,    ",
            row_to_string(&fixture.vterm.grid()[Line(0)])
        );
        // Only cursor line (Line(1)) is damaged, not Line(0)
        assert_eq!(Some(vec![Line(1)]), fixture.vterm.damaged_lines());
    }

    #[test]
    fn detect_dead_spaces_after_insert_no_dead_spaces_is_noop() {
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(40, 4);
        fixture.process_bytes(b"world, and \r\nthe rest");
        fixture.vterm.damaged_lines();
        fixture.vterm.reset_damage();

        fixture
            .vterm
            .detect_dead_spaces_after_insert(" \n", Scrolline(0), 10);

        assert_eq!("world, and ", row_to_string(&fixture.vterm.grid()[Line(0)]));
        // Only cursor line (Line(1)) is damaged, not Line(0)
        assert_eq!(Some(vec![Line(1)]), fixture.vterm.damaged_lines());
    }

    #[test]
    fn detect_dead_spaces_after_insert_wide_chars() {
        let mut fixture = Fixture::setup();
        fixture.vterm.resize(40, 4);
        // "e\u{030A}a\u{0300} \u{5BDB}\u{5BDB} " (5 cells, 7 chars: 'e'+'\u{030A}', 'a'+'\u{0300}', ' ', '寬', '寬', ' ') + 4 dead spaces
        fixture.process_bytes("e\u{030A}a\u{0300} \u{5BDB}\u{5BDB}     \r\nnext".as_bytes());
        fixture.vterm.damaged_lines();
        fixture.vterm.reset_damage();

        // Insert " \n" at char offset 7 (after the second '寬', which is at char offset 6:
        // 'e'(0)+'\u{030A}'(1), 'a'(2)+'\u{0300}'(3), ' '(4), '寬'(5), '寬'(6))
        fixture
            .vterm
            .detect_dead_spaces_after_insert(" \n", Scrolline(0), 7);

        assert_eq!(
            "e\u{030A}a\u{0300} \u{5BDB}\u{5BDB} ",
            row_to_string(&fixture.vterm.grid()[Line(0)])
        );
        assert_eq!(Some(vec![Line(0), Line(1)]), fixture.vterm.damaged_lines());

        // Also verify wide character at the end of line is not treated as a space via its wide spacer
        fixture.vterm.reset_damage();
        fixture
            .vterm
            .detect_dead_spaces_after_insert("\n", Scrolline(0), 5);
        assert_eq!(
            "e\u{030A}a\u{0300} \u{5BDB}\u{5BDB}",
            row_to_string(&fixture.vterm.grid()[Line(0)])
        );
    }
}
