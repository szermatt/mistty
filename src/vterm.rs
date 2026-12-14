//! Define [VTerm], a wrapper type for
// [alacritty_terminal::term::Term] and
// [alacritty_terminal::term::Grid].

use crate::damage::GridDamage;
use crate::decode;
use crate::gridext::{CellExt, GridExt, RowExt};
use crate::prompt::{MovementType, Prompt, PromptChange, PromptOptions, PromptSource};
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
use emacs::{Env, IntoLisp, Result, Value};
use std::cmp::min;
use std::{cell::RefCell, rc::Rc};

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

    /// Prompt state change.
    Prompt(PromptChange),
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
            VTermChange::Prompt(change) => change.into_lisp(env),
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
    events: Rc<RefCell<Vec<Event>>>,

    /// Current option values.
    options: VTermOptions,

    scrollback_enabled: bool,
    render_index: RenderIndex,

    /// Scrolline that corresponds to the first terminal line
    ///
    /// This is the scrolline of the first line of grid history, or,
    /// if it is empty, the top of the terminal screen.
    ///
    /// This is incremented by `clear_scrollback` and `flush_scrollback`.
    base_scrolline: Scrolline,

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

    /// Scrolline at which the last PROMPT_SP hack was seen. This is
    /// the line below the one PROMPT_SP sign would be seen.
    last_prompt_sp: Scrolline,

    /// Number of consecutive spaces detected and the position right
    /// after the last of these spaces.
    spaces: Option<(usize, Point)>,

    /// Current prompt.
    ///
    /// May be inactive. Check Prompt.end.
    current_prompt: Option<Prompt>,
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
        let events = Rc::new(RefCell::new(Vec::new()));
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
            extra_damage: GridDamage::new(),
            last_cell: None,
            last_collected_mode: TermMode::default(),
            changes: vec![],
            options,
            modification_tracker: None,
            last_prompt_sp: Scrolline(0),
            spaces: None,
            current_prompt: None,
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
    /// In alt_screen mode this is the alt screen. To access the main
    /// screen, use main_grid().
    #[inline]
    pub(crate) fn grid(&self) -> &Grid<Cell> {
        self.inner.grid()
    }

    /// Read-only access to the main terminal grid.
    #[inline]
    pub(crate) fn main_grid(&self) -> &Grid<Cell> {
        self.inner.main_grid()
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

    /// Return a modifiable reference to the current terminal grid.
    #[inline]
    pub(crate) fn grid_mut(&mut self) -> &mut Grid<Cell> {
        self.inner.grid_mut()
    }

    /// Enable scrollback.
    pub(crate) fn enable_scrollback(&mut self) {
        if !self.scrollback_enabled {
            self.inner.main_grid_mut().update_history(SCROLLBACK_SIZE);
            self.scrollback_enabled = true;
        }
    }

    /// Disable scrollback.
    pub(crate) fn disable_scrollback(&mut self) {
        if self.scrollback_enabled {
            self.inner.main_grid_mut().update_history(0);
            self.scrollback_enabled = false;
        }
    }

    /// Return true if the terminal screen is empty.
    ///
    /// White spaces and tabs are ignored.
    pub(crate) fn screen_is_empty(&self) -> bool {
        for (_, row) in self.grid().screen_iter() {
            for (_, cell) in row.iter() {
                if cell.c != ' ' && cell.c != '\t' {
                    return false;
                }
            }
        }

        true
    }

    /// Scrolline that correspond to the first line in the terminal.
    ///
    /// This is the scrolline at which stored history starts, then
    /// screen data. If you need the scrolline at which the screen
    /// data starts, call [VTerm::scrolline_at_screen_top] instead.
    pub(crate) fn base_scrolline(&self) -> Scrolline {
        self.base_scrolline
    }

    /// Scrolline at the top of the main screen, `Line(0)`, taking
    /// history into account.
    fn main_screen_top(&self) -> Scrolline {
        let grid = self.main_grid();

        self.base_scrolline + grid.count_scrollines(grid.topmost_line(), Line(0))
    }

    /// Scrolline at the top of the screen, `Line(0)`, taking
    /// history into account.
    ///
    /// In fullscreen (alt screen) mode, this returns the scrolline at
    /// the main screen cursor, where the fullscreen switch happened.
    pub(crate) fn scrolline_at_screen_top(&self) -> Scrolline {
        if self.mode().contains(TermMode::ALT_SCREEN) {
            self.scrolline_at_cursor()
        } else {
            self.main_screen_top()
        }
    }

    /// Scrolline that correspond to the line the cursor is on on the main screen.
    ///
    /// Note that this refers to a scrolline on the main screen, even
    /// when the current buffer is the alt buffer, so the scrolline might not be shown at the time
    // this is called.
    pub(crate) fn scrolline_at_cursor(&self) -> Scrolline {
        let grid = self.main_grid();
        let cursor = grid.cursor.point;

        self.base_scrolline + grid.count_scrollines(grid.topmost_line(), cursor.line)
    }

    /// Scrolline and column that correspond to the point the cursor is on, on the main screen.
    ///
    /// The returned column start at the beginning of the returned scrolline. If the cursor is currently
    /// on a wrapped line, the total column value may be larger than the screen width.
    ///
    /// Note that this refers to a position on the main screen, even
    /// when the current buffer is the alt buffer.
    pub(crate) fn scrolline_position_at_cursor(&self) -> (Scrolline, Column) {
        let grid = self.main_grid();
        let cursor = grid.cursor.point;
        let scrolline =
            self.base_scrolline + grid.count_scrollines(grid.topmost_line(), cursor.line);

        let top_line = grid.topmost_line();
        let wrapped_lines = grid
            .ranged_iter(top_line, cursor.line)
            .rev()
            .take_while(|(_, row)| row.is_wrapped())
            .count();
        let column = cursor.column + wrapped_lines * grid.columns();

        (scrolline, column)
    }

    /// Return the line that currently corresponds to the given
    /// scrolline on the current screen.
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
        let mut current = if !self.mode().intersects(TermMode::ALT_SCREEN) {
            self.base_scrolline()
        } else {
            // In ALT_SCREEN mode, we just pretend the screen starts
            // at scrolline_at_screen_top, which takes history into
            // account, and count scrollines in the alt screen, even
            // though they're not permanent scrolline.
            self.scrolline_at_screen_top()
        };
        for (line, row) in self.grid().iter() {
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
    /// This clears the history stored in the grid and records a
    /// [VTermChange::ClearScrollback] change for the elisp side.
    fn clear_scrollback(&mut self, limit: Scrolline) {
        assert!(!self.mode().intersects(TermMode::ALT_SCREEN));

        let terminal_start = Line(0);
        let limit_line = if limit <= self.base_scrolline() {
            self.main_grid().topmost_line()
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
    /// from scrollback in the main grid.
    pub(crate) fn flush_scrollback(&mut self) {
        let mut unfinished_lines = 0;
        for (_, row) in self.main_grid().history_iter().rev() {
            if row.is_wrapped() {
                unfinished_lines += 1;
            } else {
                break;
            }
        }
        self.erase_scrollback_range(self.main_grid().topmost_line(), Line(-unfinished_lines));
    }

    /// Erase arbitrary lines from scrollback in the main grid.
    ///
    /// If lines are erased at the beginning of scrollback, the base
    /// scrolline might be moved.
    fn erase_scrollback_range(&mut self, start: Line, end: Line) {
        assert!(start <= end, "Invalid row range {start} > {end}");
        let grid = self.inner.main_grid_mut();
        let top_line = grid.topmost_line();
        assert!(
            start >= top_line,
            "Invalid range start {start} < {top_line}"
        );
        assert!(end <= Line(0), "Invalid range end {end} > 0");
        if start == end {
            return;
        }

        let grid_history_size = grid.history_size();

        let removed_scrollines = if start == top_line {
            grid.count_scrollines(start, end)
        } else {
            0
        };

        let drop_count = end.0 - start.0;
        let new_history_size = grid_history_size - drop_count as usize;
        if new_history_size == 0 {
            grid.clear_history();
        } else {
            if start > top_line {
                let mut tmp = Row::new(grid.columns());
                for line in (top_line.0..start.0).rev() {
                    std::mem::swap(&mut grid[Line(line)], &mut tmp);
                    std::mem::swap(&mut grid[Line(line + drop_count)], &mut tmp);
                }
            }
            grid.update_history(new_history_size);
            grid.update_history(SCROLLBACK_SIZE);
        }

        self.base_scrolline += removed_scrollines;
    }

    /// Take all history rows out of the main grid.
    fn take_history(&mut self) -> Vec<Row<Cell>> {
        let grid = self.inner.main_grid_mut();
        let mut rows = Vec::with_capacity(grid.history_size());
        for line in grid.topmost_line().0..0 {
            let row = &mut grid[Line(line)];
            let mut copy = Row::new(row.len());
            std::mem::swap(row, &mut copy);
            rows.push(copy);
        }
        grid.clear_history();
        rows
    }

    /// Put previously taken history rows back into an empty main grid.
    fn restore_history(&mut self, rows: Vec<Row<Cell>>) {
        let count = rows.len();
        if count == 0 {
            return;
        }
        let grid = self.inner.main_grid_mut();
        let screen_lines = grid.screen_lines();
        let full_region = Line(0)..Line(screen_lines as i32);
        let mut remaining = count;
        while remaining > 0 {
            let step = remaining.min(screen_lines);
            grid.scroll_up(&full_region, step);
            remaining -= step;
        }
        for (i, row) in rows.into_iter().enumerate() {
            grid[Line(i as i32 - count as i32)] = row;
        }
    }

    /// Return lines within the given scrolline ranges in the main screen.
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
        self.main_grid()
            .iter()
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

    /// Return events accumulated while processing data.
    pub(crate) fn collect_accumulated_events(&mut self) -> Vec<Event> {
        let mut events = self.events.borrow_mut();

        std::mem::take(&mut events)
    }

    /// Tell VTerm to report modifications above the given `target` scrolline.
    ///
    /// Tracking modification only applies to the main buffer.
    pub(crate) fn track_modifications_above(&mut self, target: Scrolline) {
        let screen_top = self.main_screen_top();
        if target <= screen_top {
            self.modification_tracker = None;
            return;
        }

        self.modification_tracker = Some(match self.modification_tracker.take() {
            // create new
            None => ModificationTracker {
                target,
                hashes: self.hash_lines(screen_top, target),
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
                let mut new_hashes = self.hash_lines(t.target, target);
                t.hashes.truncate(t.target - screen_top);
                new_hashes.append(&mut t.hashes);
                std::mem::swap(&mut t.hashes, &mut new_hashes);
                t.target = target;

                t
            }
            // replace existing
            Some(t) if t.target < target => ModificationTracker {
                target,
                hashes: self.hash_lines(screen_top, target),
            },
            // tracker.target = target, keep it
            Some(t) => t,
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
            let screen_top = self.main_screen_top();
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

    /// Return the scrolline that marks the beginning of the current
    /// prompt or output.
    pub(crate) fn scrollback_boundary(&self) -> Scrolline {
        self.current_prompt()
            .map(|p| p.end.unwrap_or(p.start))
            .unwrap_or(Scrolline(0))
    }

    /// Return details about the current prompt
    pub(crate) fn current_prompt(&self) -> Option<&Prompt> {
        self.current_prompt.as_ref()
    }

    pub(crate) fn has_active_prompt(&self) -> bool {
        self.current_prompt.as_ref().is_some_and(|p| p.is_active())
    }

    /// Start a regexp prompt and make it current, return true if a
    /// prompt was created.
    ///
    /// The change will *not* be reported in the next call to
    /// [VTerm::collect_changes].
    pub(crate) fn start_regexp_prompt(&mut self, start: Scrolline) -> bool {
        if self.has_active_prompt() {
            return false;
        }

        self.set_current_prompt(PromptSource::Regexp, start);

        true
    }

    /// End a regexp prompt.
    ///
    /// The change will *not* be reported in the next call to
    /// [VTerm::collect_changes].
    pub(crate) fn end_regexp_prompt(&mut self) {
        if let Some(prompt) = &mut self.current_prompt
            && prompt.source == PromptSource::Regexp
            && prompt.is_active()
        {
            let end = prompt.start + 1;
            prompt.end = Some(end);
            self.track_modifications_above(end);
        }
    }

    /// Track consecutive spaces to detect a possible PROMPT_SP hack.
    ///
    /// `before` and `after` are the cursor positions right before and
    /// right after the space was written to the terminal.
    fn report_char(&mut self, c: char, before: Point, after: Point) {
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
    fn report_carriage_return(&mut self) {
        let Some((seen_spaces, after)) = self.spaces.take() else {
            return;
        };
        if after != self.grid().cursor.point
            || self.mode().contains(TermMode::ALT_SCREEN)
            || seen_spaces < (self.columns() - 1)
        {
            return;
        }

        self.cleanup_prompt_sp();

        self.last_prompt_sp = self.scrolline_at_cursor();
    }

    /// Cleanup after a shell's PROMPT-SP hack.
    ///
    /// This change marks the spaces issued by the hack as blank, so as not to
    /// confuse the display.
    fn cleanup_prompt_sp(&mut self) {
        let grid = self.grid_mut();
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

        self.add_damage(cursor_line);
        if damaged_prev_line {
            self.add_damage(prev_line);
        }
    }

    /// React to bracketed paste being set or unset.
    fn set_bracketed_paste(&mut self, value: bool) {
        if value && !self.mode().intersects(TermMode::BRACKETED_PASTE) {
            let (mut start, column) = self.scrolline_position_at_cursor();

            // Handle the ZSH case, where BRACKETED_PASTE is turned on
            // where user input is expected and not at the beginning of
            // the prompt, like Bash or Fish.
            if self.last_prompt_sp < start && (start - self.last_prompt_sp) <= 2 && column.0 > 0 {
                start = self.last_prompt_sp;
            }

            self.report_prompt(PromptSource::BracketedPaste, start);
            return;
        }
        if !value && self.mode().intersects(TermMode::BRACKETED_PASTE) {
            let (at_cursor, cursor_column) = self.scrolline_position_at_cursor();
            let end = if cursor_column.0 == 0 {
                at_cursor
            } else {
                at_cursor + 1
            };
            self.end_prompt(PromptSource::BracketedPaste, end);
        }
    }

    fn osc133_prompt_start(&mut self, args: ansi::KeyValueArgs<'_>) {
        if self.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        let start = self.scrolline_at_cursor();
        self.report_prompt(PromptSource::Osc133, start);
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

    fn osc133_command_start(&mut self) {
        if self.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        if self.has_active_prompt() {
            let pos = self.scrolline_position_at_cursor();
            self.update_prompt(PromptOptions {
                user_input_start: Some(pos),
                ..PromptOptions::default()
            });
        }
    }

    /// Handle OSC 133 C
    fn osc133_command_executed(&mut self, args: ansi::KeyValueArgs<'_>) {
        if self.mode().contains(TermMode::ALT_SCREEN) {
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
        self.osc133_command_end();
    }

    fn osc133_command_finished(&mut self, exit_status: Option<u8>) {
        if self.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        let cursor = self.scrolline_at_cursor();
        self.record(VTermChange::Prompt(PromptChange::CommandFinished(
            exit_status,
            cursor,
        )));
        self.osc133_command_end();
    }

    fn osc133_command_end(&mut self) {
        if self.mode().contains(TermMode::ALT_SCREEN) {
            return;
        }
        let end = self.scrolline_at_cursor();
        self.end_prompt(PromptSource::Osc133, end);
    }

    fn report_prompt(&mut self, source: PromptSource, start: Scrolline) {
        self.current_prompt.take_if(|p| p.is_ended());
        match &mut self.current_prompt {
            None => {
                // Create new
                self.set_current_prompt(source, start);
                self.record(VTermChange::Prompt(PromptChange::Start(source, start)));
            }
            Some(current) if current.source < source => {
                // Overwrite
                current.source = source;
                current.start = start;
                self.record(VTermChange::Prompt(PromptChange::StartOrReplace(
                    source, start,
                )));
            }
            Some(current) if current.source == source && start > current.start => {
                // Replace
                self.record(VTermChange::Prompt(PromptChange::End(start)));

                self.set_current_prompt(source, start);
                self.record(VTermChange::Prompt(PromptChange::Start(source, start)));
            }
            _ => {} // Ignore
        }
    }

    fn set_current_prompt(&mut self, source: PromptSource, start: Scrolline) {
        self.current_prompt = Some(Prompt {
            source,
            start,
            end: None,
            options: PromptOptions::default(),
        });
        self.track_modifications_above(start);
    }

    fn update_prompt(&mut self, options: PromptOptions) {
        if let Some(current) = &mut self.current_prompt
            && current.is_active()
        {
            current.options.apply(&options);
            self.record(VTermChange::Prompt(PromptChange::Update(options)));
        }
    }

    fn end_prompt(&mut self, source: PromptSource, mut end: Scrolline) {
        if let Some(prompt) = &mut self.current_prompt
            && prompt.is_active()
            && prompt.source == source
        {
            if prompt.start == end {
                end += 1;
            }
            prompt.end = Some(end);
            self.record(VTermChange::Prompt(PromptChange::End(end)));
            self.track_modifications_above(end);
        }
    }

    /// End any active prompt. This is called when the terminal is reset.
    fn reset_prompt(&mut self, end: Scrolline) {
        self.spaces = None;
        if let Some(prompt) = &mut self.current_prompt
            && prompt.is_active()
        {
            prompt.end = Some(end);
            self.record(VTermChange::Prompt(PromptChange::End(end)));
        }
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

/// Helper for processing events and reporting them to the PTY.
pub(crate) struct EventProcessor<'e> {
    env: &'e Env,
    pty_write_func: Value<'e>,
}
impl<'e> EventProcessor<'e> {
    pub(crate) fn new(env: &'e Env, pty_write_func: Value<'e>) -> Self {
        Self {
            env,
            pty_write_func,
        }
    }

    fn internal_send_event(&self, event: Event) -> Result<()> {
        match event {
            Event::PtyWrite(data) => {
                self.pty_write_func.call((data,))?;
            }
            Event::ColorRequest(index, rgb_to_seq) => {
                if let Some(named) = render::named_color_for_color_request(index)
                    && let Some(color) =
                        render::to_emacs_color_rgb(self.env, Color::Named(named), true)?
                {
                    self.pty_write_func.call((&rgb_to_seq(color),))?;
                }
            }
            Event::ClipboardStore(clipboard, data) => match clipboard {
                ClipboardType::Clipboard => {
                    self.env.call(kill_new, (data,))?;
                }
                ClipboardType::Selection => {}
            },
            Event::ClipboardLoad(clipboard, formatter) => match clipboard {
                ClipboardType::Clipboard => {
                    let data: Option<String> = self
                        .env
                        .call(current_kill, (0,))
                        .and_then(|v| v.into_rust())
                        .unwrap_or(None);
                    if let Some(data) = data {
                        let _ = self.pty_write_func.call((formatter(&data),))?;
                    }
                }
                ClipboardType::Selection => {}
            },

            // Irrelevant
            Event::MouseCursorDirty | Event::CursorBlinkingChange => {}
            Event::Wakeup | Event::Bell | Event::Exit | Event::ChildExit(_) => {}

            // Unsupported
            Event::TextAreaSizeRequest(_) => {}

            // Intercepted in the handler
            Event::Title(_) => {}
            Event::ResetTitle => {}
        }

        Ok(())
    }
}

impl<'e> EventListener for EventProcessor<'e> {
    fn send_event(&self, event: Event) {
        let _ = self.internal_send_event(event);

        // TODO: forward errors to the lisp layer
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
    events: Rc<RefCell<Vec<Event>>>,
}

impl EventListener for EventAccumulator {
    fn send_event(&self, event: Event) {
        self.events.borrow_mut().push(event);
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
        for ev in self.vterm.collect_accumulated_events() {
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
        self.vterm.record(VTermChange::Title(title));
    }

    fn set_cursor_style(&mut self, s: Option<ansi::CursorStyle>) {
        self.vterm.inner.set_cursor_style(s);
    }

    fn set_cursor_shape(&mut self, shape: ansi::CursorShape) {
        self.vterm.inner.set_cursor_shape(shape);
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

        self.flush_events();
    }

    fn device_status(&mut self, n: usize) {
        self.vterm.inner.device_status(n);

        self.flush_events();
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

    fn input(&mut self, c: char) {
        let before = self.vterm.grid().cursor.point;
        self.vterm.inner.input(c);
        let after = self.vterm.grid().cursor.point;
        self.vterm.report_char(c, before, after);
    }

    fn carriage_return(&mut self) {
        self.vterm.report_carriage_return();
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
                if let Some(prompt) = self.vterm.current_prompt()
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
        if self.vterm.mode().contains(TermMode::ALT_SCREEN) {
            self.vterm.inner.swap_alt();
        }
        self.vterm.inner.clear_screen(ClearMode::All);
        self.clear_scrollback();

        let screen_top = self.vterm.scrolline_at_screen_top();
        let saved_rows = self.vterm.take_history();

        self.vterm.reset_prompt(screen_top);
        self.vterm.inner.reset_state();
        self.vterm.restore_history(saved_rows);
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

        self.flush_events();
    }

    fn set_private_mode(&mut self, mode: PrivateMode) {
        if let PrivateMode::Named(NamedPrivateMode::BracketedPaste) = mode {
            self.vterm.set_bracketed_paste(true);
        }
        self.vterm.inner.set_private_mode(mode);
    }

    fn unset_private_mode(&mut self, mode: PrivateMode) {
        if let PrivateMode::Named(NamedPrivateMode::BracketedPaste) = mode {
            self.vterm.set_bracketed_paste(false);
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

        self.flush_events();
    }

    fn reset_color(&mut self, index: usize) {
        self.vterm.inner.reset_color(index);
    }

    fn clipboard_store(&mut self, clipboard: u8, base64: &[u8]) {
        self.vterm.inner.clipboard_store(clipboard, base64);

        self.flush_events();
    }

    fn clipboard_load(&mut self, clipboard: u8, terminator: &str) {
        self.vterm.inner.clipboard_load(clipboard, terminator);

        self.flush_events();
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

        self.flush_events();
    }

    fn text_area_size_chars(&mut self) {
        self.vterm.inner.text_area_size_chars();

        self.flush_events();
    }

    fn set_hyperlink(&mut self, hyperlink: Option<ansi::Hyperlink>) {
        self.vterm.inner.set_hyperlink(hyperlink);
    }

    fn set_mouse_cursor_icon(&mut self, icon: ansi::cursor_icon::CursorIcon) {
        self.vterm.inner.set_mouse_cursor_icon(icon);
    }

    fn report_keyboard_mode(&mut self) {
        self.vterm.inner.report_keyboard_mode();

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

        self.flush_events();
    }

    fn set_scp(&mut self, char_path: ansi::ScpCharPath, update_mode: ansi::ScpUpdateMode) {
        self.vterm.inner.set_scp(char_path, update_mode);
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
        events: Rc<RefCell<Vec<Event>>>,
    }

    impl Fixture {
        fn setup(width: usize, height: usize) -> Self {
            Self {
                vterm: VTerm::new(width, height, VTermOptions::default()),
                processor: VTermProcessor::new(),
                events: Rc::new(RefCell::new(vec![])),
            }
        }

        fn handler(&mut self) -> HandlerProxy<'_, EventAccumulator> {
            HandlerProxy::new(
                &mut self.vterm,
                EventAccumulator {
                    events: Rc::clone(&self.events),
                },
            )
        }

        fn row_to_string(&self, line: Line) -> String {
            row_to_string(&self.vterm.grid()[line])
        }

        fn process_bytes(&mut self, bytes: &[u8]) {
            self.processor.process_bytes(
                &mut self.vterm,
                bytes,
                EventAccumulator {
                    events: Rc::clone(&self.events),
                },
            );
        }

        fn scrollback_rows(&self) -> Vec<String> {
            self.vterm
                .main_grid()
                .history_iter()
                .map(|(_, row)| row)
                .map(row_to_string)
                .collect::<Vec<String>>()
        }

        fn screen_rows(&self) -> Vec<String> {
            self.vterm
                .grid()
                .screen_iter()
                .map(|(_, r)| row_to_string(r))
                .collect::<Vec<String>>()
        }
    }

    #[test]
    fn scrollback_empty() {
        let mut fixture = Fixture::setup(10, 3);
        let vterm = &mut fixture.vterm;

        vterm.enable_scrollback();

        assert_eq!(0, vterm.grid().history_size());
    }

    #[test]
    fn disabled_scrollback() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.vterm.disable_scrollback();

        // fill and scroll terminal
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        // scrollback remains empty
        let vterm = &fixture.vterm;
        assert_eq!(0, vterm.grid().history_size());
    }

    #[test]
    fn scrollback_from_grid() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        // fill and scroll terminal
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        // the first three lines are no included into history
        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            fixture.scrollback_rows()
        );
    }

    #[test]
    fn clear_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        let vterm = &mut fixture.vterm;
        assert_eq!(3, vterm.grid().history_size());

        vterm.clear_scrollback(Scrolline(0));

        assert_eq!(0, vterm.grid().history_size());
    }

    #[test]
    fn erase_scrollback_range_empty() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        // Empty range on empty scrollback
        fixture.vterm.erase_scrollback_range(Line(0), Line(0));
        assert_eq!(0, fixture.vterm.grid().history_size());
        assert_eq!(Scrolline(0), fixture.vterm.base_scrolline());

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-5), Line(-5));
        vterm.erase_scrollback_range(Line(-2), Line(-2));
        vterm.erase_scrollback_range(Line(0), Line(0));

        assert_eq!(5, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(
            vec!["line 1", "line 2", "line 3", "line 4", "line 5"],
            fixture.scrollback_rows()
        );
    }

    #[test]
    fn erase_scrollback_range_all() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let vterm = &mut fixture.vterm;
        assert_eq!(5, vterm.grid().history_size());
        vterm.erase_scrollback_range(
            {
                let this = &vterm;
                this.grid().topmost_line()
            },
            Line(0),
        );

        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(5), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
    }

    #[test]
    fn erase_scrollback_range_prefix() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-5), Line(-3));

        assert_eq!(Scrolline(2), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 3", "line 4", "line 5"],
            fixture.scrollback_rows()
        );
        assert_eq!(vec!["line 6", "line 7", ""], fixture.screen_rows());
    }

    #[test]
    fn erase_scrollback_range_middle() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-4), Line(-2));

        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(3), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 4", "line 5"],
            fixture.scrollback_rows()
        );
        assert_eq!(vec!["line 6", "line 7", ""], fixture.screen_rows());
    }

    #[test]
    fn erase_scrollback_range_suffix() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-2), Line(0));

        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(3), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            fixture.scrollback_rows()
        );
        assert_eq!(vec!["line 6", "line 7", ""], fixture.screen_rows());
    }

    #[test]
    fn erase_scrollback_range_with_wrapped_lines() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        // "1234567890" (wrapped), "12345" (not wrapped), "line 2" (not wrapped) in grid history
        fixture.process_bytes(b"123456789012345\r\nline 2\r\nline 3\r\nline 4\r\nline 5");
        let vterm = &mut fixture.vterm;
        assert_eq!(3, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());

        // Erase only the wrapped part "1234567890" at Line(-3)
        vterm.erase_scrollback_range(Line(-3), Line(-2));
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(vec!["12345", "line 2"], fixture.scrollback_rows());

        // Erase "line 2" at Line(-1) (non-wrapped)
        let vterm = &mut fixture.vterm;
        vterm.erase_scrollback_range(Line(-1), Line(0));
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(1), vterm.scrolline_at_screen_top());
        assert_eq!(vec!["12345"], fixture.scrollback_rows());
    }

    #[test]
    fn erase_scrollback_range_preserves_grid_reflow() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        // History: "line 1" (Line(-3)), "line 2" (Line(-2)), "1234567890" (wrapped, Line(-1))
        // Screen: "12345" (Line(0)), "line 3" (Line(1)), "line 4" (Line(2))
        fixture.process_bytes(b"line 1\r\nline 2\r\n123456789012345\r\nline 3\r\nline 4");
        assert_eq!(3, fixture.vterm.grid().history_size());

        // Erase middle row "line 2" at Line(-2)
        fixture.vterm.erase_scrollback_range(Line(-2), Line(-1));
        assert_eq!(vec!["line 1", "1234567890"], fixture.scrollback_rows());

        // Resizing wider should still reflow the wrapped line from grid history
        fixture.vterm.resize(20, 3);
        assert_eq!(
            "123456789012345",
            row_to_string(&fixture.vterm.grid()[Line(0)])
        );
    }

    #[test]
    #[should_panic(expected = "Invalid row range")]
    fn erase_scrollback_range_invalid_order() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.erase_scrollback_range(Line(-1), Line(-2));
    }

    #[test]
    #[should_panic(expected = "Invalid range start")]
    fn erase_scrollback_range_start_too_low() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.erase_scrollback_range(Line(-10), Line(0));
    }

    #[test]
    #[should_panic(expected = "Invalid range end")]
    fn erase_scrollback_range_end_positive() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture.vterm.erase_scrollback_range(Line(-1), Line(1));
    }

    #[test]
    fn test_update_history_shrinks_oldest() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        assert_eq!("line 1", row_to_string(&fixture.vterm.grid()[Line(-3)]));
        assert_eq!("line 2", row_to_string(&fixture.vterm.grid()[Line(-2)]));
        assert_eq!("line 3", row_to_string(&fixture.vterm.grid()[Line(-1)]));

        fixture.vterm.inner.grid_mut().update_history(1);
        fixture
            .vterm
            .inner
            .grid_mut()
            .update_history(SCROLLBACK_SIZE);

        assert_eq!("line 3", row_to_string(&fixture.vterm.grid()[Line(-1)]));
    }

    #[test]
    fn test_reflow_wrapped_in_history_on_resize() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"123456789012345\r\nline 2\r\nline 3");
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
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let vterm = &mut fixture.vterm;
        assert_eq!(5, vterm.grid().history_size());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());

        // Limit on screen: nothing erased in scrollback, change still reported.
        vterm.clear_scrollback(Scrolline(5));
        assert_eq!(5, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(5))],
            vterm.collect_changes().unwrap()
        );

        // Limit beyond bottom of screen: nothing erased in scrollback, change still reported.
        vterm.clear_scrollback(Scrolline(20));
        assert_eq!(5, vterm.grid().history_size());
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(20))],
            vterm.collect_changes().unwrap()
        );

        // Limit in middle of scrollback (scrolline 2): keeps "line 1" and "line 2".
        vterm.clear_scrollback(Scrolline(2));
        assert_eq!(Scrolline(0), vterm.base_scrolline());
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(vec!["line 1", "line 2"], fixture.scrollback_rows());
    }

    #[test]
    fn clear_scrollback_limit_before_base_scrolline() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.flush_scrollback();
        assert_eq!(Scrolline(3), fixture.vterm.base_scrolline());

        fixture.process_bytes(b"line 6\r\nline 7\r\n");
        let vterm = &mut fixture.vterm;
        assert_eq!(2, vterm.grid().history_size());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());

        // Limit before base_scrolline clears all remaining scrollback.
        vterm.clear_scrollback(Scrolline(1));
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(5), vterm.base_scrolline());
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(1))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_with_wrapped_limit() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        // Scrolline 0: "line 1"
        // Scrolline 1: "1234567890" (wrapped) + "12345"
        // Scrolline 2: "line 2"
        fixture.process_bytes(b"line 1\r\n123456789012345\r\nline 2\r\nline 3\r\nline 4\r\n");
        let vterm = &mut fixture.vterm;
        assert_eq!(4, vterm.grid().history_size());
        assert_eq!(Scrolline(3), vterm.scrolline_at_screen_top());

        // Clearing from scrolline 1 removes both wrapped rows of scrolline 1 and scrolline 2.
        vterm.clear_scrollback(Scrolline(1));
        assert_eq!(Scrolline(1), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(1))],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(vec!["line 1"], fixture.scrollback_rows());
    }

    #[test]
    fn clear_scrollback_without_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        assert_eq!(3, fixture.vterm.grid().history_size());

        fixture.handler().clear_screen(ansi::ClearMode::Saved);
        assert_eq!(0, fixture.vterm.grid().history_size());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(0))],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_with_active_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        // Scrollines 0, 1 before prompt; active prompt starts at scrolline 2 and spans into scrollback
        fixture.process_bytes(
            b"line 1\r\nline 2\r\n\x1b]133;A\x07prompt\r\n$ \x1b]133;B\x07cmd1\r\ncmd2\r\ncmd3",
        );
        assert_eq!(3, fixture.vterm.grid().history_size());
        fixture.vterm.collect_changes().unwrap();

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(vec!["line 1", "line 2"], fixture.scrollback_rows());
    }

    #[test]
    fn clear_scrollback_with_ended_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        // Scrolline 0: "line 1"
        // Scrolline 1: "$ clear" (prompt start=1, end=2)
        // Scrollines 2..6: output scrolling into scrollback
        fixture.process_bytes(
            b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07clear\r\n\x1b]133;C\x07out 1\r\nout 2\r\nout 3\r\nout 4",
        );
        assert_eq!(3, fixture.vterm.grid().history_size());
        fixture.vterm.collect_changes().unwrap();

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(Scrolline(2), vterm.scrolline_at_screen_top());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(2))],
            vterm.collect_changes().unwrap()
        );
        assert_eq!(vec!["line 1", "$ clear"], fixture.scrollback_rows());
    }

    #[test]
    fn clear_scrollback_with_ended_prompt_on_screen_bottom() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        // Scrollines 0, 1 in scrollback; scrollines 2, 3, 4 on screen.
        // Prompt starts at scrolline 4 and ends on the same line -> end = Scrolline(5),
        // which is past the bottom of the screen.
        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n\x1b]133;A\x07$ \x1b]133;B\x07clear\x1b]133;C\x07",
        );
        assert_eq!(2, fixture.vterm.grid().history_size());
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
        fixture.vterm.enable_scrollback();
        fixture.vterm.set_options(VTermOptions {
            allow_clearing_scrollback: true,
            ..Default::default()
        });

        fixture.process_bytes(
            b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07clear\r\n\x1b]133;C\x07out 1\r\nout 2\r\nout 3",
        );
        assert_eq!(2, fixture.vterm.grid().history_size());
        fixture.vterm.collect_changes().unwrap();

        fixture.process_bytes(b"\x1b[3J");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(
            vec![VTermChange::ClearScrollback(Scrolline(0))],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_scrollback_in_alt_screen() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();
        fixture.vterm.set_options(VTermOptions {
            allow_clearing_scrollback: true,
            ..Default::default()
        });

        fixture.process_bytes(b"line 1\r\nline2\r\nline3\r\nline4\r\nline5\r\n");
        assert_eq!(3, fixture.vterm.grid().history_size());

        fixture.process_bytes(b"\x1b[?1049h"); // alt screen
        fixture.vterm.collect_changes().unwrap(); // empty changes
        fixture.process_bytes(b"\x1b[3J"); // clear scrollback

        // scrollback shouldn't be cleared when in alt screen
        let vterm = &mut fixture.vterm;
        assert_eq!(3, vterm.inner.main_grid().history_size());
        assert_eq!(Vec::<VTermChange>::new(), vterm.collect_changes().unwrap());
    }

    #[test]
    fn clear_screen_without_prompt() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");
        fixture.process_bytes(b"\x1b[2J");

        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            fixture.scrollback_rows()
        );
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.grid().bottommost_line().0 {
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
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"\x1b[2J");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(
            vec![VTermChange::ClearedScreen],
            vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn clear_screen_with_prompt_at_top() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"\x1b]133;A\x07prompt\r\n$ \x1b]133;B\x07cmd");
        fixture.vterm.collect_changes().unwrap();
        fixture.process_bytes(b"\x1b[2J");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.grid().history_size());
        for line in 0..=vterm.grid().bottommost_line().0 {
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
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\n\x1b]133;A\x07prompt\r\n$ \x1b]133;B\x07cmd");
        fixture.vterm.collect_changes().unwrap();
        fixture.process_bytes(b"\x1b[2J");

        assert_eq!(vec!["line 1"], fixture.scrollback_rows());
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.grid().bottommost_line().0 {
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
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07clear\r\n\x1b]133;C\x07");
        fixture.vterm.collect_changes().unwrap();
        fixture.process_bytes(b"\x1b[2J");

        assert_eq!(vec!["$ clear"], fixture.scrollback_rows());
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.grid().bottommost_line().0 {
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
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");

        // scrollback is initially empty
        assert_eq!(0, fixture.vterm.grid().history_size());

        // reset clears the screen and clears scrollback from Scrolline(0)
        // when there has never been any prompt.
        fixture.handler().reset_state();

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(3), vterm.scrolline_at_screen_top());
        for line in 0..=vterm.grid().bottommost_line().0 {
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
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\n\x1b]133;A\x07$ \x1b]133;B\x07cmd");
        fixture.vterm.collect_changes().unwrap();
        fixture.process_bytes(b"\x1bc");

        assert_eq!(vec!["line 1"], fixture.scrollback_rows());
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.grid().bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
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
        fixture.vterm.enable_scrollback();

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
        fixture.vterm.enable_scrollback();
        fixture.vterm.set_options(VTermOptions {
            allow_clearing_scrollback: true,
            ..Default::default()
        });

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3");
        fixture.process_bytes(b"\x1bc");

        let vterm = &mut fixture.vterm;
        assert_eq!(0, vterm.grid().history_size());
        assert_eq!(Scrolline(3), vterm.scrolline_at_screen_top());
        for line in 0..=vterm.grid().bottommost_line().0 {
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
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n\x1b]133;A\x07$ \x1b]133;B\x07cmd",
        );
        fixture.process_bytes(b"\x1bc");

        assert_eq!(
            vec!["line 1", "line 2", "line 3", "line 4", "line 5"],
            fixture.scrollback_rows()
        );
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.grid().bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
        }
    }

    #[test]
    fn reset_in_alt_screen_preserves_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\n\x1b]133;A\x07$ \x1b]133;B\x07vim\r\n\x1b]133;C\x07",
        );
        assert_eq!(vec!["line 1"], fixture.scrollback_rows());

        fixture.process_bytes(b"\x1b[?1049h\x1b[Halt content");
        fixture.process_bytes(b"\x1bc");
        assert!(!fixture.vterm.mode().contains(TermMode::ALT_SCREEN));

        assert_eq!(vec!["line 1", "line 2", "$ vim"], fixture.scrollback_rows());
        let vterm = &mut fixture.vterm;
        for line in 0..=vterm.grid().bottommost_line().0 {
            assert!(vterm.grid()[Line(line)].is_clear());
        }
    }

    #[test]
    fn screen_top_scrolline_empty() {
        let vterm = VTerm::new(10, 3, VTermOptions::default());
        assert_eq!(Scrolline(0), vterm.scrolline_at_screen_top());
    }

    #[test]
    fn screen_top_scrolline_with_history() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        // 3 scrollines/5 terminal lines
        fixture.process_bytes(b"line 1 is long\r\nline 2\r\nline 3 is long\r\n");
        // writing 3 terminal lines puts everything above into history
        fixture.process_bytes(b"line 4\r\nline 5\r\n");
        assert_eq!(Scrolline(3), fixture.vterm.scrolline_at_screen_top());
        assert_eq!(5, fixture.vterm.grid().history_size());

        // 2 more scrollines scroll into history
        fixture.process_bytes(b"line 6 is long\r\nline 7");
        let vterm = &fixture.vterm;
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());
        assert_eq!(7, vterm.grid().history_size());
    }

    #[test]
    fn screen_top_scrolline_after_clear_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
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
        let vterm = VTerm::new(10, 3, VTermOptions::default());
        assert_eq!(Scrolline(0), vterm.scrolline_at_cursor());
        assert_eq!(
            (Scrolline(0), Column(0)),
            vterm.scrolline_position_at_cursor()
        );
    }

    #[test]
    fn scrolline_at_cursor_with_wrapped_lines() {
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);
        fixture.process_bytes(b"line 1\r\nline 2\r\n");

        let vterm = &mut fixture.vterm;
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
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &mut fixture.vterm;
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
    fn terminal_line_for_scrolline_out_of_bounds() {
        let mut fixture = Fixture::setup(10, 3);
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
    fn terminal_line_for_scrolline_in_alt_screen() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.process_bytes(b"\x1b[?1049halt 1\r\nalt 2\r\n");

        let vterm = &mut fixture.vterm;
        assert!(vterm.mode().contains(TermMode::ALT_SCREEN));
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
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(3)));
        assert!(vterm.mode().contains(TermMode::ALT_SCREEN));
    }

    #[test]
    fn terminal_line_for_scrolline_in_alt_screen_with_history() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.process_bytes(b"\x1b[?1049halt 1\r\nalt 2");

        let vterm = &mut fixture.vterm;
        assert!(vterm.mode().contains(TermMode::ALT_SCREEN));
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());

        // Main screen history and lines above cursor are not mapped while in alt screen.
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(0)));
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(1)));
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(2)));
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(3)));
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(4)));

        // Alt screen lines start at scrolline_at_screen_top().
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
        assert!(vterm.mode().contains(TermMode::ALT_SCREEN));
    }

    #[test]
    fn terminal_line_for_scrolline_in_alt_screen_with_wrapped_lines() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.resize(10, 4);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.process_bytes(b"\x1b[?1049h\x1b[HA long line....\r\nalt 2");

        let vterm = &mut fixture.vterm;
        assert!(vterm.mode().contains(TermMode::ALT_SCREEN));
        assert_eq!(Scrolline(5), vterm.scrolline_at_screen_top());

        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(4)));
        assert_eq!(
            Some(Line(0)),
            vterm.terminal_line_for_scrolline(Scrolline(5))
        );
        assert_eq!(
            Some(Line(2)),
            vterm.terminal_line_for_scrolline(Scrolline(6))
        );
        assert_eq!(
            Some(Line(3)),
            vterm.terminal_line_for_scrolline(Scrolline(7))
        );
        assert_eq!(None, vterm.terminal_line_for_scrolline(Scrolline(8)));
    }

    #[test]
    fn scrolline_with_wrapped_lines() {
        let mut fixture = Fixture::setup(10, 3);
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
    fn scrolline_range() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &fixture.vterm;
        assert_eq!(0, vterm.scrolline_range(Scrolline(1), Scrolline(1)).count());
        assert_eq!(0, vterm.scrolline_range(Scrolline(3), Scrolline(3)).count());
    }

    #[test]
    fn scrolline_range_end_beyond_available() {
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let vterm = &fixture.vterm;
        vterm.scrolline_range(Scrolline(3), Scrolline(1)).count();
    }

    #[test]
    #[should_panic]
    fn scrolline_range_before_base() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.vterm.clear_scrollback(Scrolline(0));

        let vterm = &fixture.vterm;
        assert_eq!(Scrolline(3), vterm.base_scrolline());
        vterm.scrolline_range(Scrolline(0), Scrolline(4)).count();
    }

    #[test]
    fn collect_mode_changes_kkp() {
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);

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
        let mut fixture = Fixture::setup(10, 3);
        fixture.process_bytes("a⏎         \r$ b⏎         \r$ ".as_bytes());

        assert_eq!("a⏎", row_to_string(&fixture.vterm.grid()[Line(0)]));
        assert_eq!("$ b⏎", row_to_string(&fixture.vterm.grid()[Line(1)]));
        assert_eq!("$ ", row_to_string(&fixture.vterm.grid()[Line(2)]));
    }

    #[test]
    fn track_modifications_above() -> Result<()> {
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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
        let mut fixture = Fixture::setup(10, 3);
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

    #[test]
    fn screen_is_empty_initial_and_whitespace() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.resize(10, 4);

        assert!(fixture.vterm.screen_is_empty());

        fixture.process_bytes(b"   \t\r\n  \t \r\n\t");
        assert!(fixture.vterm.screen_is_empty());
    }

    #[test]
    fn screen_is_empty_with_content_and_clear() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.resize(10, 4);

        fixture.process_bytes(b"\r\n\r\n   x");
        assert!(!fixture.vterm.screen_is_empty());

        // Clear screen
        fixture.process_bytes(b"\x1b[2J");
        assert!(fixture.vterm.screen_is_empty());
    }

    #[test]
    fn screen_is_empty_ignores_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.resize(10, 3);
        fixture.vterm.enable_scrollback();

        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2");
        assert!(!fixture.vterm.screen_is_empty());

        // Push all content into scrollback, leaving the screen empty
        fixture.process_bytes(b"\r\n\r\n\r\n");
        assert!(fixture.vterm.grid().history_size() >= 3);
        assert!(fixture.vterm.screen_is_empty());
    }

    #[test]
    fn screen_is_empty_alt_screen() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.resize(10, 4);

        fixture.process_bytes(b"main screen");
        assert!(!fixture.vterm.screen_is_empty());

        // Entering alt screen starts with an empty screen
        fixture.process_bytes(b"\x1b[?1049h");
        assert!(fixture.vterm.screen_is_empty());

        fixture.process_bytes(b"alt");
        assert!(!fixture.vterm.screen_is_empty());

        // Leaving alt screen restores non-empty main screen
        fixture.process_bytes(b"\x1b[?1049l");
        assert!(!fixture.vterm.screen_is_empty());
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
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::Start(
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
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::Start(
                    PromptSource::BracketedPaste,
                    Scrolline(2)
                )),
            ],
            fixture.vterm.collect_changes().unwrap()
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
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
                VTermChange::Prompt(PromptChange::Start(
                    PromptSource::BracketedPaste,
                    Scrolline(3)
                )),
            ],
            fixture.vterm.collect_changes().unwrap()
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
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::Start(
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::CommandFinished(Some(0), Scrolline(2))),
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(2))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(2), Column(2))),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(1))),
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(1))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                })),
            ],
            fixture.vterm.collect_changes().unwrap()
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
                VTermChange::Prompt(PromptChange::CommandFinished(None, Scrolline(3))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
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
                    PromptSource::BracketedPaste,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::StartOrReplace(
                    PromptSource::Osc133,
                    Scrolline(1)
                )),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
                VTermChange::Prompt(PromptChange::CommandFinished(None, Scrolline(3))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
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
            Some((Scrolline(0), Column(2)))
        );

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Click),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
            Some((Scrolline(0), Column(2)))
        );

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    movement_type: Some(MovementType::Multiline),
                    left_key: Some("\x1b[1;1u".to_string()),
                    right_key: Some("\x1b[1u".to_string()),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(1))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(1))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(1))),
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
        assert!(fixture.vterm.mode().contains(TermMode::ALT_SCREEN));
        fixture.vterm.collect_changes().unwrap();

        fixture.process_bytes(
            b"\x1b]133;A;click_events=1\x07$ \x1b]133;B\x07echo ok\r\n\x1b]133;C\x07",
        );
        assert!(!fixture.vterm.mode().contains(TermMode::MOUSE_REPORT_CLICK));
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
    fn detect_osc133_cmdline_url_preferred_over_cmdline() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07echo\r\n");
        fixture.process_bytes(b"\x1b]133;C;cmdline=from\\ q;cmdline_url=from%20url\x07");

        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    cmdline: Some("from url".to_string()),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(0))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
                VTermChange::Prompt(PromptChange::Start(PromptSource::Osc133, Scrolline(1))),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(1), Column(2))),
                    ..PromptOptions::default()
                })),
                VTermChange::Prompt(PromptChange::End(Scrolline(2))),
            ],
            fixture.vterm.collect_changes().unwrap()
        );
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

    #[test]
    fn regexp_prompt_start_and_end() {
        let mut fixture = Fixture::setup(20, 10);

        assert_eq!(None, fixture.vterm.current_prompt());

        assert!(fixture.vterm.start_regexp_prompt(Scrolline(5)));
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
        assert!(!fixture.vterm.start_regexp_prompt(Scrolline(6)));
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

        assert!(fixture.vterm.start_regexp_prompt(Scrolline(10)));
        let current = fixture.vterm.current_prompt().unwrap();
        assert!(current.is_active());
        assert_eq!(current.start, Scrolline(10));
    }

    #[test]
    fn reset_with_ended_prompt() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.process_bytes(b"one\r\n");
        fixture.process_bytes(b"> ");

        fixture
            .vterm
            .report_prompt(PromptSource::Osc133, Scrolline(1));
        assert_eq!(
            vec![VTermChange::Prompt(PromptChange::Start(
                PromptSource::Osc133,
                Scrolline(1)
            ))],
            fixture.vterm.collect_changes().unwrap()
        );
        fixture.process_bytes(b"echo ok\r\n");

        fixture.vterm.osc133_command_end();
        assert_eq!(
            vec![VTermChange::Prompt(PromptChange::End(Scrolline(2)))],
            fixture.vterm.collect_changes().unwrap()
        );

        fixture.vterm.reset_prompt(Scrolline(10));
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
    }

    #[test]
    fn reset_with_no_prompt() {
        let mut fixture = Fixture::setup(20, 10);

        fixture.vterm.reset_prompt(Scrolline(3));
        assert_eq!(None, fixture.vterm.current_prompt());
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn reset_with_active_prompt() {
        let mut fixture = Fixture::setup(20, 10);

        fixture
            .vterm
            .report_prompt(PromptSource::Osc133, Scrolline(0));
        assert_eq!(
            vec![VTermChange::Prompt(PromptChange::Start(
                PromptSource::Osc133,
                Scrolline(0)
            ))],
            fixture.vterm.collect_changes().unwrap()
        );
        fixture.vterm.reset_prompt(Scrolline(4));
        let prompt = fixture
            .vterm
            .current_prompt()
            .expect("ended prompt should be kept after reset");
        // prompt should be ended be reset
        assert!(prompt.is_ended());
        assert_eq!(prompt.end, Some(Scrolline(4)));
        assert_eq!(
            vec![VTermChange::Prompt(PromptChange::End(Scrolline(4)))],
            fixture.vterm.collect_changes().unwrap()
        );
    }

    #[test]
    fn start_regexp_prompt_fails_when_prompt_active() {
        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        assert!(!fixture.vterm.start_regexp_prompt(Scrolline(0)));

        let mut fixture = Fixture::setup(20, 10);
        fixture.process_bytes(b"\x1b[?2004h$ ");
        assert!(!fixture.vterm.start_regexp_prompt(Scrolline(0)));
    }

    #[test]
    fn detect_osc133_overwrites_regexp_prompt() {
        let mut fixture = Fixture::setup(20, 10);
        assert!(fixture.vterm.start_regexp_prompt(Scrolline(0)));
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );

        fixture.process_bytes(b"\x1b]133;A\x07$ \x1b]133;B\x07");
        assert_eq!(
            vec![
                VTermChange::Prompt(PromptChange::StartOrReplace(
                    PromptSource::Osc133,
                    Scrolline(0)
                )),
                VTermChange::Prompt(PromptChange::Update(PromptOptions {
                    user_input_start: Some((Scrolline(0), Column(2))),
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
    }

    #[test]
    fn detect_bracketed_paste_overwrites_regexp_prompt() {
        let mut fixture = Fixture::setup(20, 10);
        assert!(fixture.vterm.start_regexp_prompt(Scrolline(0)));
        assert_eq!(
            Vec::<VTermChange>::new(),
            fixture.vterm.collect_changes().unwrap()
        );

        fixture.process_bytes(b"\x1b[?2004h$ ");
        assert_eq!(
            vec![
                VTermChange::BracketedPaste(true),
                VTermChange::Prompt(PromptChange::StartOrReplace(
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
    }
}
