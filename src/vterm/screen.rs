use crate::gridext::{CellExt, GridExt, RowExt};
use crate::types::{ScrollPoint, Scrolline};
use crate::vterm::damage::GridDamage;
use crate::vterm::events::EventAccumulator;
use alacritty_terminal::event::Event;
use alacritty_terminal::grid::{Dimensions, Row};
use alacritty_terminal::index::{Column, Line};
use alacritty_terminal::term::cell::{Cell, Flags};
use alacritty_terminal::term::{Config, TermMode};
use alacritty_terminal::{Grid, Term};
use std::cell::RefCell;
use std::cmp::min;
use std::rc::Rc;

/// Size of the scrollback, in lines. There needs to be enough space
/// to keep scrollback between calls to `write_scrollback`, to not lose data.
pub(super) const SCROLLBACK_SIZE: usize = 100000;

/// Owns the underlying alacritty [Term], scrolline coordinate mapping,
/// scrollback history management, and extra grid damage tracking.
pub(crate) struct Screen {
    inner: Term<EventAccumulator>,
    events: Rc<RefCell<Vec<Event>>>,

    scrollback_enabled: bool,

    /// Scrolline that corresponds to the first terminal line
    ///
    /// This is the scrolline of the first line of grid history, or,
    /// if it is empty, the top of the terminal screen.
    ///
    /// This is incremented by `clear_scrollback_below` and `flush_scrollback`.
    base_scrolline: Scrolline,

    /// Damage made by functions at the Screen level that directly
    /// modify the grid. Such changes don't register as part of
    /// [Term::damage].
    ///
    /// Always call [Screen::damaged_lines] and [Screen::reset_damage]
    /// instead of the [Term] equivalent.
    extra_damage: GridDamage,
}

impl Screen {
    /// Create a new screen with the given dimensions and [Config].
    pub(super) fn new(width: usize, height: usize, config: Config) -> Self {
        let events = Rc::new(RefCell::new(Vec::new()));
        let acc = EventAccumulator::new(&events);
        let dims = VTermDimensions::new(width, height, config.scrolling_history);
        let mut inner = Term::new(config, &dims, acc);

        // See comment on HandlerProxy
        init_grid(inner.grid_mut());

        Self {
            inner,
            events,
            scrollback_enabled: false,
            base_scrolline: Scrolline(0),
            extra_damage: GridDamage::new(),
        }
    }

    /// Update the underlying [Term] config.
    pub(super) fn set_config(&mut self, config: Config) {
        self.inner.set_options(config);
    }

    /// Mutable access to the underlying [Term].
    #[inline]
    pub(super) fn inner_mut(&mut self) -> &mut Term<EventAccumulator> {
        &mut self.inner
    }

    /// Re-initialize template cursor flags on the current grid (after a reset).
    pub(super) fn init_cursor_flags(&mut self) {
        init_grid(self.inner.grid_mut());
    }

    /// Return whether scrollback history is currently enabled.
    #[inline]
    pub(super) fn scrollback_enabled(&self) -> bool {
        self.scrollback_enabled
    }

    /// Current terminal mode.
    #[inline]
    pub(crate) fn mode(&self) -> &TermMode {
        self.inner.mode()
    }

    /// Read-only access to the terminal grid.
    ///
    /// In alt_screen mode this is the alt screen. To access the main
    /// screen, use [Screen::main_grid].
    #[inline]
    pub(crate) fn grid(&self) -> &Grid<Cell> {
        self.inner.grid()
    }

    /// Read-only access to the main terminal grid.
    #[inline]
    pub(crate) fn main_grid(&self) -> &Grid<Cell> {
        self.inner.main_grid()
    }

    /// Return a modifiable reference to the current terminal grid.
    #[inline]
    pub(crate) fn grid_mut(&mut self) -> &mut Grid<Cell> {
        self.inner.grid_mut()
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

    /// Scrolline that corresponds to the first line in the terminal.
    ///
    /// This is the scrolline at which stored history starts, then
    /// screen data. If you need the scrolline at which the screen
    /// data starts, call [Screen::scrolline_at_screen_top] instead.
    pub(crate) fn base_scrolline(&self) -> Scrolline {
        self.base_scrolline
    }

    /// Scrolline at the top of the main screen, `Line(0)`, taking
    /// history into account.
    pub(super) fn main_screen_top(&self) -> Scrolline {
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

    /// Scrolline that corresponds to the line the cursor is on on the main screen.
    ///
    /// Note that this refers to a scrolline on the main screen, even
    /// when the current buffer is the alt buffer, so the scrolline might not be shown at the time
    /// this is called.
    pub(crate) fn scrolline_at_cursor(&self) -> Scrolline {
        let grid = self.main_grid();
        let cursor = grid.cursor.point;

        self.base_scrolline + grid.count_scrollines(grid.topmost_line(), cursor.line)
    }

    /// Scrolline and column that correspond to the point the cursor is on, on the main screen.
    ///
    /// The returned column starts at the beginning of the returned scrolline. If the cursor is currently
    /// on a wrapped line, the total column value may be larger than the screen width.
    ///
    /// Note that this refers to a position on the main screen, even
    /// when the current buffer is the alt buffer.
    pub(crate) fn cursor_scrollpoint(&self) -> ScrollPoint {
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

        ScrollPoint::new(scrolline, column)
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

    /// Clear scrolline range `[limit..]` from scrollback.
    pub(super) fn clear_scrollback_below(&mut self, limit: Scrolline) {
        assert!(!self.mode().intersects(TermMode::ALT_SCREEN));

        let terminal_start = Line(0);
        let limit_line = if limit <= self.base_scrolline() {
            self.main_grid().topmost_line()
        } else {
            self.terminal_line_for_scrolline(limit)
                .unwrap_or(terminal_start)
        };
        self.erase_scrollback_range(min(limit_line, terminal_start), terminal_start);
    }

    /// Remove everything but the beginning of the first scrolline
    /// from scrollback in the main grid.
    pub(super) fn flush_scrollback(&mut self) {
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
    pub(super) fn take_history(&mut self) -> Vec<Row<Cell>> {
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
    pub(super) fn restore_history(&mut self, rows: Vec<Row<Cell>>) {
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
    ) -> impl Iterator<Item = (ScrollPoint, Line, &Row<Cell>)> {
        assert!(start <= end, "Invalid scrolline range {start} > {end}");
        assert!(
            start >= self.base_scrolline,
            "Invalid scrolline {start}, before base."
        );

        self.scrolline_iter()
            .skip_while(move |(p, _, _)| p.line < start)
            .take_while(move |(p, _, _)| p.line < end)
    }

    /// Iterate over all rows of scrollback and the screen by scrolline.
    pub(crate) fn scrolline_iter(&self) -> impl Iterator<Item = (ScrollPoint, Line, &Row<Cell>)> {
        let mut cur_line = self.base_scrolline();
        let mut cur_col = 0;
        self.main_grid().iter().map(move |(l, r)| {
            let p = ScrollPoint::new(cur_line, Column(cur_col));
            if r.is_wrapped() {
                cur_col += r.len();
            } else {
                cur_line += 1;
                cur_col = 0;
            }

            (p, l, r)
        })
    }

    /// Return events accumulated while processing data.
    pub(super) fn collect_accumulated_events(&mut self) -> Vec<Event> {
        let mut events = self.events.borrow_mut();

        std::mem::take(&mut events)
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

    /// Cleanup after a shell's PROMPT-SP hack.
    ///
    /// This change marks the spaces issued by the hack as blank, so as not to
    /// confuse the display.
    pub(super) fn cleanup_prompt_sp(&mut self) {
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

    /// Return the set of lines to refresh, `None` to refresh the whole screen.
    ///
    /// If there are no changes, return an empty vector.
    ///
    /// This returns the terminal lines modified since last call to [Screen::reset_damage].
    pub(crate) fn damaged_lines(&mut self) -> Option<Vec<Line>> {
        self.extra_damage.damaged_lines(self.inner.damage())
    }

    /// Reset damage, so the next call to [Screen::damaged_lines]
    /// returns an empty vector.
    pub(crate) fn reset_damage(&mut self) {
        self.extra_damage.reset();
        self.inner.reset_damage();
    }

    pub(super) fn add_damage(&mut self, line: Line) {
        self.extra_damage.add(line);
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

/// Set flags on a newly-created or reset grid.
fn init_grid(grid: &mut alacritty_terminal::Grid<Cell>) {
    grid.cursor.template.flags |= Flags::DIM;
}

/// Simple dimensions for [Screen].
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::testing::row_to_string;
    use crate::vterm::testing::Fixture;
    use crate::vterm::{VTerm, VTermOptions};
    use alacritty_terminal::vte::ansi::{self, Handler};

    #[test]
    fn scrollback_empty() {
        let mut fixture = Fixture::setup(10, 3);
        let screen = fixture.vterm.screen_mut();

        screen.enable_scrollback();

        assert_eq!(0, screen.grid().history_size());
    }

    #[test]
    fn disabled_scrollback() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.vterm.screen_mut().disable_scrollback();

        // fill and scroll terminal
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        // scrollback remains empty
        let screen = fixture.vterm.screen();
        assert_eq!(0, screen.grid().history_size());
    }

    #[test]
    fn scrollback_from_grid() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        // fill and scroll terminal
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        // the first three lines are no included into history
        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            fixture.scrollback_rows()
        );
    }

    #[test]
    fn erase_scrollback_range_empty() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        // Empty range on empty scrollback
        fixture
            .vterm
            .screen_mut()
            .erase_scrollback_range(Line(0), Line(0));
        assert_eq!(0, fixture.vterm.screen().grid().history_size());
        assert_eq!(Scrolline(0), fixture.vterm.screen().base_scrolline());

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let screen = fixture.vterm.screen_mut();
        screen.erase_scrollback_range(Line(-5), Line(-5));
        screen.erase_scrollback_range(Line(-2), Line(-2));
        screen.erase_scrollback_range(Line(0), Line(0));

        assert_eq!(5, screen.grid().history_size());
        assert_eq!(Scrolline(0), screen.base_scrolline());
        assert_eq!(
            vec!["line 1", "line 2", "line 3", "line 4", "line 5"],
            fixture.scrollback_rows()
        );
    }

    #[test]
    fn erase_scrollback_range_all() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let screen = fixture.vterm.screen_mut();
        assert_eq!(5, screen.grid().history_size());
        let topmost = screen.grid().topmost_line();
        screen.erase_scrollback_range(topmost, Line(0));

        assert_eq!(0, screen.grid().history_size());
        assert_eq!(Scrolline(5), screen.base_scrolline());
        assert_eq!(Scrolline(5), screen.scrolline_at_screen_top());
    }

    #[test]
    fn erase_scrollback_range_prefix() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let screen = fixture.vterm.screen_mut();
        screen.erase_scrollback_range(Line(-5), Line(-3));

        assert_eq!(Scrolline(2), screen.base_scrolline());
        assert_eq!(Scrolline(5), screen.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 3", "line 4", "line 5"],
            fixture.scrollback_rows()
        );
        assert_eq!(vec!["line 6", "line 7", ""], fixture.screen_rows());
    }

    #[test]
    fn erase_scrollback_range_middle() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let screen = fixture.vterm.screen_mut();
        screen.erase_scrollback_range(Line(-4), Line(-2));

        assert_eq!(Scrolline(0), screen.base_scrolline());
        assert_eq!(Scrolline(3), screen.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 4", "line 5"],
            fixture.scrollback_rows()
        );
        assert_eq!(vec!["line 6", "line 7", ""], fixture.screen_rows());
    }

    #[test]
    fn erase_scrollback_range_suffix() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let screen = fixture.vterm.screen_mut();
        screen.erase_scrollback_range(Line(-2), Line(0));

        assert_eq!(Scrolline(0), screen.base_scrolline());
        assert_eq!(Scrolline(3), screen.scrolline_at_screen_top());
        assert_eq!(
            vec!["line 1", "line 2", "line 3"],
            fixture.scrollback_rows()
        );
        assert_eq!(vec!["line 6", "line 7", ""], fixture.screen_rows());
    }

    #[test]
    fn erase_scrollback_range_with_wrapped_lines() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        // "1234567890" (wrapped), "12345" (not wrapped), "line 2" (not wrapped) in grid history
        fixture.process_bytes(b"123456789012345\r\nline 2\r\nline 3\r\nline 4\r\nline 5");
        let screen = fixture.vterm.screen_mut();
        assert_eq!(3, screen.grid().history_size());
        assert_eq!(Scrolline(0), screen.base_scrolline());
        assert_eq!(Scrolline(2), screen.scrolline_at_screen_top());

        // Erase only the wrapped part "1234567890" at Line(-3)
        screen.erase_scrollback_range(Line(-3), Line(-2));
        assert_eq!(Scrolline(0), screen.base_scrolline());
        assert_eq!(Scrolline(2), screen.scrolline_at_screen_top());
        assert_eq!(vec!["12345", "line 2"], fixture.scrollback_rows());

        // Erase "line 2" at Line(-1) (non-wrapped)
        let screen = fixture.vterm.screen_mut();
        screen.erase_scrollback_range(Line(-1), Line(0));
        assert_eq!(Scrolline(0), screen.base_scrolline());
        assert_eq!(Scrolline(1), screen.scrolline_at_screen_top());
        assert_eq!(vec!["12345"], fixture.scrollback_rows());
    }

    #[test]
    fn erase_scrollback_range_preserves_grid_reflow() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        // History: "line 1" (Line(-3)), "line 2" (Line(-2)), "1234567890" (wrapped, Line(-1))
        // Screen: "12345" (Line(0)), "line 3" (Line(1)), "line 4" (Line(2))
        fixture.process_bytes(b"line 1\r\nline 2\r\n123456789012345\r\nline 3\r\nline 4");
        assert_eq!(3, fixture.vterm.screen().grid().history_size());

        // Erase middle row "line 2" at Line(-2)
        fixture
            .vterm
            .screen_mut()
            .erase_scrollback_range(Line(-2), Line(-1));
        assert_eq!(vec!["line 1", "1234567890"], fixture.scrollback_rows());

        // Resizing wider should still reflow the wrapped line from grid history
        fixture.vterm.screen_mut().resize(20, 3);
        assert_eq!(
            "123456789012345",
            row_to_string(&fixture.vterm.screen().grid()[Line(0)])
        );
    }

    #[test]
    #[should_panic(expected = "Invalid row range")]
    fn erase_scrollback_range_invalid_order() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture
            .vterm
            .screen_mut()
            .erase_scrollback_range(Line(-1), Line(-2));
    }

    #[test]
    #[should_panic(expected = "Invalid range start")]
    fn erase_scrollback_range_start_too_low() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture
            .vterm
            .screen_mut()
            .erase_scrollback_range(Line(-10), Line(0));
    }

    #[test]
    #[should_panic(expected = "Invalid range end")]
    fn erase_scrollback_range_end_positive() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\n");
        fixture
            .vterm
            .screen_mut()
            .erase_scrollback_range(Line(-1), Line(1));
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
        vterm.screen.clear_scrollback_below(Scrolline(1));
        assert_eq!(0, vterm.screen().grid().history_size());
        assert_eq!(Scrolline(5), vterm.screen().base_scrolline());
        assert_eq!(Scrolline(5), vterm.screen().scrolline_at_screen_top());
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
        vterm.screen.clear_scrollback_below(Scrolline(1));
        assert_eq!(Scrolline(1), vterm.screen().scrolline_at_screen_top());
        assert_eq!(vec!["line 1"], fixture.scrollback_rows());
    }

    #[test]
    fn test_update_history_shrinks_oldest() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        assert_eq!(
            "line 1",
            row_to_string(&fixture.vterm.screen().grid()[Line(-3)])
        );
        assert_eq!(
            "line 2",
            row_to_string(&fixture.vterm.screen().grid()[Line(-2)])
        );
        assert_eq!(
            "line 3",
            row_to_string(&fixture.vterm.screen().grid()[Line(-1)])
        );

        fixture
            .vterm
            .screen_mut()
            .inner
            .grid_mut()
            .update_history(1);
        fixture
            .vterm
            .screen_mut()
            .inner
            .grid_mut()
            .update_history(SCROLLBACK_SIZE);

        assert_eq!(
            "line 3",
            row_to_string(&fixture.vterm.screen().grid()[Line(-1)])
        );
    }

    #[test]
    fn test_reflow_wrapped_in_history_on_resize() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"123456789012345\r\nline 2\r\nline 3");
        assert_eq!(
            "1234567890",
            row_to_string(&fixture.vterm.screen().grid()[Line(-1)])
        );

        fixture.vterm.screen_mut().resize(20, 3);
        assert_eq!(0, fixture.vterm.screen().grid().history_size());
        assert_eq!(
            "123456789012345",
            row_to_string(&fixture.vterm.screen().grid()[Line(0)])
        );
        assert_eq!(
            "line 2",
            row_to_string(&fixture.vterm.screen().grid()[Line(1)])
        );
        assert_eq!(
            "line 3",
            row_to_string(&fixture.vterm.screen().grid()[Line(2)])
        );
    }

    #[test]
    fn screen_top_scrolline_empty() {
        let vterm = VTerm::new(10, 3, VTermOptions::default());
        assert_eq!(Scrolline(0), vterm.screen().scrolline_at_screen_top());
    }

    #[test]
    fn screen_top_scrolline_with_history() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        // 3 scrollines/5 terminal lines
        fixture.process_bytes(b"line 1 is long\r\nline 2\r\nline 3 is long\r\n");
        // writing 3 terminal lines puts everything above into history
        fixture.process_bytes(b"line 4\r\nline 5\r\n");
        assert_eq!(
            Scrolline(3),
            fixture.vterm.screen().scrolline_at_screen_top()
        );
        assert_eq!(5, fixture.vterm.screen().grid().history_size());

        // 2 more scrollines scroll into history
        fixture.process_bytes(b"line 6 is long\r\nline 7");
        let screen = fixture.vterm.screen();
        assert_eq!(Scrolline(5), screen.scrolline_at_screen_top());
        assert_eq!(7, screen.grid().history_size());
    }

    #[test]
    fn screen_top_scrolline_after_clear_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        assert_eq!(
            Scrolline(3),
            fixture.vterm.screen().scrolline_at_screen_top()
        );

        fixture
            .vterm
            .screen_mut()
            .clear_scrollback_below(Scrolline(0));
        assert_eq!(Scrolline(3), fixture.vterm.screen().base_scrolline());
        assert_eq!(
            Scrolline(3),
            fixture.vterm.screen().scrolline_at_screen_top()
        );

        fixture.process_bytes(b"line 6\r\nline 7\r\n");
        assert_eq!(
            Scrolline(5),
            fixture.vterm.screen().scrolline_at_screen_top()
        );
    }

    #[test]
    fn scrolline_at_cursor_empty() {
        let vterm = VTerm::new(10, 3, VTermOptions::default());
        assert_eq!(Scrolline(0), vterm.screen().scrolline_at_cursor());
        assert_eq!(
            ScrollPoint::new(Scrolline(0), Column(0)),
            vterm.screen().cursor_scrollpoint()
        );
    }

    #[test]
    fn scrolline_at_cursor_with_wrapped_lines() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.process_bytes(b"line 1\r\n12345");
        assert_eq!(Scrolline(1), fixture.vterm.screen().scrolline_at_cursor());
        assert_eq!(
            ScrollPoint::new(Scrolline(1), Column(5)),
            fixture.vterm.screen().cursor_scrollpoint()
        );

        // Wrap onto the next line
        fixture.process_bytes(b"67890abc");
        assert_eq!(Scrolline(1), fixture.vterm.screen().scrolline_at_cursor());
        assert_eq!(
            ScrollPoint::new(Scrolline(1), Column(13)),
            fixture.vterm.screen().cursor_scrollpoint()
        );
    }

    #[test]
    fn scrolline_position_at_cursor_wrapped_into_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"a\r\nb\r\n12345678901234567890abc");
        assert_eq!(Scrolline(2), fixture.vterm.screen().scrolline_at_cursor());
        assert_eq!(
            ScrollPoint::new(Scrolline(2), Column(23)),
            fixture.vterm.screen().cursor_scrollpoint()
        );
    }

    #[test]
    fn scrolline_at_cursor_in_alt_screen() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.process_bytes(b"line 1\r\n1234567890abc");
        assert_eq!(Scrolline(1), fixture.vterm.screen().scrolline_at_cursor());
        assert_eq!(
            ScrollPoint::new(Scrolline(1), Column(13)),
            fixture.vterm.screen().cursor_scrollpoint()
        );

        // Switch to alt screen and move cursor there
        fixture.process_bytes(b"\x1b[?1049h\x1b[1;1Halt");
        assert!(fixture.vterm.screen().mode().contains(TermMode::ALT_SCREEN));

        // Should still report the main screen cursor position and preserve ALT_SCREEN
        assert_eq!(Scrolline(1), fixture.vterm.screen().scrolline_at_cursor());
        assert_eq!(
            ScrollPoint::new(Scrolline(1), Column(13)),
            fixture.vterm.screen().cursor_scrollpoint()
        );
        assert!(fixture.vterm.screen().mode().contains(TermMode::ALT_SCREEN));

        // Switch back to main screen
        fixture.process_bytes(b"\x1b[?1049l");
        assert!(!fixture.vterm.screen().mode().contains(TermMode::ALT_SCREEN));
        assert_eq!(Scrolline(1), fixture.vterm.screen().scrolline_at_cursor());
        assert_eq!(
            ScrollPoint::new(Scrolline(1), Column(13)),
            fixture.vterm.screen().cursor_scrollpoint()
        );
    }

    #[test]
    fn terminal_line_for_scrolline_screen() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.process_bytes(b"line 1\r\nline 2\r\n");

        let screen = fixture.vterm.screen();
        assert_eq!(
            Some(Line(0)),
            screen.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(1)),
            screen.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(2)),
            screen.terminal_line_for_scrolline(Scrolline(2))
        );

        // We're past the end of the screen
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(3)));
    }

    #[test]
    fn terminal_line_for_scrolline_within_history() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let screen = fixture.vterm.screen();
        assert_eq!(Scrolline(3), screen.scrolline_at_screen_top());
        assert_eq!(
            Some(Line(-3)),
            screen.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(-2)),
            screen.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(-1)),
            screen.terminal_line_for_scrolline(Scrolline(2))
        );
        assert_eq!(
            Some(Line(0)),
            screen.terminal_line_for_scrolline(Scrolline(3))
        );
        assert_eq!(
            Some(Line(1)),
            screen.terminal_line_for_scrolline(Scrolline(4))
        );
        assert_eq!(
            Some(Line(2)),
            screen.terminal_line_for_scrolline(Scrolline(5))
        );
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(6)));
    }

    #[test]
    fn terminal_line_for_scrolline_out_of_bounds() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        let screen = fixture.vterm.screen_mut();
        screen.clear_scrollback_below(Scrolline(0));

        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(0)));
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(1)));
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(2)));
        assert_eq!(
            Some(Line(0)),
            screen.terminal_line_for_scrolline(Scrolline(3))
        );
    }

    #[test]
    fn terminal_line_for_scrolline_in_alt_screen() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.process_bytes(b"\x1b[?1049halt 1\r\nalt 2\r\n");

        let screen = fixture.vterm.screen();
        assert!(screen.mode().contains(TermMode::ALT_SCREEN));
        assert_eq!(
            Some(Line(0)),
            screen.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(1)),
            screen.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(2)),
            screen.terminal_line_for_scrolline(Scrolline(2))
        );
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(3)));
        assert!(screen.mode().contains(TermMode::ALT_SCREEN));
    }

    #[test]
    fn terminal_line_for_scrolline_in_alt_screen_with_history() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.process_bytes(b"\x1b[?1049halt 1\r\nalt 2");

        let screen = fixture.vterm.screen();
        assert!(screen.mode().contains(TermMode::ALT_SCREEN));
        assert_eq!(Scrolline(5), screen.scrolline_at_screen_top());

        // Main screen history and lines above cursor are not mapped while in alt screen.
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(0)));
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(1)));
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(2)));
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(3)));
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(4)));

        // Alt screen lines start at scrolline_at_screen_top().
        assert_eq!(
            Some(Line(0)),
            screen.terminal_line_for_scrolline(Scrolline(5))
        );
        assert_eq!(
            Some(Line(1)),
            screen.terminal_line_for_scrolline(Scrolline(6))
        );
        assert_eq!(
            Some(Line(2)),
            screen.terminal_line_for_scrolline(Scrolline(7))
        );
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(8)));
        assert!(screen.mode().contains(TermMode::ALT_SCREEN));
    }

    #[test]
    fn terminal_line_for_scrolline_in_alt_screen_with_wrapped_lines() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 4);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture.process_bytes(b"\x1b[?1049h\x1b[HA long line....\r\nalt 2");

        let screen = fixture.vterm.screen();
        assert!(screen.mode().contains(TermMode::ALT_SCREEN));
        assert_eq!(Scrolline(5), screen.scrolline_at_screen_top());

        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(4)));
        assert_eq!(
            Some(Line(0)),
            screen.terminal_line_for_scrolline(Scrolline(5))
        );
        assert_eq!(
            Some(Line(2)),
            screen.terminal_line_for_scrolline(Scrolline(6))
        );
        assert_eq!(
            Some(Line(3)),
            screen.terminal_line_for_scrolline(Scrolline(7))
        );
        assert_eq!(None, screen.terminal_line_for_scrolline(Scrolline(8)));
    }

    #[test]
    fn scrolline_with_wrapped_lines() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 4);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"A long line....\r\nline 2\r\n");

        let screen = fixture.vterm.screen_mut();
        assert_eq!(Scrolline(0), screen.scrolline_at_screen_top());
        assert_eq!(
            Some(Line(0)),
            screen.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(2)),
            screen.terminal_line_for_scrolline(Scrolline(1))
        );

        // Put screen content into scrollback, make sure it still works.
        screen.inner.clear_screen(ansi::ClearMode::All);
        assert_eq!(Scrolline(2), screen.scrolline_at_screen_top());
        assert_eq!(
            Some(Line(-3)),
            screen.terminal_line_for_scrolline(Scrolline(0))
        );
        assert_eq!(
            Some(Line(-1)),
            screen.terminal_line_for_scrolline(Scrolline(1))
        );
        assert_eq!(
            Some(Line(0)),
            screen.terminal_line_for_scrolline(Scrolline(2))
        );
    }

    #[test]
    fn scrolline_range() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(
            b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\nline 6\r\nline 7\r\n",
        );

        let screen = fixture.vterm.screen();
        assert_eq!(
            vec![
                (
                    ScrollPoint::bol(Scrolline(3)),
                    Line(-2),
                    "line 4".to_string()
                ),
                (
                    ScrollPoint::bol(Scrolline(4)),
                    Line(-1),
                    "line 5".to_string()
                ),
                (
                    ScrollPoint::bol(Scrolline(5)),
                    Line(0),
                    "line 6".to_string()
                ),
                (
                    ScrollPoint::bol(Scrolline(6)),
                    Line(1),
                    "line 7".to_string()
                ),
            ],
            screen
                .scrolline_range(Scrolline(3), Scrolline(7))
                .map(|(p, l, r)| (p, l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn scrolline_range_with_wrapped_lines() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 4);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"A long line....\r\nline 2\r\n");

        let screen = fixture.vterm.screen();
        assert_eq!(
            vec![
                (
                    ScrollPoint::bol(Scrolline(0)),
                    Line(0),
                    "A long lin".to_string()
                ),
                (
                    ScrollPoint::new(Scrolline(0), Column(10)),
                    Line(1),
                    "e....".to_string()
                ),
            ],
            screen
                .scrolline_range(Scrolline(0), Scrolline(1))
                .map(|(p, l, r)| (p, l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![(
                ScrollPoint::bol(Scrolline(1)),
                Line(2),
                "line 2".to_string()
            )],
            screen
                .scrolline_range(Scrolline(1), Scrolline(2))
                .map(|(p, l, r)| (p, l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
        assert_eq!(
            vec![
                (
                    ScrollPoint::bol(Scrolline(0)),
                    Line(0),
                    "A long lin".to_string()
                ),
                (
                    ScrollPoint::new(Scrolline(0), Column(10)),
                    Line(1),
                    "e....".to_string()
                ),
                (
                    ScrollPoint::bol(Scrolline(1)),
                    Line(2),
                    "line 2".to_string()
                ),
            ],
            screen
                .scrolline_range(Scrolline(0), Scrolline(2))
                .map(|(p, l, r)| (p, l, row_to_string(r)))
                .collect::<Vec<_>>()
        );
    }

    #[test]
    fn scrolline_range_empty() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let screen = fixture.vterm.screen();
        assert_eq!(
            0,
            screen.scrolline_range(Scrolline(1), Scrolline(1)).count()
        );
        assert_eq!(
            0,
            screen.scrolline_range(Scrolline(3), Scrolline(3)).count()
        );
    }

    #[test]
    fn scrolline_range_end_beyond_available() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.process_bytes(b"line 1\r\nline 2\r\n");

        // return available rows up to the end
        let screen = fixture.vterm.screen();
        let rows = screen
            .scrolline_range(Scrolline(0), Scrolline(100))
            .map(|(p, l, r)| (p, l, row_to_string(r)))
            .collect::<Vec<_>>();
        assert_eq!(
            vec![
                (
                    ScrollPoint::bol(Scrolline(0)),
                    Line(0),
                    "line 1".to_string()
                ),
                (
                    ScrollPoint::bol(Scrolline(1)),
                    Line(1),
                    "line 2".to_string()
                ),
                (ScrollPoint::bol(Scrolline(2)), Line(2), "".to_string()),
            ],
            rows
        );
    }

    #[test]
    #[should_panic]
    fn scrolline_range_inverted() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");

        let screen = fixture.vterm.screen();
        screen.scrolline_range(Scrolline(3), Scrolline(1)).count();
    }

    #[test]
    #[should_panic]
    fn scrolline_range_before_base() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();
        fixture.process_bytes(b"line 1\r\nline 2\r\nline 3\r\nline 4\r\nline 5\r\n");
        fixture
            .vterm
            .screen_mut()
            .clear_scrollback_below(Scrolline(0));

        let screen = fixture.vterm.screen();
        assert_eq!(Scrolline(3), screen.base_scrolline());
        screen.scrolline_range(Scrolline(0), Scrolline(4)).count();
    }

    #[test]
    fn detect_dead_spaces_after_insert_newline() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(40, 4);
        // Simulate "$ echo \"hello, " followed by 18 dead spaces
        fixture.process_bytes(b"$ echo \"hello,                   \r\nworld, andthe rest");
        fixture.vterm.screen_mut().damaged_lines();
        fixture.vterm.screen_mut().reset_damage();

        fixture
            .vterm
            .screen_mut()
            .detect_dead_spaces_after_insert("\n", Scrolline(0), 15);

        assert_eq!(
            "$ echo \"hello, ",
            row_to_string(&fixture.vterm.screen().grid()[Line(0)])
        );
        assert_eq!(
            Some(vec![Line(0), Line(1)]),
            fixture.vterm.screen_mut().damaged_lines()
        );
    }

    #[test]
    fn detect_dead_spaces_after_insert_keeps_real_trailing_spaces() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(40, 4);
        // Simulate "world, and" followed by 8 spaces (1 real, 7 dead)
        fixture.process_bytes(b"$ echo \"hello, \r\nworld, and        \r\nthe rest");
        fixture.vterm.screen_mut().damaged_lines();
        fixture.vterm.screen_mut().reset_damage();

        fixture
            .vterm
            .screen_mut()
            .detect_dead_spaces_after_insert(" \n", Scrolline(1), 10);

        assert_eq!(
            "world, and ",
            row_to_string(&fixture.vterm.screen().grid()[Line(1)])
        );
        assert_eq!(
            Some(vec![Line(1), Line(2)]),
            fixture.vterm.screen_mut().damaged_lines()
        );
    }

    #[test]
    fn detect_dead_spaces_after_insert_with_text_before_newline() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(40, 4);
        fixture.process_bytes(b"$ echo foo     \r\nbar");
        fixture.vterm.screen_mut().damaged_lines();
        fixture.vterm.screen_mut().reset_damage();

        fixture
            .vterm
            .screen_mut()
            .detect_dead_spaces_after_insert("foo \nbar", Scrolline(0), 7);

        assert_eq!(
            "$ echo foo ",
            row_to_string(&fixture.vterm.screen().grid()[Line(0)])
        );
        assert_eq!(
            Some(vec![Line(0), Line(1)]),
            fixture.vterm.screen_mut().damaged_lines()
        );
    }

    #[test]
    fn detect_dead_spaces_after_insert_no_newline_is_noop() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(40, 4);
        fixture.process_bytes(b"$ echo \"hello,    \r\nnext");
        fixture.vterm.screen_mut().damaged_lines();
        fixture.vterm.screen_mut().reset_damage();

        fixture
            .vterm
            .screen_mut()
            .detect_dead_spaces_after_insert("   ", Scrolline(0), 15);

        assert_eq!(
            "$ echo \"hello,    ",
            row_to_string(&fixture.vterm.screen().grid()[Line(0)])
        );
        // Only cursor line (Line(1)) is damaged, not Line(0)
        assert_eq!(
            Some(vec![Line(1)]),
            fixture.vterm.screen_mut().damaged_lines()
        );
    }

    #[test]
    fn detect_dead_spaces_after_insert_no_dead_spaces_is_noop() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(40, 4);
        fixture.process_bytes(b"world, and \r\nthe rest");
        fixture.vterm.screen_mut().damaged_lines();
        fixture.vterm.screen_mut().reset_damage();

        fixture
            .vterm
            .screen_mut()
            .detect_dead_spaces_after_insert(" \n", Scrolline(0), 10);

        assert_eq!(
            "world, and ",
            row_to_string(&fixture.vterm.screen().grid()[Line(0)])
        );
        // Only cursor line (Line(1)) is damaged, not Line(0)
        assert_eq!(
            Some(vec![Line(1)]),
            fixture.vterm.screen_mut().damaged_lines()
        );
    }

    #[test]
    fn detect_dead_spaces_after_insert_wide_chars() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(40, 4);
        // "e\u{030A}a\u{0300} \u{5BDB}\u{5BDB} " (5 cells, 7 chars: 'e'+'\u{030A}', 'a'+'\u{0300}', ' ', '寬', '寬', ' ') + 4 dead spaces
        fixture.process_bytes("e\u{030A}a\u{0300} \u{5BDB}\u{5BDB}     \r\nnext".as_bytes());
        fixture.vterm.screen_mut().damaged_lines();
        fixture.vterm.screen_mut().reset_damage();

        // Insert " \n" at char offset 7 (after the second '寬', which is at char offset 6:
        // 'e'(0)+'\u{030A}'(1), 'a'(2)+'\u{0300}'(3), ' '(4), '寬'(5), '寬'(6))
        fixture
            .vterm
            .screen_mut()
            .detect_dead_spaces_after_insert(" \n", Scrolline(0), 7);

        assert_eq!(
            "e\u{030A}a\u{0300} \u{5BDB}\u{5BDB} ",
            row_to_string(&fixture.vterm.screen().grid()[Line(0)])
        );
        assert_eq!(
            Some(vec![Line(0), Line(1)]),
            fixture.vterm.screen_mut().damaged_lines()
        );

        // Also verify wide character at the end of line is not treated as a space via its wide spacer
        fixture.vterm.screen_mut().reset_damage();
        fixture
            .vterm
            .screen_mut()
            .detect_dead_spaces_after_insert("\n", Scrolline(0), 5);
        assert_eq!(
            "e\u{030A}a\u{0300} \u{5BDB}\u{5BDB}",
            row_to_string(&fixture.vterm.screen().grid()[Line(0)])
        );
    }

    #[test]
    fn screen_is_empty_initial_and_whitespace() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 4);

        assert!(fixture.vterm.screen().screen_is_empty());

        fixture.process_bytes(b"   \t\r\n  \t \r\n\t");
        assert!(fixture.vterm.screen().screen_is_empty());
    }

    #[test]
    fn screen_is_empty_with_content_and_clear() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 4);

        fixture.process_bytes(b"\r\n\r\n   x");
        assert!(!fixture.vterm.screen().screen_is_empty());

        // Clear screen
        fixture.process_bytes(b"\x1b[2J");
        assert!(fixture.vterm.screen().screen_is_empty());
    }

    #[test]
    fn screen_is_empty_ignores_scrollback() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 3);
        fixture.vterm.screen_mut().enable_scrollback();

        fixture.process_bytes(b"line 0\r\nline 1\r\nline 2");
        assert!(!fixture.vterm.screen().screen_is_empty());

        // Push all content into scrollback, leaving the screen empty
        fixture.process_bytes(b"\r\n\r\n\r\n");
        assert!(fixture.vterm.screen().grid().history_size() >= 3);
        assert!(fixture.vterm.screen().screen_is_empty());
    }

    #[test]
    fn screen_is_empty_alt_screen() {
        let mut fixture = Fixture::setup(10, 3);
        fixture.vterm.screen_mut().resize(10, 4);

        fixture.process_bytes(b"main screen");
        assert!(!fixture.vterm.screen().screen_is_empty());

        // Entering alt screen starts with an empty screen
        fixture.process_bytes(b"\x1b[?1049h");
        assert!(fixture.vterm.screen().screen_is_empty());

        fixture.process_bytes(b"alt");
        assert!(!fixture.vterm.screen().screen_is_empty());

        // Leaving alt screen restores non-empty main screen
        fixture.process_bytes(b"\x1b[?1049l");
        assert!(!fixture.vterm.screen().screen_is_empty());
    }
}
