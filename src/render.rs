mod properties;

use crate::gridext::{CellExt, RowExt};
use crate::render::properties::{PropertyTracker, ToggleProperty};
use crate::span::{Span, SpanTree};
use crate::types::{ScrollPoint, Scrolline};
use crate::vterm::prompt::Prompt;
use crate::vterm::{Screen, VTerm};
use crate::{gridext::GridExt, types::BufferPos};
use alacritty_terminal::Grid;
use alacritty_terminal::grid::{Dimensions, Row};
use alacritty_terminal::index::{Column, Line, Point};
use alacritty_terminal::term::TermMode;
use alacritty_terminal::term::cell::Cell;
use emacs::{Env, IntoLisp, Result, Transfer, Value};
use std::cell::OnceCell;
use std::cmp::max;
use std::collections::BTreeSet;
use std::iter;
use std::rc::Rc;

emacs::use_functions! {
    put_text_property
    get_text_property
    delete_region
    goto_char
    insert
    set_marker
}

emacs::use_symbols! {
    mistty_render_tag_sym
}

/// Write scrollback lines to the current buffer.
fn write_scrollback<'a>(
    env: &Env,
    screen: &'a Screen,
    iter: impl Iterator<Item = (RenderContext<'a>, Line, &'a Row<Cell>)>,
) -> Result<usize> {
    let origin = BufferPos::point(env)?;
    let mut tracker = PropertyTracker::new(origin, ToggleProperty::ON_SCROLLBACK);
    let mut as_string = String::with_capacity(
        screen.main_grid().history_size() * (screen.main_grid().last_column().0 * 2 + 1),
    );
    let mut pos = origin;
    let mut scrollines = 0;
    for (ctx, line, row) in iter {
        if let Some(right_col) = last_written_cell(row) {
            let end_col = right_col + 1;
            detect_prompt_spans(&ctx, &mut tracker, line, row, end_col);
            for (col, cell) in row.iter_to(end_col) {
                tracker.report_cell(cell, Point::new(line, col), pos);
                pos += cell.append_content(&mut as_string);
            }
            tracker.report_line_end(None, Point::new(line, end_col), pos);
        }
        if !row.is_wrapped() {
            as_string.push('\n');
            pos += 1;
            scrollines += 1;
        }
    }
    if pos == origin {
        return Ok(0);
    }
    env.call(insert, (as_string,))?;
    properties::set_text_properties(env, tracker.build(), pos)?;

    Ok(scrollines)
}

/// Render the state of the terminal in a way Emacs understands.
pub(crate) fn render<'a>(
    env: &'a Env,
    vterm: &mut VTerm,
    render_index: &mut RenderIndex,
    cursor_marker: Value,
    skip_above: Scrolline,
) -> Result<Value<'a>> {
    let damage = vterm.screen_mut().damaged_lines();
    let screen = vterm.screen();

    let mut iter = with_render_context(
        screen
            .scrolline_iter()
            .skip_while(|(p, _, _)| p.line < skip_above),
        vterm.prompts().iter(),
    )
    .peekable();
    let screen_top = screen.scrolline_at_screen_top();
    if skip_above < screen_top {
        write_scrollback(
            env,
            screen,
            iter::from_fn(|| iter.next_if(|(r, _, _)| r.sp.line < screen_top)),
        )?;
    }

    let top;
    let mut render;
    if screen.mode().contains(TermMode::ALT_SCREEN) {
        drop(iter); // ignore skip_above to render fullscreen terminal

        render = Render::init(env, screen, render_index)?;
        render.render_screen(damage)?;

        top = screen_top;
    } else {
        render = Render::init(env, screen, render_index)?;
        render.render(iter, damage)?;

        top = max(screen_top, skip_above);
    };
    let start = render.start;
    render.move_cursor_marker(cursor_marker)?;

    vterm.screen_mut().reset_damage();

    env.cons(start, top)
}

/// Currently active render operation.
struct Render<'a> {
    env: &'a Env,
    screen: &'a Screen,
    render_index: &'a mut RenderIndex,

    /// Position of the point at the time the render operation
    /// started. This remains valid for the whole operation as no
    /// changes are made before this point.
    start: BufferPos,

    /// Cursor position that was captured while rendering.
    cursor_pos: Option<BufferPos>,
}

impl<'a> Render<'a> {
    fn init(env: &'a Env, screen: &'a Screen, render_index: &'a mut RenderIndex) -> Result<Self> {
        let start = BufferPos::point(env)?;
        Ok(Self {
            env,
            screen,
            render_index,
            start,
            cursor_pos: None,
        })
    }

    /// Render the screen, skipping blank lines at the end (prompt mode).
    fn render(
        &mut self,
        iter: impl Iterator<Item = (RenderContext<'a>, Line, &'a Row<Cell>)>,
        damage: Option<Vec<Line>>,
    ) -> Result<()> {
        let last_written = last_written_line(self.screen.grid()).unwrap_or(Line(0));

        self.render_internal(
            iter.map(|(ctx, l, row)| (Some(ctx), l, row)),
            last_written,
            damage,
        )
    }

    /// Render the whole screen (fullscreen mode).
    fn render_screen(&mut self, damage: Option<Vec<Line>>) -> Result<()> {
        let grid = self.screen.grid();
        let last_line = grid.bottommost_line();

        self.render_internal(
            grid.ranged_iter(Line(0), last_line + 1)
                .map(|(l, row)| (None, l, row)),
            last_line,
            damage,
        )
    }

    /// Move the given marker to the cursor position.
    ///
    /// This should be called at the end, after all rendering is done,
    /// so that there is an opportunity to store the cursor position.
    fn move_cursor_marker(&mut self, cursor_marker: Value) -> Result<()> {
        if let Some(cursor_pos) = &self.cursor_pos {
            self.env.call(set_marker, (cursor_marker, *cursor_pos))?;
        } else {
            // This might happen, with skip_above > screen-top, but it is suspicious.
            super::mistty_log(self.env, "NO CURSOR POSITION");
        }

        Ok(())
    }

    fn render_internal(
        &mut self,
        iter: impl Iterator<Item = (Option<RenderContext<'a>>, Line, &'a Row<Cell>)>,
        last_line_to_render: Line,
        damage: Option<Vec<Line>>,
    ) -> Result<()> {
        let env = self.env;
        let mut iter = iter.peekable();
        let first_line_to_render = iter
            .peek()
            .map(|(_, l, _)| *l)
            .unwrap_or(self.screen.grid().bottommost_line() + 1);
        // Since we always want to render the line the cursor is
        // on we might need to render lines past
        // last_line_to_render.
        let cursor_line = self.screen.grid().cursor.point.line;
        let actual_last_line = max(last_line_to_render, cursor_line);

        if let Some(damage) = damage
            && self.check_tag(
                env,
                RenderTag::new(*self.render_index, first_line_to_render),
            )?
        {
            let damage = damage
                .into_iter()
                .filter(|l| *l >= first_line_to_render && *l <= last_line_to_render)
                .chain(
                    // Render lines past last_written, as necessary to
                    // render the cursor line.
                    (max(first_line_to_render.0, last_line_to_render.0 + 1)..=cursor_line.0)
                        .map(Line),
                )
                .collect::<BTreeSet<Line>>();

            let mut line_at_point = first_line_to_render;
            for (ctx, line, row) in iter {
                if !damage.contains(&line) {
                    continue;
                }
                let line_pos = BufferPos::bol(env, line - line_at_point)?;
                env.call(goto_char, (line_pos,))?;
                let next_line_pos = BufferPos::bol(env, Line(1))?;
                env.call(delete_region, (line_pos, next_line_pos))?;
                self.render_lines(iter::once((ctx, line, row)))?;
                line_at_point = line + 1;
            }

            // Trim now unneeded blank lines possibly written in
            // previous operations, to render the cursor line.
            if actual_last_line < self.screen.grid().bottommost_line() {
                env.call(
                    delete_region,
                    (
                        BufferPos::bol(
                            env,
                            max(first_line_to_render, actual_last_line + 1) - line_at_point,
                        )?,
                        BufferPos::point_max(env)?,
                    ),
                )?;
            }
        } else {
            env.call(delete_region, (self.start, BufferPos::point_max(env)?))?;
            if first_line_to_render <= actual_last_line {
                self.render_lines(iter.take_while(|(_, l, _)| *l <= actual_last_line))?;
            }
        }
        self.render_index.increment();
        let index = *self.render_index;
        self.write_tag(env, RenderTag::new(index, first_line_to_render))?;

        Ok(())
    }

    /// Check the tag written by the previous operation.
    ///
    /// If the tag matches, we'll trust damage information and only
    /// render the modified lines.
    fn check_tag(&mut self, env: &Env, expected: RenderTag) -> Result<bool> {
        let found: Option<&RenderTag> = env
            .call(get_text_property, (self.start, mistty_render_tag_sym))?
            .into_rust()?;
        Ok(found.is_some_and(|v| expected.matches(v)))
    }

    /// Write a tag at the beginning of the rendered region to be used
    /// by the next operation.
    fn write_tag(&mut self, env: &Env, tag: RenderTag) -> Result<()> {
        if BufferPos::point_max(env)? > self.start {
            env.call(
                put_text_property,
                (self.start, self.start + 1, mistty_render_tag_sym, tag),
            )?;
        }
        Ok(())
    }

    /// Render the display or a subset of the display.
    ///
    /// Write lines returned by the iterator including the newlines to
    /// the current buffer at the current position.
    ///
    /// If the lines contain `cursor_pos` the function sets the cursor position, as a buffer
    /// position, otherwise it leaves it alone.
    pub(crate) fn render_lines(
        &mut self,
        iter: impl Iterator<Item = (Option<RenderContext<'a>>, Line, &'a Row<Cell>)>,
    ) -> Result<()> {
        let env = self.env;
        let grid = self.screen.grid();
        let cursor_point = grid.cursor.point;
        let origin = BufferPos::point(env)?;
        let mut tracker = PropertyTracker::new(origin, ToggleProperty::ON_TERMINAL);
        let mut as_string = String::new();
        // TODO: estimate string size to avoid reallocation? use something else than a string?
        let mut pos = origin;
        for (ctx, line, row) in iter {
            let last_written = last_written_cell(row).map(|c| c + 1);
            let end_col = if line == cursor_point.line
                && last_written.is_none_or(|v| v < cursor_point.column)
            {
                cursor_point.column
            } else {
                last_written.unwrap_or(Column(0))
            };
            if let Some(ctx) = &ctx {
                detect_prompt_spans(&ctx, &mut tracker, line, row, end_col);
            }

            let mut wide_chars = 0;
            for (col, cell) in row.iter_to(end_col) {
                let cell_pos = pos;
                let point = Point::new(line, col);
                tracker.report_cell(cell, point, cell_pos);

                if cell.is_spacer() {
                    wide_chars += 1;
                } else {
                    pos += cell.append_content(&mut as_string);
                    if (pos - cell_pos) > 1 {
                        // Sometimes, with combining characters, Alacritty
                        // doesn't allocate a spacer as it should, so we
                        // add a a possibly unnecessary, possibly
                        // duplicated align display property just in case;
                        // it doesn't harm.
                        wide_chars += 1;
                    }
                }
                if wide_chars > 0 && cell.c.is_whitespace() {
                    tracker.add_align_to(cell_pos, pos, col + 1);
                    wide_chars -= 0;
                }

                // Have we found the cursor? If yes, we now know its
                // (upcoming) buffer position.
                if cursor_point == point {
                    self.cursor_pos = Some(cell_pos);
                }
            }
            tracker.report_line_end(
                if end_col < row.len() {
                    Some(&row[end_col])
                } else {
                    None
                },
                Point::new(line, end_col),
                pos,
            );
            // end of line
            if cursor_point.line == line && cursor_point.column == end_col {
                self.cursor_pos = Some(pos);
            }
            if row.is_wrapped() {
                tracker.add_wrap_line(pos, pos + 1);
            }
            as_string.push('\n');
            pos += 1;
        }

        env.call(insert, (as_string,))?;
        properties::set_text_properties(env, tracker.build(), pos)?;

        Ok(())
    }
}

/// Detect spans for the current prompt on the current line.
///
/// Detection complements the spans registered for the current prompt
/// and available in [RenderContext::spans].
fn detect_prompt_spans(
    ctx: &RenderContext,
    tracker: &mut PropertyTracker,
    line: Line,
    row: &Row<Cell>,
    end_col: Column,
) {
    let mut line_spans = ctx
        .spans()
        .range(&Span::closed(ctx.sp.clone(), ctx.sp.clone() + end_col))
        .map(|(span, prop)| (span.map(|sp| sp.col - ctx.sp.col), prop.clone()))
        .collect::<SpanTree<_, _>>();

    if let Some(prompt) = ctx.prompt {
        let user_input = prompt.options.user_input_start.as_ref();

        // Right prompt: extend to blank space befor it if defined,
        // otherwise detect.
        if let Some(span) = line_spans.find_by_value(&ToggleProperty::RightPrompt) {
            if let Some(blank_start) = blank_before(row, *span.start()) {
                line_spans.remove(&span, &ToggleProperty::RightPrompt);
                line_spans.insert(
                    Span::new(blank_start, span.end().map(|c| *c)),
                    ToggleProperty::RightPrompt,
                );
            }
        } else if user_input.is_none_or(|sp| ctx.sp.line == sp.line)
            && let Some(start) = detect_right_prompt(row)
        {
            line_spans.insert(Span::closed(start, end_col), ToggleProperty::RightPrompt);
        }

        // Detect indent on the lines below user input
        if ctx.sp.line > prompt.start
            && user_input.is_none_or(|sp| ctx.sp.line > sp.line)
            && !line_spans.contains_value(&ToggleProperty::RightPrompt)
            && !line_spans.contains_value(&ToggleProperty::ContinuePrompt)
            && let first_written = first_written_cell(row, end_col).unwrap_or(end_col)
            && first_written > Column(0)
        {
            line_spans.insert(
                Span::closed(Column(0), first_written),
                ToggleProperty::Indent,
            );
        }
    }

    for (span, prop) in line_spans.range(&Span::closed(Column(0), end_col)) {
        tracker.add_col_span(line, span, *prop);
    }
}

/// Return the column of the last cell that isn't clear.
fn last_written_cell(row: &Row<Cell>) -> Option<Column> {
    for (col, cell) in row.iter().rev() {
        if !cell.is_clear() {
            return Some(col);
        }
    }

    None
}

/// Return the column containing the first non-clear cell.
fn first_written_cell(row: &Row<Cell>, end_col: Column) -> Option<Column> {
    row.iter_to(end_col)
        .skip_while(|(_, cell)| cell.is_clear())
        .map(|(col, _)| col)
        .next()
}

/// Detect a right prompt.
///
/// If a right prompt is found, return its start position.
fn detect_right_prompt(row: &Row<Cell>) -> Option<Column> {
    match last_written_cell(row) {
        None => None,
        Some(last_written) => {
            let end_col = last_written + 1;
            if (end_col + 2) >= row.len() {
                for (col, cell) in row.iter_to(end_col).rev() {
                    if cell.is_clear() {
                        return blank_before(row, col + 1);
                    }
                }
            }

            None
        }
    }
}

/// Return the start position of the blank region that ends at or
/// after `col`, if any.
fn blank_before(row: &Row<Cell>, end_col: Column) -> Option<Column> {
    for (col, cell) in row.iter_to(end_col).rev() {
        if !cell.is_clear() {
            let start = col + 1;
            if start < end_col {
                return Some(start);
            }
            return None;
        }
    }
    return Some(Column(0));
}

/// Return the line containing the last cell that isn't clear.
fn last_written_line(grid: &Grid<Cell>) -> Option<Line> {
    for (line, row) in grid.screen_iter().rev() {
        if last_written_cell(row).is_some() {
            return Some(line);
        }
    }

    None
}

/// Track extra information for rendering a row, while going through
/// the rows.
struct RenderContext<'a> {
    sp: ScrollPoint,
    prompt: Option<&'a Prompt>,
    spans: Rc<OnceCell<SpanTree<ScrollPoint, ToggleProperty>>>,
}

impl<'a> RenderContext<'a> {
    fn spans(&self) -> &SpanTree<ScrollPoint, ToggleProperty> {
        self.spans.get_or_init(|| {
            let mut spans = SpanTree::new();

            if let Some(prompt) = self.prompt {
                if let Some(point) = &prompt.options.user_input_start {
                    spans.insert(
                        Span::closed(point.at_bol(), point.clone()),
                        ToggleProperty::Prompt,
                    );
                }

                if let Some(point) = &prompt.right {
                    spans.insert(
                        Span::closed(point.clone(), ScrollPoint::bol(point.line + 1)),
                        ToggleProperty::RightPrompt,
                    );
                }

                for cprompt in &prompt.continue_prompts {
                    if let Some(end) = cprompt.end
                        && end > Column(0)
                    {
                        spans.insert(
                            Span::closed(
                                ScrollPoint::bol(cprompt.line),
                                ScrollPoint::new(cprompt.line, end),
                            ),
                            ToggleProperty::ContinuePrompt,
                        );
                    }
                }
            }

            spans
        })
    }
}

/// Decorate the iterator with a `RenderContext`.
///
/// `iter` must be an iterator that returns lines with their
/// corresponding `ScrollPoint` in order, such as the one returned by
/// [Screen::scrolline_iter] or [Screen::scrolline_range].
///
/// `prompt_iter` must be an iterator that returns prompts in order,
/// such as the one returned by [PromptTracker::iter].
///
/// This decorator links the two iterator, through the scrolline.
fn with_render_context<'r, 'p, I1, I2>(
    line_iter: I1,
    mut prompt_iter: I2,
) -> RenderContextIterator<'p, I1, I2>
where
    I1: Iterator<Item = (ScrollPoint, Line, &'r Row<Cell>)>,
    I2: Iterator<Item = &'p Prompt>,
{
    let current_prompt = prompt_iter.next();

    RenderContextIterator {
        line_iter,
        prompt_iter,
        current_prompt,
        current_spans: None,
        empty_spans: Rc::new(OnceCell::from(SpanTree::new())),
    }
}

struct RenderContextIterator<'p, I1, I2> {
    line_iter: I1,
    prompt_iter: I2,
    current_prompt: Option<&'p Prompt>,
    current_spans: Option<Rc<OnceCell<SpanTree<ScrollPoint, ToggleProperty>>>>,
    empty_spans: Rc<OnceCell<SpanTree<ScrollPoint, ToggleProperty>>>,
}

impl<'r, 'p, I1, I2> Iterator for RenderContextIterator<'p, I1, I2>
where
    I1: Iterator<Item = (ScrollPoint, Line, &'r Row<Cell>)>,
    I2: Iterator<Item = &'p Prompt>,
{
    type Item = (RenderContext<'p>, Line, &'r Row<Cell>);

    fn next(&mut self) -> Option<Self::Item> {
        match self.line_iter.next() {
            None => None,
            Some((sp, line, row)) => {
                while self.current_prompt.is_some_and(|p| p.ends_before(sp.line)) {
                    self.current_prompt = self.prompt_iter.next();
                    self.current_spans.take();
                }
                let prompt = self.current_prompt.filter(|p| p.contains(sp.line));
                let spans = if prompt.is_some() {
                    Rc::clone(
                        self.current_spans
                            .get_or_insert_with(|| Rc::new(OnceCell::new())),
                    )
                } else {
                    Rc::clone(&self.empty_spans)
                };

                let ctx = RenderContext { sp, prompt, spans };

                Some((ctx, line, row))
            }
        }
    }
}

/// Tag identifying a render operation, stored in an Emacs text
/// property to check whether it's safe to render only the damaged
/// portions of the terminal.
#[derive(Copy, Clone, Debug, Default)]
pub(crate) struct RenderIndex {
    count: usize,
}

impl RenderIndex {
    /// Check whether another tag matches the current one
    fn matches(&self, other: &Self) -> bool {
        self.count == other.count
    }

    /// Increment the tag count.
    fn increment(&mut self) {
        self.count = self.count.wrapping_add(1);
    }
}

/// Tag identifying a render operation, stored in an Emacs text
/// property to check whether it's safe to render only the damaged
/// portions of the terminal.
#[derive(Copy, Clone, Debug, Default)]
struct RenderTag {
    index: RenderIndex,
    first_line: Line,
}

impl RenderTag {
    fn new(index: RenderIndex, first_line: Line) -> Self {
        Self { index, first_line }
    }

    /// Check whether another tag matches the current one
    fn matches(&self, other: &Self) -> bool {
        self.index.matches(&other.index) && other.first_line == self.first_line
    }
}

impl Transfer for RenderTag {
    fn type_name() -> &'static str {
        "mistty:RenderTag"
    }
}

impl<'e> IntoLisp<'e> for RenderTag {
    fn into_lisp(self, env: &'e Env) -> Result<Value<'e>> {
        Box::new(self).into_lisp(env)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::vterm::prompt::PromptSource;

    fn prompt(start: usize, end: Option<usize>) -> Prompt {
        let mut prompt = Prompt::new(PromptSource::Osc133, Scrolline::from(start));
        prompt.end = end.map(Scrolline);

        prompt
    }

    fn collect_contexts<'a>(
        scrollines: &[usize],
        prompts: &'a [Prompt],
    ) -> Vec<(Scrolline, Option<&'a Prompt>)> {
        let row = Row::new(1);
        let iter = scrollines
            .iter()
            .enumerate()
            .map(|(i, &s)| (ScrollPoint::bol(Scrolline(s)), Line(i as i32), &row));
        with_render_context(iter, prompts.iter())
            .map(|(ctx, _, _)| (ctx.sp.line, ctx.prompt))
            .collect()
    }

    #[test]
    fn with_render_context_empty_input() {
        let prompts = [prompt(0, Some(2))];

        let actual = collect_contexts(&[], &prompts);

        assert_eq!(Vec::<(Scrolline, Option<&Prompt>)>::new(), actual);
    }

    #[test]
    fn with_render_context_no_prompts() {
        let prompts: [Prompt; 0] = [];

        let actual = collect_contexts(&[0, 1, 2], &prompts);

        assert_eq!(
            vec![
                (Scrolline(0), None),
                (Scrolline(1), None),
                (Scrolline(2), None),
            ],
            actual
        );
    }

    #[test]
    fn with_render_context_single_ended_prompt() {
        let prompts = [prompt(1, Some(3))];

        let actual = collect_contexts(&[0, 1, 2, 3, 4], &prompts);

        assert_eq!(
            vec![
                (Scrolline(0), None),
                (Scrolline(1), Some(&prompts[0])),
                (Scrolline(2), Some(&prompts[0])),
                (Scrolline(3), None),
                (Scrolline(4), None),
            ],
            actual
        );
    }

    #[test]
    fn with_render_context_single_active_prompt() {
        let prompts = [prompt(2, None)];

        let actual = collect_contexts(&[0, 1, 2, 3, 4], &prompts);

        assert_eq!(
            vec![
                (Scrolline(0), None),
                (Scrolline(1), None),
                (Scrolline(2), Some(&prompts[0])),
                (Scrolline(3), Some(&prompts[0])),
                (Scrolline(4), Some(&prompts[0])),
            ],
            actual
        );
    }

    #[test]
    fn with_render_context_multiple_prompts_with_gaps() {
        let prompts = [prompt(1, Some(2)), prompt(4, Some(6))];

        let actual = collect_contexts(&[0, 1, 2, 3, 4, 5, 6], &prompts);

        assert_eq!(
            vec![
                (Scrolline(0), None),
                (Scrolline(1), Some(&prompts[0])),
                (Scrolline(2), None),
                (Scrolline(3), None),
                (Scrolline(4), Some(&prompts[1])),
                (Scrolline(5), Some(&prompts[1])),
                (Scrolline(6), None),
            ],
            actual
        );
    }

    #[test]
    fn with_render_context_adjacent_prompts() {
        let prompts = [prompt(1, Some(3)), prompt(3, Some(5))];

        let actual = collect_contexts(&[0, 1, 2, 3, 4, 5], &prompts);

        assert_eq!(
            vec![
                (Scrolline(0), None),
                (Scrolline(1), Some(&prompts[0])),
                (Scrolline(2), Some(&prompts[0])),
                (Scrolline(3), Some(&prompts[1])),
                (Scrolline(4), Some(&prompts[1])),
                (Scrolline(5), None),
            ],
            actual
        );
    }

    #[test]
    fn with_render_context_ended_followed_by_active_prompt() {
        let prompts = [prompt(0, Some(2)), prompt(3, None)];

        let actual = collect_contexts(&[0, 1, 2, 3, 4], &prompts);

        assert_eq!(
            vec![
                (Scrolline(0), Some(&prompts[0])),
                (Scrolline(1), Some(&prompts[0])),
                (Scrolline(2), None),
                (Scrolline(3), Some(&prompts[1])),
                (Scrolline(4), Some(&prompts[1])),
            ],
            actual
        );
    }

    #[test]
    fn with_render_context_skips_prompts_before_first_line() {
        let prompts = [prompt(0, Some(2)), prompt(2, Some(4)), prompt(5, Some(8))];

        let actual = collect_contexts(&[6, 7, 8], &prompts);

        assert_eq!(
            vec![
                (Scrolline(6), Some(&prompts[2])),
                (Scrolline(7), Some(&prompts[2])),
                (Scrolline(8), None),
            ],
            actual
        );
    }

    #[test]
    fn with_render_context_prompts_after_last_line() {
        let prompts = [prompt(5, Some(7))];

        let actual = collect_contexts(&[0, 1, 2], &prompts);

        assert_eq!(
            vec![
                (Scrolline(0), None),
                (Scrolline(1), None),
                (Scrolline(2), None),
            ],
            actual
        );
    }

    #[test]
    fn with_render_context_empty_prompt_is_skipped() {
        let prompts = [prompt(2, Some(2)), prompt(2, Some(4))];

        let actual = collect_contexts(&[1, 2, 3, 4], &prompts);

        assert_eq!(
            vec![
                (Scrolline(1), None),
                (Scrolline(2), Some(&prompts[1])),
                (Scrolline(3), Some(&prompts[1])),
                (Scrolline(4), None),
            ],
            actual
        );
    }

    #[test]
    fn with_render_context_wrapped_lines() {
        let row0 = Row::new(80);
        let row1 = Row::new(80);
        let row2 = Row::new(80);
        let row3 = Row::new(80);
        let prompts = [prompt(1, Some(2))];
        let input = [
            (ScrollPoint::new(Scrolline(1), Column(0)), Line(0), &row0),
            (ScrollPoint::new(Scrolline(1), Column(80)), Line(1), &row1),
            (ScrollPoint::new(Scrolline(2), Column(0)), Line(2), &row2),
            (ScrollPoint::new(Scrolline(2), Column(80)), Line(3), &row3),
        ];

        let actual: Vec<_> = with_render_context(input.into_iter(), prompts.iter()).collect();

        assert_eq!(4, actual.len());
        assert_eq!(ScrollPoint::new(Scrolline(1), Column(0)), actual[0].0.sp);
        assert_eq!(Some(&prompts[0]), actual[0].0.prompt);
        assert_eq!(Line(0), actual[0].1);
        assert!(std::ptr::eq(&row0, actual[0].2));

        assert_eq!(ScrollPoint::new(Scrolline(1), Column(80)), actual[1].0.sp);
        assert_eq!(Some(&prompts[0]), actual[1].0.prompt);
        assert_eq!(Line(1), actual[1].1);
        assert!(std::ptr::eq(&row1, actual[1].2));

        assert_eq!(ScrollPoint::new(Scrolline(2), Column(0)), actual[2].0.sp);
        assert_eq!(None, actual[2].0.prompt);
        assert_eq!(Line(2), actual[2].1);
        assert!(std::ptr::eq(&row2, actual[2].2));

        assert_eq!(ScrollPoint::new(Scrolline(2), Column(80)), actual[3].0.sp);
        assert_eq!(None, actual[3].0.prompt);
        assert_eq!(Line(3), actual[3].1);
        assert!(std::ptr::eq(&row3, actual[3].2));
    }

    #[test]
    fn with_render_context_preserves_scrollback_lines() {
        let row_hist = Row::new(10);
        let row_screen = Row::new(10);
        let prompts = [prompt(0, Some(1))];
        let input = [
            (
                ScrollPoint::new(Scrolline(0), Column(0)),
                Line(-1),
                &row_hist,
            ),
            (
                ScrollPoint::new(Scrolline(1), Column(0)),
                Line(0),
                &row_screen,
            ),
        ];

        let actual: Vec<_> = with_render_context(input.into_iter(), prompts.iter()).collect();

        assert_eq!(2, actual.len());
        assert_eq!(ScrollPoint::new(Scrolline(0), Column(0)), actual[0].0.sp);
        assert_eq!(Some(&prompts[0]), actual[0].0.prompt);
        assert_eq!(Line(-1), actual[0].1);
        assert!(std::ptr::eq(&row_hist, actual[0].2));

        assert_eq!(ScrollPoint::new(Scrolline(1), Column(0)), actual[1].0.sp);
        assert_eq!(None, actual[1].0.prompt);
        assert_eq!(Line(0), actual[1].1);
        assert!(std::ptr::eq(&row_screen, actual[1].2));
    }

    #[test]
    fn render_context_spans_empty_without_prompt() {
        let row = Row::new(10);
        let prompts: [Prompt; 0] = [];
        let input = [(ScrollPoint::bol(Scrolline(0)), Line(0), &row)];

        let (ctx, _, _) = with_render_context(input.into_iter(), prompts.iter())
            .next()
            .unwrap();
        let spans: Vec<_> = ctx
            .spans()
            .range(&Span::open(ScrollPoint::bol(Scrolline(0))))
            .collect();

        assert_eq!(Vec::<(Span<ScrollPoint>, &ToggleProperty)>::new(), spans);
    }

    #[test]
    fn render_context_spans_empty_without_user_input_start() {
        let row = Row::new(10);
        let prompts = [prompt(0, Some(2))];
        let input = [(ScrollPoint::bol(Scrolline(0)), Line(0), &row)];

        let (ctx, _, _) = with_render_context(input.into_iter(), prompts.iter())
            .next()
            .unwrap();
        let spans: Vec<_> = ctx
            .spans()
            .range(&Span::open(ScrollPoint::bol(Scrolline(0))))
            .collect();

        assert_eq!(Vec::<(Span<ScrollPoint>, &ToggleProperty)>::new(), spans);
    }

    #[test]
    fn render_context_spans_includes_prompt_from_user_input_start() {
        let row = Row::new(10);
        let mut p = prompt(1, Some(3));
        p.options.user_input_start = Some(ScrollPoint::new(Scrolline(2), Column(4)));
        let prompts = [p];
        let input = [
            (ScrollPoint::bol(Scrolline(1)), Line(0), &row),
            (ScrollPoint::bol(Scrolline(2)), Line(1), &row),
        ];

        let contexts: Vec<_> = with_render_context(input.into_iter(), prompts.iter())
            .map(|(ctx, _, _)| ctx)
            .collect();

        assert!(Rc::ptr_eq(&contexts[0].spans, &contexts[1].spans));
        let spans: Vec<_> = contexts[1]
            .spans()
            .range(&Span::open(ScrollPoint::bol(Scrolline(0))))
            .collect();
        assert_eq!(
            vec![(
                Span::closed(
                    ScrollPoint::new(Scrolline(2), Column(0)),
                    ScrollPoint::new(Scrolline(2), Column(4)),
                ),
                &ToggleProperty::Prompt,
            )],
            spans
        );
    }

    #[test]
    fn render_context_spans_resets_between_prompts() {
        let row = Row::new(10);
        let mut p1 = prompt(0, Some(1));
        p1.options.user_input_start = Some(ScrollPoint::new(Scrolline(0), Column(2)));
        let mut p2 = prompt(1, Some(2));
        p2.options.user_input_start = Some(ScrollPoint::new(Scrolline(1), Column(5)));
        let prompts = [p1, p2];
        let input = [
            (ScrollPoint::bol(Scrolline(0)), Line(0), &row),
            (ScrollPoint::bol(Scrolline(1)), Line(1), &row),
        ];

        let contexts: Vec<_> = with_render_context(input.into_iter(), prompts.iter())
            .map(|(ctx, _, _)| ctx)
            .collect();

        assert!(!Rc::ptr_eq(&contexts[0].spans, &contexts[1].spans));
        let spans0: Vec<_> = contexts[0]
            .spans()
            .range(&Span::open(ScrollPoint::bol(Scrolline(0))))
            .collect();
        let spans1: Vec<_> = contexts[1]
            .spans()
            .range(&Span::open(ScrollPoint::bol(Scrolline(0))))
            .collect();
        assert_eq!(
            vec![(
                Span::closed(
                    ScrollPoint::new(Scrolline(0), Column(0)),
                    ScrollPoint::new(Scrolline(0), Column(2)),
                ),
                &ToggleProperty::Prompt,
            )],
            spans0
        );
        assert_eq!(
            vec![(
                Span::closed(
                    ScrollPoint::new(Scrolline(1), Column(0)),
                    ScrollPoint::new(Scrolline(1), Column(5)),
                ),
                &ToggleProperty::Prompt,
            )],
            spans1
        );
    }

    #[test]
    fn render_context_spans_includes_right_prompt() {
        let row = Row::new(10);
        let mut p = prompt(1, Some(3));
        p.right = Some(ScrollPoint::new(Scrolline(1), Column(6)));
        let prompts = [p];
        let input = [
            (ScrollPoint::bol(Scrolline(1)), Line(0), &row),
            (ScrollPoint::bol(Scrolline(2)), Line(1), &row),
        ];

        let contexts: Vec<_> = with_render_context(input.into_iter(), prompts.iter())
            .map(|(ctx, _, _)| ctx)
            .collect();

        let spans: Vec<_> = contexts[0]
            .spans()
            .range(&Span::open(ScrollPoint::bol(Scrolline(0))))
            .collect();
        assert_eq!(
            vec![(
                Span::closed(
                    ScrollPoint::new(Scrolline(1), Column(6)),
                    ScrollPoint::new(Scrolline(2), Column(0)),
                ),
                &ToggleProperty::RightPrompt,
            )],
            spans
        );
    }
}
