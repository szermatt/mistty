use crate::color;
use crate::gridext::{CellExt, RowExt};
use crate::span::{Span, SpanTranslator};
use crate::types::{ScrollPoint, Scrolline};
use crate::vterm::Screen;
use crate::{gridext::GridExt, types::BufferPos};
use alacritty_terminal::Grid;
use alacritty_terminal::grid::{Dimensions, Row};
use alacritty_terminal::index::{Column, Line, Point};
use alacritty_terminal::term::TermMode;
use alacritty_terminal::term::cell::{Cell, Flags, Hyperlink};
use alacritty_terminal::vte::ansi::{Color, NamedColor};
use emacs::{Env, IntoLisp, Result, Transfer, Value};
use std::cmp::max;
use std::collections::{BTreeSet, HashMap};
use std::iter;

emacs::use_functions! {
    add_face_text_property
    put_text_property
    get_text_property
    char_before
    delete_char
    delete_region
    goto_char
    insert
    make_text_button
    propertize
    set_marker
}

emacs::use_symbols! {
    ansi_color_inverse
    ansi_color_italic
    ansi_color_underline
    ansi_color_bold
    ansi_osc_hyperlink
    browse_url_data
    display_sym => "display"
    space_sym => "space"
    align_to_sym => ":align-to"
    type_sym => "type"
    foreground_sym => ":foreground"
    background_sym => ":background"
    extend_sym => ":extend"
    yank_handler
    mistty_render_tag_sym
    mistty_skip
    category_sym => "category"
    category_wrapline => "mistty--category-wrapline"
    category_indent => "mistty--category-indent"
    category_right_prompt => "mistty--category-right-prompt"
    category_right_prompt_start => "mistty--category-right-prompt-start"
}

/// Cell or text properties.
#[derive(Debug)]
enum RenderProperty {
    /// Foreground color, [Cell::fg].
    Fg(Color),

    /// Background color, [Cell::bg].
    Bg(Color),

    Link(Hyperlink),

    /// Properties that are either on or off, [Cell::flags].
    Toggle(ToggleProperty),

    /// Create a space wide enough to align to the given column.
    ///
    /// Should only be applied to columns containing only a space.
    AlignTo(Column),

    /// Identifies newlines added to split lines longer than the width
    /// of the terminal. This is set on the newline characters.
    Wrapline,
}

/// Boolean properties, that are either on or off [Cell::flags].
#[derive(PartialEq, Eq, Debug, Clone, Copy, Hash)]
enum ToggleProperty {
    Inverse,
    Bold,
    Italic,
    Underline,

    /// Skipped spaces at the beginning of a line.
    Indent,

    /// Suspected right prompt, including skipped spaces before it.
    RightPrompt,
}

impl ToggleProperty {
    /// Set of properties relevant when rendering the terminal area.
    const ON_TERMINAL: &[ToggleProperty] = &[
        ToggleProperty::Inverse,
        ToggleProperty::Bold,
        ToggleProperty::Italic,
        ToggleProperty::Underline,
    ];

    /// Set of properties relevant when writing in the scrollback area.
    const ON_SCROLLBACK: &[ToggleProperty] = &[
        ToggleProperty::Inverse,
        ToggleProperty::Bold,
        ToggleProperty::Italic,
        ToggleProperty::Underline,
    ];

    fn is_set(&self, flags: Flags) -> Option<bool> {
        match self {
            ToggleProperty::Inverse => Some(flags.intersects(Flags::INVERSE)),
            ToggleProperty::Bold => Some(flags.intersects(Flags::BOLD)),
            ToggleProperty::Italic => Some(flags.intersects(Flags::ITALIC)),
            ToggleProperty::Underline => Some(flags.intersects(Flags::UNDERLINE)),

            // Special properties not mapped to a flag.
            ToggleProperty::Indent | ToggleProperty::RightPrompt => None,
        }
    }
}

/// Write scrollback lines to the current buffer.
fn write_scrollback<'a>(
    env: &Env,
    screen: &'a Screen,
    iter: impl Iterator<Item = (ScrollPoint, Line, &'a Row<Cell>)>,
) -> Result<usize> {
    let origin = BufferPos::point(env)?;
    let mut tracker = PropertyTracker::new(origin, ToggleProperty::ON_SCROLLBACK);
    let mut as_string = String::with_capacity(
        screen.main_grid().history_size() * (screen.main_grid().last_column().0 * 2 + 1),
    );
    let mut pos = origin;
    let mut scrollines = 0;
    for (_, line, row) in iter {
        if let Some(right_col) = last_written_cell(row) {
            for (col, cell) in row.iter_to(right_col + 1) {
                tracker.report_cell(cell, Point::new(line, col), pos);
                pos += cell.append_content(&mut as_string);
            }
            tracker.report_line_end(None, Point::new(line, Column(row.len())), pos);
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
    set_text_properties(env, tracker.build(), pos)?;

    Ok(scrollines)
}

/// Render the state of the terminal in a way Emacs understands.
pub(crate) fn render<'a>(
    env: &'a Env,
    screen: &mut Screen,
    render_index: &mut RenderIndex,
    cursor_marker: Value,
    skip_above: Scrolline,
) -> Result<Value<'a>> {
    let damage = screen.damaged_lines();

    let mut iter = screen
        .scrolline_iter()
        .skip_while(|(p, _, _)| p.line < skip_above)
        .peekable();
    let screen_top = screen.scrolline_at_screen_top();
    if skip_above < screen_top {
        write_scrollback(
            env,
            screen,
            iter::from_fn(|| iter.next_if(|(p, _, _)| p.line < screen_top)),
        )?;
    }

    let mut render = Render::init(env, screen, render_index)?;
    let start = render.start;
    let top = if screen.mode().contains(TermMode::ALT_SCREEN) {
        drop(iter); // ignore skip_above to render fullscreen terminal

        render.render_screen(damage)?;

        screen_top
    } else {
        render.render(iter.map(|(_, l, r)| (l, r)), damage)?;

        max(screen_top, skip_above)
    };
    render.move_cursor_marker(cursor_marker)?;

    screen.reset_damage();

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
        iter: impl Iterator<Item = (Line, &'a Row<Cell>)>,
        damage: Option<Vec<Line>>,
    ) -> Result<()> {
        let last_written = last_written_line(self.screen.grid()).unwrap_or(Line(0));

        self.render_internal(iter, last_written, damage)
    }

    /// Render the whole screen (fullscreen mode).
    fn render_screen(&mut self, damage: Option<Vec<Line>>) -> Result<()> {
        let grid = self.screen.grid();
        let last_line = grid.bottommost_line();

        self.render_internal(grid.ranged_iter(Line(0), last_line + 1), last_line, damage)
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
        iter: impl Iterator<Item = (Line, &'a Row<Cell>)>,
        last_line_to_render: Line,
        damage: Option<Vec<Line>>,
    ) -> Result<()> {
        let env = self.env;
        let mut iter = iter.peekable();
        let first_line_to_render = iter
            .peek()
            .map(|(l, _)| *l)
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
            for (line, row) in iter.filter(|(l, _)| damage.contains(l)) {
                let line_pos = BufferPos::bol(env, line - line_at_point)?;
                env.call(goto_char, (line_pos,))?;
                let next_line_pos = BufferPos::bol(env, Line(1))?;
                env.call(delete_region, (line_pos, next_line_pos))?;
                self.render_lines(iter::once((line, row)))?;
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
                self.render_lines(iter.take_while(|(l, _)| *l <= actual_last_line))?;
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
        iter: impl Iterator<Item = (Line, &'a Row<Cell>)>,
    ) -> Result<()> {
        let env = self.env;
        let grid = self.screen.grid();
        let cursor_point = grid.cursor.point;
        let origin = BufferPos::point(env)?;
        let mut tracker = PropertyTracker::new(origin, ToggleProperty::ON_TERMINAL);
        let mut as_string = String::new();
        // TODO: estimate string size to avoid reallocation? use something else than a string?
        let mut pos = origin;
        for (line, row) in iter {
            let last_written = last_written_cell(row).map(|c| c + 1);
            let end_col = if line == cursor_point.line
                && last_written.is_none_or(|v| v < cursor_point.column)
            {
                cursor_point.column
            } else {
                last_written.unwrap_or(Column(0))
            };
            let right_prompt_start = detect_right_prompt(row, last_written);
            let indent_end = detect_indent(row, end_col, right_prompt_start);
            if let Some(col) = right_prompt_start {
                tracker.add_col_span(line, col, end_col, ToggleProperty::RightPrompt);
            }
            if let Some(col) = indent_end {
                tracker.add_col_span(line, Column(0), col, ToggleProperty::Indent);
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
        set_text_properties(env, tracker.build(), pos)?;

        Ok(())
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

/// Detect clear regions at the start of a line.
///
/// If a clear region is found, return its end position.
fn detect_indent(
    row: &Row<Cell>,
    end_col: Column,
    right_prompt_start: Option<Column>,
) -> Option<Column> {
    if right_prompt_start.is_some() {
        return None;
    }
    for (col, cell) in row.iter_to(end_col) {
        if !cell.is_clear() {
            if col.0 > 0 {
                return Some(col);
            } else {
                return None;
            }
        }
    }

    Some(end_col)
}

/// Detect a right prompt.
///
/// If a right prompt is found, return its start position.
fn detect_right_prompt(row: &Row<Cell>, last_written: Option<Column>) -> Option<Column> {
    match last_written {
        None => None,
        Some(last_written) => {
            if (last_written.0 + 2) >= row.len() {
                for (col, cell) in row.iter_to(last_written).rev() {
                    if cell.is_clear() {
                        let empty = col;
                        for (col, cell) in row.iter_to(empty).rev() {
                            if !cell.is_clear() {
                                let start = col + 1;
                                if start <= empty {
                                    return Some(start);
                                }
                                return None;
                            }
                        }
                        return Some(Column(0));
                    }
                }
            }

            None
        }
    }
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

/// Track cell flags and apply them Emacs-side as text properties.
struct PropertyTracker {
    fg: (Color, BufferPos),
    bg: (Color, BufferPos),
    toggles: &'static [ToggleProperty],
    toggle_map: HashMap<ToggleProperty, BufferPos>,
    hyperlink: Option<(Hyperlink, BufferPos)>,

    /// Mapping from Point span to RenderProperty.
    ///
    /// The points are translated to BufferPos just before applying.
    by_point: SpanTranslator<Point, BufferPos, RenderProperty>,

    /// Mapping from BufferPos span to RenderProperty
    by_pos: Vec<(Span<BufferPos>, RenderProperty)>,
}

impl PropertyTracker {
    fn new(origin: BufferPos, toggles: &'static [ToggleProperty]) -> Self {
        Self {
            fg: (Color::Named(NamedColor::Foreground), origin),
            bg: (Color::Named(NamedColor::Background), origin),
            hyperlink: None,
            toggle_map: HashMap::new(),
            toggles,
            by_point: SpanTranslator::new(),
            by_pos: vec![],
        }
    }

    /// Add a toggle property spanning the given column range on a single line.
    fn add_col_span(&mut self, line: Line, start: Column, end: Column, property: ToggleProperty) {
        self.by_point.add(
            Span::new(Point::new(line, start), Point::new(line, end)),
            RenderProperty::Toggle(property),
        );
    }

    /// Track flag changes and map columns to buffer positions.
    ///
    /// All cells must be passed to track_change in order for the
    /// algorithm to make sense. Do not forget to report line ends as
    /// well.
    fn report_cell(&mut self, cell: &Cell, point: Point, pos: BufferPos) {
        self.set_fg(pos, cell.fg);
        self.set_bg(pos, cell.bg);
        self.set_link(pos, cell.hyperlink());

        let flags = cell.flags;
        for toggle in self.toggles {
            if let Some(val) = toggle.is_set(flags) {
                self.set_toggle(pos, *toggle, val);
            }
        }
        self.by_point.provide_mapping(&point, &pos);
    }

    /// Track line end, and optionally a cell to detect flags and
    /// color changes at line end.
    fn report_line_end(&mut self, cell: Option<&Cell>, point: Point, pos: BufferPos) {
        if let Some(cell) = cell {
            self.report_cell(cell, point, pos);
        } else {
            self.by_point.provide_mapping(&point, &pos);
        }
    }

    /// Maybe change background color.
    fn set_bg(&mut self, pos: BufferPos, bg: Color) {
        if bg != self.bg.0 {
            if self.bg.1 < pos {
                self.by_pos
                    .push((Span::new(self.bg.1, pos), RenderProperty::Bg(self.bg.0)));
            }
            self.bg = (bg, pos);
        }
    }

    /// Maybe change foreground color.
    fn set_fg(&mut self, pos: BufferPos, fg: Color) {
        if fg != self.fg.0 {
            if self.fg.1 < pos {
                self.by_pos
                    .push((Span::new(self.fg.1, pos), RenderProperty::Fg(self.fg.0)));
            }
            self.fg = (fg, pos);
        }
    }

    fn set_link(&mut self, pos: BufferPos, cell_link: Option<Hyperlink>) {
        match (&self.hyperlink, cell_link) {
            (Some((existing_link, start_pos)), Some(cell_link)) => {
                if *existing_link == cell_link {
                    return;
                }
                self.by_pos.push((
                    Span::new(*start_pos, pos),
                    RenderProperty::Link(existing_link.clone()),
                ));
                self.hyperlink = Some((cell_link, pos));
            }
            (None, Some(cell_link)) => {
                self.hyperlink = Some((cell_link, pos));
            }
            (Some((existing_link, start_pos)), None) => {
                self.by_pos.push((
                    Span::new(*start_pos, pos),
                    RenderProperty::Link(existing_link.clone()),
                ));
                self.hyperlink = None;
            }
            (None, None) => {}
        }
    }

    /// Disable or enable a property for the given position.
    fn set_toggle(&mut self, pos: BufferPos, toggle: ToggleProperty, is_set: bool) {
        let start = self.toggle_map.get(&toggle);
        if start.is_some() == is_set {
            return;
        }
        if let Some(start) = start {
            self.by_pos
                .push((Span::new(*start, pos), RenderProperty::Toggle(toggle)));
            self.toggle_map.remove(&toggle);
        } else {
            self.toggle_map.insert(toggle, pos);
        }
    }

    /// Replace character with a space with property :align-to col.
    ///
    /// This is used as an attempt to recover alignment after a
    /// double-width character that may not be exactly double-width.
    fn add_align_to(&mut self, start: BufferPos, end: BufferPos, col: Column) {
        self.by_pos
            .push((Span::new(start, end), RenderProperty::AlignTo(col)));
    }

    /// Mark a newline character as a wrap line.
    fn add_wrap_line(&mut self, start: BufferPos, end: BufferPos) {
        self.by_pos
            .push((Span::new(start, end), RenderProperty::Wrapline));
    }

    /// Build final properties spans
    fn build(self) -> Vec<(Span<BufferPos>, RenderProperty)> {
        let Self {
            by_point: point_buf,
            by_pos: mut buf,
            fg,
            bg,
            toggle_map,
            hyperlink,
            ..
        } = self;

        // add remaining open ranges
        buf.push((Span::open(fg.1), RenderProperty::Fg(fg.0)));
        buf.push((Span::open(bg.1), RenderProperty::Bg(bg.0)));
        for (toggle, pos) in toggle_map.into_iter() {
            buf.push((Span::open(pos), RenderProperty::Toggle(toggle)));
        }
        if let Some((link, pos)) = hyperlink {
            buf.push((Span::open(pos), RenderProperty::Link(link)));
        }

        let (mut translated, untranslatable) = point_buf.translate();

        // If positions were skipped, some spans may not have been
        // translated. Check the calls to report_cell and
        // report_line_end.
        assert!(
            untranslatable.is_empty(),
            "Untranslatable: {untranslatable:?}"
        );
        buf.append(&mut translated);

        buf
    }
}

/// Apply the text properties defined in `span` on the current buffer.
fn set_text_properties(
    env: &Env,
    spans: Vec<(Span<BufferPos>, RenderProperty)>,
    end: BufferPos,
) -> Result<()> {
    for (span, prop) in spans {
        set_text_property(env, *span.start(), *span.end().unwrap_or(&end), prop)?;
    }

    Ok(())
}

/// Set the corresponding text property for `prop` on the current buffer.
fn set_text_property(
    env: &Env,
    start: BufferPos,
    end: BufferPos,
    prop: RenderProperty,
) -> Result<()> {
    match prop {
        RenderProperty::Fg(Color::Named(
            NamedColor::Foreground | NamedColor::BrightForeground | NamedColor::DimForeground,
        )) => {
            // nothing to do
        }
        RenderProperty::Fg(color) => {
            let hex = color::to_emacs_color(env, color, true)?;
            env.call(
                add_face_text_property,
                (start, end, env.list((foreground_sym, hex))?),
            )?;
        }
        RenderProperty::Bg(Color::Named(NamedColor::Background)) => {
            // nothing to do
        }
        RenderProperty::Bg(color) => {
            let hex = color::to_emacs_color(env, color, false)?;
            env.call(
                add_face_text_property,
                (
                    start,
                    end,
                    env.list((background_sym, hex, extend_sym, true))?,
                ),
            )?;
        }
        RenderProperty::Link(hyperlink) => {
            env.call(
                make_text_button,
                (
                    start,
                    end,
                    type_sym,
                    ansi_osc_hyperlink,
                    browse_url_data,
                    hyperlink.uri(),
                ),
            )?;
        }
        RenderProperty::AlignTo(col) => {
            env.call(
                put_text_property,
                (
                    start,
                    end,
                    display_sym,
                    env.list((space_sym, align_to_sym, col.0))?,
                ),
            )?;
        }
        RenderProperty::Toggle(ToggleProperty::Italic) => {
            env.call(add_face_text_property, (start, end, ansi_color_italic))?;
        }
        RenderProperty::Toggle(ToggleProperty::Bold) => {
            env.call(add_face_text_property, (start, end, ansi_color_bold))?;
        }
        RenderProperty::Toggle(ToggleProperty::Underline) => {
            env.call(add_face_text_property, (start, end, ansi_color_underline))?;
        }
        RenderProperty::Toggle(ToggleProperty::Inverse) => {
            env.call(
                add_face_text_property,
                (
                    start,
                    end,
                    env.list((ansi_color_inverse, env.list((extend_sym, true))?))?,
                ),
            )?;
        }
        RenderProperty::Wrapline => {
            env.call(
                put_text_property,
                (start, end, category_sym, category_wrapline),
            )?;
        }
        RenderProperty::Toggle(ToggleProperty::Indent) => {
            env.call(
                put_text_property,
                (start, end, category_sym, category_indent),
            )?;
        }
        RenderProperty::Toggle(ToggleProperty::RightPrompt) => {
            env.call(
                put_text_property,
                (start, start + 1, category_sym, category_right_prompt_start),
            )?;
            if (start + 1) < end {
                env.call(
                    put_text_property,
                    (start + 1, end, category_sym, category_right_prompt),
                )?;
            }
        }
    }

    Ok(())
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
