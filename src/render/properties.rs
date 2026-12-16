use crate::color;
use crate::span::{Span, SpanTranslator, SpanTree};
use crate::types::{BufferPos, ScrollPoint};
use alacritty_terminal::index::{Column, Line, Point};
use alacritty_terminal::term::cell::{Cell, Flags, Hyperlink};
use alacritty_terminal::vte::ansi::{Color, NamedColor};
use emacs::{Env, Result};
use std::collections::HashMap;

emacs::use_functions! {
    add_face_text_property
    put_text_property
    make_text_button
    propertize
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
    category_sym => "category"
    category_wrapline => "mistty--category-wrapline"
    category_indent => "mistty--category-indent"
    category_prompt => "mistty--category-prompt"
    category_right_prompt => "mistty--category-right-prompt"
    category_right_prompt_start => "mistty--category-right-prompt-start"
}

/// Cell or text properties.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum RenderProperty {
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
pub(super) enum ToggleProperty {
    Inverse,
    Bold,
    Italic,
    Underline,

    /// Skipped spaces at the beginning of a line.
    Indent,

    /// Main Prompt, not including the header of multi-line prompts.
    Prompt,

    /// Suspected right prompt, including skipped spaces before it.
    RightPrompt,
}

impl ToggleProperty {
    /// Set of properties relevant when rendering the terminal area.
    pub(super) const ON_TERMINAL: &[ToggleProperty] = &[
        ToggleProperty::Inverse,
        ToggleProperty::Bold,
        ToggleProperty::Italic,
        ToggleProperty::Underline,
    ];

    /// Set of properties relevant when writing in the scrollback area.
    pub(super) const ON_SCROLLBACK: &[ToggleProperty] = &[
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
            ToggleProperty::Indent | ToggleProperty::RightPrompt | ToggleProperty::Prompt => None,
        }
    }
}

/// Track cell flags and apply them Emacs-side as text properties.
pub(super) struct PropertyTracker {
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
    pub(super) fn new(origin: BufferPos, toggles: &'static [ToggleProperty]) -> Self {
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

    /// Register properties mapped to absolute spans that correspond
    /// to the current line.
    ///
    /// This should be called at a point where the mapping from line
    /// to `ScrollPoint` is known, but before reporting the line cells
    /// and `BufferPos`.
    pub(super) fn add_scrollpoint_spans_for_line(
        &mut self,
        spans: &SpanTree<ScrollPoint, RenderProperty>,
        line_sp: ScrollPoint,
        line: Line,
        end_col: Column,
    ) {
        spans
            .range(&Span::new(line_sp.clone(), line_sp.clone() + end_col))
            .map(|(span, prop)| {
                (
                    span.map(|sp| Point::new(line, sp.col - line_sp.col)),
                    prop.clone(),
                )
            })
            .for_each(|(span, prop)| self.by_point.add(span, prop));
    }

    /// Add a toggle property spanning the given column range on a single line.
    pub(super) fn add_col_span(
        &mut self,
        line: Line,
        start: Column,
        end: Column,
        property: ToggleProperty,
    ) {
        if start < end {
            self.by_point.add(
                Span::new(Point::new(line, start), Point::new(line, end)),
                RenderProperty::Toggle(property),
            );
        }
    }

    /// Track flag changes and map columns to buffer positions.
    ///
    /// All cells must be passed to track_change in order for the
    /// algorithm to make sense. Do not forget to report line ends as
    /// well.
    pub(super) fn report_cell(&mut self, cell: &Cell, point: Point, pos: BufferPos) {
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
    pub(super) fn report_line_end(&mut self, cell: Option<&Cell>, point: Point, pos: BufferPos) {
        if let Some(cell) = cell {
            self.report_cell(cell, point, pos);
        } else {
            self.by_point.provide_mapping(&point, &pos);
        }
    }

    /// Maybe change background color.
    pub(super) fn set_bg(&mut self, pos: BufferPos, bg: Color) {
        if bg != self.bg.0 {
            if self.bg.1 < pos {
                self.by_pos
                    .push((Span::new(self.bg.1, pos), RenderProperty::Bg(self.bg.0)));
            }
            self.bg = (bg, pos);
        }
    }

    /// Maybe change foreground color.
    pub(super) fn set_fg(&mut self, pos: BufferPos, fg: Color) {
        if fg != self.fg.0 {
            if self.fg.1 < pos {
                self.by_pos
                    .push((Span::new(self.fg.1, pos), RenderProperty::Fg(self.fg.0)));
            }
            self.fg = (fg, pos);
        }
    }

    pub(super) fn set_link(&mut self, pos: BufferPos, cell_link: Option<Hyperlink>) {
        match (&self.hyperlink, cell_link) {
            (Some((existing_link, start_pos)), Some(cell_link)) => {
                if *existing_link == cell_link {
                    return;
                }
                self.add_pos_span(*start_pos, pos, RenderProperty::Link(existing_link.clone()));
                self.hyperlink = Some((cell_link, pos));
            }
            (None, Some(cell_link)) => {
                self.hyperlink = Some((cell_link, pos));
            }
            (Some((existing_link, start_pos)), None) => {
                self.add_pos_span(*start_pos, pos, RenderProperty::Link(existing_link.clone()));
                self.hyperlink = None;
            }
            (None, None) => {}
        }
    }

    /// Disable or enable a property for the given position.
    pub(super) fn set_toggle(&mut self, pos: BufferPos, toggle: ToggleProperty, is_set: bool) {
        let start = self.toggle_map.get(&toggle);
        if start.is_some() == is_set {
            return;
        }
        if let Some(start) = start {
            self.add_pos_span(*start, pos, RenderProperty::Toggle(toggle));
            self.toggle_map.remove(&toggle);
        } else {
            self.toggle_map.insert(toggle, pos);
        }
    }

    /// Replace character with a space with property :align-to col.
    ///
    /// This is used as an attempt to recover alignment after a
    /// double-width character that may not be exactly double-width.
    pub(super) fn add_align_to(&mut self, start: BufferPos, end: BufferPos, col: Column) {
        self.add_pos_span(start, end, RenderProperty::AlignTo(col));
    }

    /// Mark a newline character as a wrap line.
    pub(super) fn add_wrap_line(&mut self, start: BufferPos, end: BufferPos) {
        self.add_pos_span(start, end, RenderProperty::Wrapline)
    }

    /// Add an entry to `by_pos`.
    ///
    /// This function ignores empty spans.
    fn add_pos_span(&mut self, start: BufferPos, end: BufferPos, prop: RenderProperty) {
        if start < end {
            self.by_pos.push((Span::new(start, end), prop));
        }
    }

    /// Build final properties spans
    pub(super) fn build(self) -> Vec<(Span<BufferPos>, RenderProperty)> {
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

        let (translated, untranslatable) = point_buf.translate();

        // If positions were skipped, some spans may not have been
        // translated. Check the calls to report_cell and
        // report_line_end.
        assert!(
            untranslatable.is_empty(),
            "Untranslatable: {untranslatable:?}"
        );
        buf.extend(translated.into_iter().filter(|(span, _)| !span.is_empty()));

        buf
    }
}

/// Apply the text properties defined in `span` on the current buffer.
pub(super) fn set_text_properties(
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
        RenderProperty::Toggle(ToggleProperty::Prompt) => {
            env.call(
                put_text_property,
                (start, end, category_sym, category_prompt),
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::types::Scrolline;

    const DEFAULT_FG: Color = Color::Named(NamedColor::Foreground);
    const DEFAULT_BG: Color = Color::Named(NamedColor::Background);
    const RED: Color = Color::Named(NamedColor::Red);
    const GREEN: Color = Color::Named(NamedColor::Green);
    const BLUE: Color = Color::Named(NamedColor::Blue);
    const YELLOW: Color = Color::Named(NamedColor::Yellow);

    fn sort_key(
        item: &(Span<BufferPos>, RenderProperty),
    ) -> (BufferPos, Option<BufferPos>, String) {
        (
            *item.0.start(),
            item.0.end().copied(),
            format!("{:?}", item.1),
        )
    }

    fn assert_spans_eq(
        mut expected: Vec<(Span<BufferPos>, RenderProperty)>,
        mut actual: Vec<(Span<BufferPos>, RenderProperty)>,
    ) {
        expected.sort_by_key(sort_key);
        actual.sort_by_key(sort_key);
        assert_eq!(expected, actual);
    }

    fn link(uri: &str) -> Hyperlink {
        Hyperlink::new(None::<String>, uri.to_string())
    }

    fn default_spans(origin: BufferPos) -> Vec<(Span<BufferPos>, RenderProperty)> {
        vec![
            (Span::open(origin), RenderProperty::Fg(DEFAULT_FG)),
            (Span::open(origin), RenderProperty::Bg(DEFAULT_BG)),
        ]
    }

    #[test]
    fn empty() {
        let tracker = PropertyTracker::new(BufferPos(10), ToggleProperty::ON_TERMINAL);

        let spans = tracker.build();

        assert_spans_eq(default_spans(BufferPos(10)), spans);
    }

    #[test]
    fn fg_at_origin() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_fg(BufferPos(1), RED);
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (Span::open(BufferPos(1)), RenderProperty::Fg(RED)),
                (Span::open(BufferPos(1)), RenderProperty::Bg(DEFAULT_BG)),
            ],
            spans,
        );
    }

    #[test]
    fn fg_changes() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_fg(BufferPos(5), RED);
        tracker.set_fg(BufferPos(10), BLUE);
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (
                    Span::new(BufferPos(1), BufferPos(5)),
                    RenderProperty::Fg(DEFAULT_FG),
                ),
                (
                    Span::new(BufferPos(5), BufferPos(10)),
                    RenderProperty::Fg(RED),
                ),
                (Span::open(BufferPos(10)), RenderProperty::Fg(BLUE)),
                (Span::open(BufferPos(1)), RenderProperty::Bg(DEFAULT_BG)),
            ],
            spans,
        );
    }

    #[test]
    fn fg_same_color() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_fg(BufferPos(5), RED);
        tracker.set_fg(BufferPos(8), RED);
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (
                    Span::new(BufferPos(1), BufferPos(5)),
                    RenderProperty::Fg(DEFAULT_FG),
                ),
                (Span::open(BufferPos(5)), RenderProperty::Fg(RED)),
                (Span::open(BufferPos(1)), RenderProperty::Bg(DEFAULT_BG)),
            ],
            spans,
        );
    }

    #[test]
    fn fg_changed_twice_at_same_pos() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_fg(BufferPos(5), RED);
        tracker.set_fg(BufferPos(5), BLUE);
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (
                    Span::new(BufferPos(1), BufferPos(5)),
                    RenderProperty::Fg(DEFAULT_FG),
                ),
                (Span::open(BufferPos(5)), RenderProperty::Fg(BLUE)),
                (Span::open(BufferPos(1)), RenderProperty::Bg(DEFAULT_BG)),
            ],
            spans,
        );
    }

    #[test]
    fn bg_at_origin() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_bg(BufferPos(1), GREEN);
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (Span::open(BufferPos(1)), RenderProperty::Fg(DEFAULT_FG)),
                (Span::open(BufferPos(1)), RenderProperty::Bg(GREEN)),
            ],
            spans,
        );
    }

    #[test]
    fn bg_changes() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_bg(BufferPos(3), GREEN);
        tracker.set_bg(BufferPos(7), YELLOW);
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (Span::open(BufferPos(1)), RenderProperty::Fg(DEFAULT_FG)),
                (
                    Span::new(BufferPos(1), BufferPos(3)),
                    RenderProperty::Bg(DEFAULT_BG),
                ),
                (
                    Span::new(BufferPos(3), BufferPos(7)),
                    RenderProperty::Bg(GREEN),
                ),
                (Span::open(BufferPos(7)), RenderProperty::Bg(YELLOW)),
            ],
            spans,
        );
    }

    #[test]
    fn bg_same_color() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_bg(BufferPos(3), GREEN);
        tracker.set_bg(BufferPos(6), GREEN);
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (Span::open(BufferPos(1)), RenderProperty::Fg(DEFAULT_FG)),
                (
                    Span::new(BufferPos(1), BufferPos(3)),
                    RenderProperty::Bg(DEFAULT_BG),
                ),
                (Span::open(BufferPos(3)), RenderProperty::Bg(GREEN)),
            ],
            spans,
        );
    }

    #[test]
    fn bg_changed_twice_at_same_pos() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_bg(BufferPos(3), GREEN);
        tracker.set_bg(BufferPos(3), YELLOW);
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (Span::open(BufferPos(1)), RenderProperty::Fg(DEFAULT_FG)),
                (
                    Span::new(BufferPos(1), BufferPos(3)),
                    RenderProperty::Bg(DEFAULT_BG),
                ),
                (Span::open(BufferPos(3)), RenderProperty::Bg(YELLOW)),
            ],
            spans,
        );
    }

    #[test]
    fn link_open_at_end() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let url = link("https://example.com");

        tracker.set_link(BufferPos(5), Some(url.clone()));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((Span::open(BufferPos(5)), RenderProperty::Link(url)));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn link_closed() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let url = link("https://example.com");

        tracker.set_link(BufferPos(5), Some(url.clone()));
        tracker.set_link(BufferPos(10), None);
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(5), BufferPos(10)),
            RenderProperty::Link(url),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn same_link() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let url = link("https://example.com");

        tracker.set_link(BufferPos(5), Some(url.clone()));
        tracker.set_link(BufferPos(8), Some(url.clone()));
        tracker.set_link(BufferPos(10), None);
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(5), BufferPos(10)),
            RenderProperty::Link(url),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn different_links() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let url1 = link("https://example.com/1");
        let url2 = link("https://example.com/2");

        tracker.set_link(BufferPos(5), Some(url1.clone()));
        tracker.set_link(BufferPos(8), Some(url2.clone()));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(5), BufferPos(8)),
            RenderProperty::Link(url1),
        ));
        expected.push((Span::open(BufferPos(8)), RenderProperty::Link(url2)));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn link_cleared_at_same_pos() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_link(BufferPos(5), Some(link("https://example.com")));
        tracker.set_link(BufferPos(5), None);
        let spans = tracker.build();

        assert_spans_eq(default_spans(BufferPos(1)), spans);
    }

    #[test]
    fn link_replaced_at_same_pos() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let url2 = link("https://example.com/2");

        tracker.set_link(BufferPos(5), Some(link("https://example.com/1")));
        tracker.set_link(BufferPos(5), Some(url2.clone()));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((Span::open(BufferPos(5)), RenderProperty::Link(url2)));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn toggle_set_at_end() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_toggle(BufferPos(4), ToggleProperty::Bold, true);
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::open(BufferPos(4)),
            RenderProperty::Toggle(ToggleProperty::Bold),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn toggle() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_toggle(BufferPos(4), ToggleProperty::Bold, true);
        tracker.set_toggle(BufferPos(9), ToggleProperty::Bold, false);
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(4), BufferPos(9)),
            RenderProperty::Toggle(ToggleProperty::Bold),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn toggle_with_redundant_calls() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_toggle(BufferPos(2), ToggleProperty::Bold, false);
        tracker.set_toggle(BufferPos(4), ToggleProperty::Bold, true);
        tracker.set_toggle(BufferPos(6), ToggleProperty::Bold, true);
        tracker.set_toggle(BufferPos(9), ToggleProperty::Bold, false);
        tracker.set_toggle(BufferPos(12), ToggleProperty::Bold, false);
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(4), BufferPos(9)),
            RenderProperty::Toggle(ToggleProperty::Bold),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn toggle_reopened() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_toggle(BufferPos(2), ToggleProperty::Italic, true);
        tracker.set_toggle(BufferPos(5), ToggleProperty::Italic, false);
        tracker.set_toggle(BufferPos(8), ToggleProperty::Italic, true);
        tracker.set_toggle(BufferPos(10), ToggleProperty::Italic, false);
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(2), BufferPos(5)),
            RenderProperty::Toggle(ToggleProperty::Italic),
        ));
        expected.push((
            Span::new(BufferPos(8), BufferPos(10)),
            RenderProperty::Toggle(ToggleProperty::Italic),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn multiple_overlapping_toggles() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_toggle(BufferPos(2), ToggleProperty::Bold, true);
        tracker.set_toggle(BufferPos(4), ToggleProperty::Italic, true);
        tracker.set_toggle(BufferPos(8), ToggleProperty::Bold, false);
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(2), BufferPos(8)),
            RenderProperty::Toggle(ToggleProperty::Bold),
        ));
        expected.push((
            Span::open(BufferPos(4)),
            RenderProperty::Toggle(ToggleProperty::Italic),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn toggle_disabled_at_same_pos() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.set_toggle(BufferPos(5), ToggleProperty::Bold, true);
        tracker.set_toggle(BufferPos(5), ToggleProperty::Bold, false);
        let spans = tracker.build();

        assert_spans_eq(default_spans(BufferPos(1)), spans);
    }

    #[test]
    fn add_align_to() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.add_align_to(BufferPos(3), BufferPos(4), Column(5));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(3), BufferPos(4)),
            RenderProperty::AlignTo(Column(5)),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn add_wrap_line() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);

        tracker.add_wrap_line(BufferPos(10), BufferPos(11));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(10), BufferPos(11)),
            RenderProperty::Wrapline,
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn add_col_span() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let cell = Cell::default();
        tracker.add_col_span(Line(0), Column(0), Column(2), ToggleProperty::Indent);

        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&cell, Point::new(Line(0), Column(1)), BufferPos(3));
        tracker.report_cell(&cell, Point::new(Line(0), Column(2)), BufferPos(4));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(1), BufferPos(4)),
            RenderProperty::Toggle(ToggleProperty::Indent),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn add_col_span_translated_using_report_line_end() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let cell = Cell::default();
        tracker.add_col_span(Line(0), Column(1), Column(3), ToggleProperty::RightPrompt);

        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&cell, Point::new(Line(0), Column(1)), BufferPos(2));
        tracker.report_cell(&cell, Point::new(Line(0), Column(2)), BufferPos(3));
        tracker.report_line_end(None, Point::new(Line(0), Column(3)), BufferPos(4));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(2), BufferPos(4)),
            RenderProperty::Toggle(ToggleProperty::RightPrompt),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn add_col_span_multiple_lines() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let cell = Cell::default();
        tracker.add_col_span(Line(0), Column(0), Column(2), ToggleProperty::Indent);
        tracker.add_col_span(Line(1), Column(1), Column(3), ToggleProperty::RightPrompt);

        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&cell, Point::new(Line(0), Column(1)), BufferPos(2));
        tracker.report_line_end(None, Point::new(Line(0), Column(2)), BufferPos(3));
        tracker.report_cell(&cell, Point::new(Line(1), Column(0)), BufferPos(4));
        tracker.report_cell(&cell, Point::new(Line(1), Column(1)), BufferPos(5));
        tracker.report_cell(&cell, Point::new(Line(1), Column(2)), BufferPos(6));
        tracker.report_line_end(None, Point::new(Line(1), Column(3)), BufferPos(7));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(1), BufferPos(3)),
            RenderProperty::Toggle(ToggleProperty::Indent),
        ));
        expected.push((
            Span::new(BufferPos(5), BufferPos(7)),
            RenderProperty::Toggle(ToggleProperty::RightPrompt),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn add_col_span_collapsing_to_empty_span_is_skipped() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let cell = Cell::default();
        tracker.add_col_span(Line(0), Column(0), Column(1), ToggleProperty::Indent);

        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_line_end(None, Point::new(Line(0), Column(1)), BufferPos(1));
        let spans = tracker.build();

        assert_spans_eq(default_spans(BufferPos(1)), spans);
    }

    #[test]
    #[should_panic(expected = "Untranslatable")]
    fn add_col_span_untranslatable_panics() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        tracker.add_col_span(Line(0), Column(0), Column(3), ToggleProperty::Indent);

        tracker.build();
    }

    #[test]
    fn report_cell() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let url = link("https://example.com");
        let mut styled = Cell::default();
        styled.fg = RED;
        styled.bg = BLUE;
        styled.flags = Flags::BOLD | Flags::ITALIC | Flags::UNDERLINE | Flags::INVERSE;
        styled.set_hyperlink(Some(url.clone()));
        let plain = Cell::default();

        tracker.report_cell(&styled, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&plain, Point::new(Line(0), Column(1)), BufferPos(2));
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (
                    Span::new(BufferPos(1), BufferPos(2)),
                    RenderProperty::Fg(RED),
                ),
                (Span::open(BufferPos(2)), RenderProperty::Fg(DEFAULT_FG)),
                (
                    Span::new(BufferPos(1), BufferPos(2)),
                    RenderProperty::Bg(BLUE),
                ),
                (Span::open(BufferPos(2)), RenderProperty::Bg(DEFAULT_BG)),
                (
                    Span::new(BufferPos(1), BufferPos(2)),
                    RenderProperty::Link(url),
                ),
                (
                    Span::new(BufferPos(1), BufferPos(2)),
                    RenderProperty::Toggle(ToggleProperty::Bold),
                ),
                (
                    Span::new(BufferPos(1), BufferPos(2)),
                    RenderProperty::Toggle(ToggleProperty::Italic),
                ),
                (
                    Span::new(BufferPos(1), BufferPos(2)),
                    RenderProperty::Toggle(ToggleProperty::Underline),
                ),
                (
                    Span::new(BufferPos(1), BufferPos(2)),
                    RenderProperty::Toggle(ToggleProperty::Inverse),
                ),
            ],
            spans,
        );
    }

    #[test]
    fn report_cell_respects_configured_toggles() {
        let mut tracker = PropertyTracker::new(BufferPos(1), &[ToggleProperty::Bold]);
        let mut cell = Cell::default();
        cell.flags = Flags::BOLD | Flags::ITALIC | Flags::UNDERLINE | Flags::INVERSE;

        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::open(BufferPos(1)),
            RenderProperty::Toggle(ToggleProperty::Bold),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn report_line_end_with_cell() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let mut styled = Cell::default();
        styled.fg = RED;
        styled.flags = Flags::BOLD;
        let plain = Cell::default();

        tracker.report_cell(&styled, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_line_end(Some(&plain), Point::new(Line(0), Column(1)), BufferPos(2));
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (
                    Span::new(BufferPos(1), BufferPos(2)),
                    RenderProperty::Fg(RED),
                ),
                (Span::open(BufferPos(2)), RenderProperty::Fg(DEFAULT_FG)),
                (Span::open(BufferPos(1)), RenderProperty::Bg(DEFAULT_BG)),
                (
                    Span::new(BufferPos(1), BufferPos(2)),
                    RenderProperty::Toggle(ToggleProperty::Bold),
                ),
            ],
            spans,
        );
    }

    #[test]
    fn report_line_end_without_cell() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let mut styled = Cell::default();
        styled.fg = RED;
        styled.flags = Flags::BOLD;

        tracker.report_cell(&styled, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_line_end(None, Point::new(Line(0), Column(1)), BufferPos(2));
        let spans = tracker.build();

        assert_spans_eq(
            vec![
                (Span::open(BufferPos(1)), RenderProperty::Fg(RED)),
                (Span::open(BufferPos(1)), RenderProperty::Bg(DEFAULT_BG)),
                (
                    Span::open(BufferPos(1)),
                    RenderProperty::Toggle(ToggleProperty::Bold),
                ),
            ],
            spans,
        );
    }

    #[test]
    fn report_cell_ignores_non_flag_toggles() {
        let mut tracker = PropertyTracker::new(
            BufferPos(1),
            &[
                ToggleProperty::Indent,
                ToggleProperty::Prompt,
                ToggleProperty::RightPrompt,
            ],
        );
        let mut cell = Cell::default();
        cell.flags = Flags::all();

        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        let spans = tracker.build();

        assert_spans_eq(default_spans(BufferPos(1)), spans);
    }

    #[test]
    fn add_scrollpoint_spans_for_line_within_line() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let mut tree = SpanTree::new();
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(5), Column(0)),
                ScrollPoint::new(Scrolline(5), Column(2)),
            ),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        );
        let cell = Cell::default();

        tracker.add_scrollpoint_spans_for_line(
            &tree,
            ScrollPoint::bol(Scrolline(5)),
            Line(0),
            Column(3),
        );
        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&cell, Point::new(Line(0), Column(1)), BufferPos(3));
        tracker.report_cell(&cell, Point::new(Line(0), Column(2)), BufferPos(4));
        tracker.report_line_end(None, Point::new(Line(0), Column(3)), BufferPos(5));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(1), BufferPos(4)),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn add_scrollpoint_spans_for_line_ignores_out_of_range() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let mut tree = SpanTree::new();
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(4), Column(0)),
                ScrollPoint::new(Scrolline(4), Column(3)),
            ),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        );
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(5), Column(0)),
                ScrollPoint::new(Scrolline(5), Column(2)),
            ),
            RenderProperty::Toggle(ToggleProperty::Indent),
        );
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(5), Column(5)),
                ScrollPoint::new(Scrolline(5), Column(8)),
            ),
            RenderProperty::Toggle(ToggleProperty::RightPrompt),
        );
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(6), Column(0)),
                ScrollPoint::new(Scrolline(6), Column(3)),
            ),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        );
        let cell = Cell::default();

        tracker.add_scrollpoint_spans_for_line(
            &tree,
            ScrollPoint::new(Scrolline(5), Column(2)),
            Line(0),
            Column(3),
        );
        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&cell, Point::new(Line(0), Column(1)), BufferPos(2));
        tracker.report_cell(&cell, Point::new(Line(0), Column(2)), BufferPos(3));
        tracker.report_line_end(None, Point::new(Line(0), Column(3)), BufferPos(4));
        let spans = tracker.build();

        assert_spans_eq(default_spans(BufferPos(1)), spans);
    }

    #[test]
    fn add_scrollpoint_spans_for_line_empty_line() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let mut tree = SpanTree::new();
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(5), Column(0)),
                ScrollPoint::new(Scrolline(5), Column(3)),
            ),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        );

        tracker.add_scrollpoint_spans_for_line(
            &tree,
            ScrollPoint::bol(Scrolline(5)),
            Line(0),
            Column(0),
        );
        let spans = tracker.build();

        assert_spans_eq(default_spans(BufferPos(1)), spans);
    }

    #[test]
    fn add_scrollpoint_spans_for_line_trims_to_line_bounds() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let mut tree = SpanTree::new();
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(4), Column(2)),
                ScrollPoint::new(Scrolline(5), Column(2)),
            ),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        );
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(5), Column(1)),
                ScrollPoint::new(Scrolline(6), Column(0)),
            ),
            RenderProperty::Toggle(ToggleProperty::Bold),
        );
        let cell = Cell::default();

        tracker.add_scrollpoint_spans_for_line(
            &tree,
            ScrollPoint::bol(Scrolline(5)),
            Line(0),
            Column(3),
        );
        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&cell, Point::new(Line(0), Column(1)), BufferPos(2));
        tracker.report_cell(&cell, Point::new(Line(0), Column(2)), BufferPos(3));
        tracker.report_line_end(None, Point::new(Line(0), Column(3)), BufferPos(4));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(1), BufferPos(3)),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        ));
        expected.push((
            Span::new(BufferPos(2), BufferPos(4)),
            RenderProperty::Toggle(ToggleProperty::Bold),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn add_scrollpoint_spans_for_line_open_span() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let mut tree = SpanTree::new();
        tree.insert(
            Span::open(ScrollPoint::new(Scrolline(5), Column(1))),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        );
        let cell = Cell::default();

        tracker.add_scrollpoint_spans_for_line(
            &tree,
            ScrollPoint::bol(Scrolline(5)),
            Line(0),
            Column(3),
        );
        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&cell, Point::new(Line(0), Column(1)), BufferPos(2));
        tracker.report_cell(&cell, Point::new(Line(0), Column(2)), BufferPos(3));
        tracker.report_line_end(None, Point::new(Line(0), Column(3)), BufferPos(4));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(2), BufferPos(4)),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn add_scrollpoint_spans_for_line_wrapped_line() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let mut tree = SpanTree::new();
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(5), Column(1)),
                ScrollPoint::new(Scrolline(5), Column(5)),
            ),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        );
        let cell = Cell::default();

        tracker.add_scrollpoint_spans_for_line(
            &tree,
            ScrollPoint::new(Scrolline(5), Column(0)),
            Line(0),
            Column(3),
        );
        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&cell, Point::new(Line(0), Column(1)), BufferPos(2));
        tracker.report_cell(&cell, Point::new(Line(0), Column(2)), BufferPos(3));
        tracker.report_line_end(None, Point::new(Line(0), Column(3)), BufferPos(4));

        tracker.add_scrollpoint_spans_for_line(
            &tree,
            ScrollPoint::new(Scrolline(5), Column(3)),
            Line(1),
            Column(3),
        );
        tracker.report_cell(&cell, Point::new(Line(1), Column(0)), BufferPos(5));
        tracker.report_cell(&cell, Point::new(Line(1), Column(1)), BufferPos(6));
        tracker.report_cell(&cell, Point::new(Line(1), Column(2)), BufferPos(7));
        tracker.report_line_end(None, Point::new(Line(1), Column(3)), BufferPos(8));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(2), BufferPos(4)),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        ));
        expected.push((
            Span::new(BufferPos(5), BufferPos(7)),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        ));
        assert_spans_eq(expected, spans);
    }

    #[test]
    fn add_scrollpoint_spans_for_line_multiple_overlapping_spans() {
        let mut tracker = PropertyTracker::new(BufferPos(1), ToggleProperty::ON_TERMINAL);
        let mut tree = SpanTree::new();
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(5), Column(0)),
                ScrollPoint::new(Scrolline(5), Column(3)),
            ),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        );
        tree.insert(
            Span::new(
                ScrollPoint::new(Scrolline(5), Column(1)),
                ScrollPoint::new(Scrolline(5), Column(2)),
            ),
            RenderProperty::Fg(RED),
        );
        let cell = Cell::default();

        tracker.add_scrollpoint_spans_for_line(
            &tree,
            ScrollPoint::bol(Scrolline(5)),
            Line(0),
            Column(3),
        );
        tracker.report_cell(&cell, Point::new(Line(0), Column(0)), BufferPos(1));
        tracker.report_cell(&cell, Point::new(Line(0), Column(1)), BufferPos(2));
        tracker.report_cell(&cell, Point::new(Line(0), Column(2)), BufferPos(3));
        tracker.report_line_end(None, Point::new(Line(0), Column(3)), BufferPos(4));
        let spans = tracker.build();

        let mut expected = default_spans(BufferPos(1));
        expected.push((
            Span::new(BufferPos(1), BufferPos(4)),
            RenderProperty::Toggle(ToggleProperty::Prompt),
        ));
        expected.push((
            Span::new(BufferPos(2), BufferPos(3)),
            RenderProperty::Fg(RED),
        ));
        assert_spans_eq(expected, spans);
    }
}
