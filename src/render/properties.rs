use crate::color;
use crate::span::{Span, SpanTranslator};
use crate::types::BufferPos;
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
    category_right_prompt => "mistty--category-right-prompt"
    category_right_prompt_start => "mistty--category-right-prompt-start"
}

/// Cell or text properties.
#[derive(Debug)]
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
            ToggleProperty::Indent | ToggleProperty::RightPrompt => None,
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

    /// Add a toggle property spanning the given column range on a single line.
    pub(super) fn add_col_span(
        &mut self,
        line: Line,
        start: Column,
        end: Column,
        property: ToggleProperty,
    ) {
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
    pub(super) fn set_toggle(&mut self, pos: BufferPos, toggle: ToggleProperty, is_set: bool) {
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
    pub(super) fn add_align_to(&mut self, start: BufferPos, end: BufferPos, col: Column) {
        self.by_pos
            .push((Span::new(start, end), RenderProperty::AlignTo(col)));
    }

    /// Mark a newline character as a wrap line.
    pub(super) fn add_wrap_line(&mut self, start: BufferPos, end: BufferPos) {
        self.by_pos
            .push((Span::new(start, end), RenderProperty::Wrapline));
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
