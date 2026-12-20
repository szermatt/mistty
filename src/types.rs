use alacritty_terminal::index::{Column, Line};
use emacs::{Env, IntoLisp, Result};
use std::{
    cmp::Ordering,
    fmt,
    ops::{Add, AddAssign, Sub, SubAssign},
};

emacs::use_functions! {
    point_func => "point"
    point_max_func => "point-max"
    point_min_func => "point-min"
    pos_bol_func => "pos-bol"
}

/// Newtype that represents an Emacs buffer position.
///
/// This is a char number inside of an Emacs buffer, starting at 1.
///
/// To work with buffer pos, get a position from Emacs Lisp, usually
/// with BufferPos::point(), then add or subtract character count from
/// it. To obtain character count from a string, do
/// `str.chars().cout`.
#[derive(Debug, Copy, Clone, Eq, PartialEq, Default, Ord, PartialOrd)]
pub(crate) struct BufferPos(pub(crate) i32);

impl BufferPos {
    /// Return the position of the point in the current buffer.
    pub(crate) fn point(env: &Env) -> Result<Self> {
        Ok(BufferPos(env.call(point_func, [])?.into_rust()?))
    }

    /// Return the highest valid position of the point.
    pub(crate) fn point_max(env: &Env) -> Result<Self> {
        Ok(BufferPos(env.call(point_max_func, [])?.into_rust()?))
    }

    /// Return the beginning-of-line position of the give line.
    ///
    /// `line` is relative to the current buffer, `Line(0)` returns
    /// the beginning of the current line.
    pub(crate) fn bol(env: &Env, line: Line) -> Result<Self> {
        Ok(BufferPos(
            env.call(pos_bol_func, (line.0 + 1,))?.into_rust()?,
        ))
    }
}
impl fmt::Display for BufferPos {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

impl From<usize> for BufferPos {
    fn from(source: usize) -> Self {
        Self(source as i32)
    }
}

impl Add<usize> for BufferPos {
    type Output = BufferPos;

    #[inline]
    fn add(self, rhs: usize) -> BufferPos {
        BufferPos(self.0 + rhs as i32)
    }
}

impl AddAssign<usize> for BufferPos {
    #[inline]
    fn add_assign(&mut self, rhs: usize) {
        self.0 += rhs as i32;
    }
}

impl Sub<BufferPos> for BufferPos {
    type Output = i32;

    #[inline]
    fn sub(self, rhs: BufferPos) -> i32 {
        self.0 - rhs.0
    }
}

impl Sub<usize> for BufferPos {
    type Output = BufferPos;

    #[inline]
    fn sub(self, rhs: usize) -> BufferPos {
        BufferPos(self.0 - rhs as i32)
    }
}

impl SubAssign<usize> for BufferPos {
    #[inline]
    fn sub_assign(&mut self, rhs: usize) {
        self.0 -= rhs as i32;
    }
}

impl PartialOrd<usize> for BufferPos {
    #[inline]
    fn partial_cmp(&self, other: &usize) -> Option<Ordering> {
        self.0.partial_cmp(&(*other as i32))
    }
}

impl PartialEq<usize> for BufferPos {
    #[inline]
    fn eq(&self, other: &usize) -> bool {
        self.0.eq(&(*other as i32))
    }
}

impl<'e> IntoLisp<'e> for &BufferPos {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<emacs::Value<'e>> {
        self.0.into_lisp(env)
    }
}

impl<'e> IntoLisp<'e> for BufferPos {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<emacs::Value<'e>> {
        self.0.into_lisp(env)
    }
}

/// Absolute scrolline number.
///
/// When writing a line on a that is larger than the terminal width,
/// that line will be displayed over several lines on the terminal.
/// When the terminal is resized, the line is redrawn and may take up
/// fewer or more lines on the terminal.
///
/// In this project, the full, logical line is called a *scrolline*.
/// The lines displayed on the terminal are called *terminal lines*.
/// When rendering a large scrolline on a terminal, the terminal will
/// add *fake newlines*, that is '\n' with the text property
/// term-line-wrap set. A scrolline ends with a *real newline*, a
/// '\n' not marked with the text property term-line-wrap.
///
/// As the terminal moves down, scrollines enter the scrollback area
/// and fake newlines are removed, letting Emacs render them normally.
///
/// Scrolline numbering is absolute, that is, the number doesn't
/// change as the buffer is truncated.

#[derive(Debug, Copy, Clone, Eq, PartialEq, Default, Ord, PartialOrd)]
pub(crate) struct Scrolline(pub(crate) usize);

impl fmt::Display for Scrolline {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.0)
    }
}

impl From<usize> for Scrolline {
    fn from(source: usize) -> Self {
        Self(source)
    }
}

impl Add<usize> for Scrolline {
    type Output = Scrolline;

    #[inline]
    fn add(self, rhs: usize) -> Scrolline {
        Scrolline(self.0 + rhs)
    }
}

impl AddAssign<usize> for Scrolline {
    #[inline]
    fn add_assign(&mut self, rhs: usize) {
        self.0 += rhs;
    }
}

impl Sub<usize> for Scrolline {
    type Output = Scrolline;

    #[inline]
    fn sub(self, rhs: usize) -> Scrolline {
        Scrolline(self.0 - rhs)
    }
}

impl Sub<Scrolline> for Scrolline {
    type Output = usize;

    #[inline]
    fn sub(self, rhs: Scrolline) -> usize {
        self.0 - rhs.0
    }
}

impl SubAssign<usize> for Scrolline {
    #[inline]
    fn sub_assign(&mut self, rhs: usize) {
        self.0 -= rhs;
    }
}

impl PartialOrd<usize> for Scrolline {
    #[inline]
    fn partial_cmp(&self, other: &usize) -> Option<Ordering> {
        self.0.partial_cmp(other)
    }
}

impl PartialEq<usize> for Scrolline {
    #[inline]
    fn eq(&self, other: &usize) -> bool {
        self.0.eq(other)
    }
}

impl<'e> IntoLisp<'e> for &Scrolline {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<emacs::Value<'e>> {
        self.0.into_lisp(env)
    }
}

impl<'e> IntoLisp<'e> for Scrolline {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<emacs::Value<'e>> {
        self.0.into_lisp(env)
    }
}

/// A point specified by scrolline and column.
///
/// The column number may be larger than the terminal width.
#[derive(Debug, Clone, Eq, PartialEq, Ord, PartialOrd, Copy)]
pub(crate) struct ScrollPoint {
    pub(crate) line: Scrolline,
    pub(crate) col: Column,
}

impl ScrollPoint {
    /// Build a point.
    pub(crate) fn new(line: Scrolline, col: Column) -> Self {
        ScrollPoint { line, col }
    }

    /// ScrollPoint at the beginning of a line
    pub(crate) fn bol(line: Scrolline) -> Self {
        ScrollPoint {
            line,
            col: Column(0),
        }
    }

    /// Turn this point into a tuple.
    pub(crate) fn explode(self) -> (Scrolline, Column) {
        let Self { line, col } = self;

        (line, col)
    }

    /// Return a new instance pointing to the beginning of the current line
    pub(crate) fn at_bol(&self) -> Self {
        Self::bol(self.line)
    }
}

impl<'e> IntoLisp<'e> for &ScrollPoint {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<emacs::Value<'e>> {
        env.cons(self.line.into_lisp(env)?, self.col.into_lisp(env)?)
    }
}

impl<'e> IntoLisp<'e> for ScrollPoint {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<emacs::Value<'e>> {
        IntoLisp::into_lisp(&self, env)
    }
}

impl Add<Column> for ScrollPoint {
    type Output = ScrollPoint;

    #[inline]
    fn add(self, rhs: Column) -> ScrollPoint {
        ScrollPoint::new(self.line, self.col + rhs)
    }
}

impl AddAssign<Column> for ScrollPoint {
    #[inline]
    fn add_assign(&mut self, rhs: Column) {
        self.col += rhs;
    }
}
