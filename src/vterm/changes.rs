use crate::types::Scrolline;
use crate::vterm::prompt::PromptChange;
use alacritty_terminal::term::TermMode;
use emacs::{Env, IntoLisp, Result, Value};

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
}

/// Changes reported by [crate::vterm::VTerm::collect_changes].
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
    /// [crate::vterm::VTerm::track_modifications_above].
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

/// Collects terminal state changes and mode diffs to report to Emacs.
pub(super) struct ChangeCollector {
    /// Changes to return to the next call to [ChangeCollector::collect].
    changes: Vec<VTermChange>,

    /// Terminal mode at the time of the last call to [ChangeCollector::collect].
    last_collected_mode: TermMode,
}

impl ChangeCollector {
    pub(super) fn new() -> Self {
        Self {
            changes: vec![],
            last_collected_mode: TermMode::default(),
        }
    }

    /// Record a change to report to the next call to [ChangeCollector::collect].
    pub(super) fn record(&mut self, change: VTermChange) {
        self.changes.push(change);
    }

    /// Collect mode changes and recorded changes since the last call.
    pub(super) fn collect(&mut self, current_mode: TermMode) -> Vec<VTermChange> {
        let mut changes = self.collect_mode_changes(current_mode);
        changes.append(&mut self.changes);

        changes
    }

    /// Report changes to [TermMode] since the last call.
    pub(super) fn collect_mode_changes(&mut self, mode: TermMode) -> Vec<VTermChange> {
        let before = self.last_collected_mode;
        self.last_collected_mode = mode;

        mode_diff(before, mode)
    }
}

/// Report current terminal modes as [VTermChange] that can be turned into an alist.
///
/// The result is a subset of what [ChangeCollector::collect] returns.
pub(super) fn mode_alist(mode: TermMode) -> Vec<VTermChange> {
    mode_diff(TermMode::NONE, mode)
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::vterm::testing::Fixture;

    fn collect_mode_changes(fixture: &mut Fixture) -> Vec<VTermChange> {
        let mode = *fixture.vterm.screen().mode();
        fixture.vterm.changes.collect_mode_changes(mode)
    }

    #[test]
    fn collect_mode_changes_kkp() {
        let mut fixture = Fixture::setup(10, 3);
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[>1u");
        assert_eq!(
            vec![VTermChange::KittyKeyboard(true)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[>8u");
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[<u");
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[<u");
        assert_eq!(
            vec![VTermChange::KittyKeyboard(false)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );
    }

    #[test]
    fn collect_mode_changes_bracketed_paste() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.process_bytes(b"\x1b[?2004h");
        assert_eq!(
            vec![VTermChange::BracketedPaste(true)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?2004l");
        assert_eq!(
            vec![VTermChange::BracketedPaste(false)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );
    }

    #[test]
    fn collect_mode_changes_fullscreen() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.process_bytes(b"\x1b[?1049h");
        assert_eq!(
            vec![VTermChange::Fullscreen(true)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?1049l");
        assert_eq!(
            vec![VTermChange::Fullscreen(false)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );
    }

    #[test]
    fn collect_mode_changes_mouse() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.process_bytes(b"\x1b[?1000h");
        assert_eq!(
            vec![VTermChange::Mouse(MouseMode::Click)],
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?1002h");
        assert_eq!(
            vec![VTermChange::Mouse(MouseMode::Drag)],
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?1003h");
        assert_eq!(
            vec![VTermChange::Mouse(MouseMode::Motion)],
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?1003l");
        assert_eq!(
            vec![VTermChange::Mouse(MouseMode::Off)],
            collect_mode_changes(&mut fixture)
        );
    }

    #[test]
    fn collect_mode_changes_show_cursor() {
        let mut fixture = Fixture::setup(10, 3);

        // Cursor is shown by default; enabling it again produces no change.
        fixture.process_bytes(b"\x1b[?25h");
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?25l");
        assert_eq!(
            vec![VTermChange::ShowCursor(false)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?25h");
        assert_eq!(
            vec![VTermChange::ShowCursor(true)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );
    }

    #[test]
    fn collect_mode_changes_app_cursor() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.process_bytes(b"\x1b[?1h");
        assert_eq!(
            vec![VTermChange::AppCursor(true)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?1l");
        assert_eq!(
            vec![VTermChange::AppCursor(false)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );
    }

    #[test]
    fn collect_mode_changes_app_keypad() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.process_bytes(b"\x1b=");
        assert_eq!(
            vec![VTermChange::AppKeypad(true)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b>");
        assert_eq!(
            vec![VTermChange::AppKeypad(false)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );
    }

    #[test]
    fn collect_mode_changes_report_focus() {
        let mut fixture = Fixture::setup(10, 3);

        fixture.process_bytes(b"\x1b[?1004l");
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?1004h");
        assert_eq!(
            vec![VTermChange::ReportFocus(true)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );

        fixture.process_bytes(b"\x1b[?1004l");
        assert_eq!(
            vec![VTermChange::ReportFocus(false)],
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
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
            collect_mode_changes(&mut fixture)
        );
        assert_eq!(
            Vec::<VTermChange>::new(),
            collect_mode_changes(&mut fixture)
        );
    }
}
