use crate::decode;

/// Handler for the parser to forward OSC 133 commands to.
///
/// This makes it possible to implement support for [Semantic Prompt].
///
/// [Semantic Prompt]: https://gitlab.freedesktop.org/Per_Bothner/specifications/blob/master/proposals/semantic-prompts.md
pub(crate) trait Osc133Handler {
    /// Create a new prompt on a fresh line (OSC 133 commands `A` or
    /// `N`).
    ///
    /// This marks the start of a Semantic Prompt and is typically
    /// followed by calls to `user_input_start`, `prompt_start`,
    /// `command_start` and `command_finished`.
    fn new_prompt(&mut self, _options: &NewPromptOptions);

    /// Explicitly mark the start of a prompt (OSC 133 command `P`).
    ///
    /// This is typically only used for marking right prompts, as
    /// `new_prompt` implicitly marks the start of a prompt.
    fn mark_prompt_start(&mut self, _kind: Option<PromptKind>);

    /// Mark the start of the command the user types, after a prompt
    /// (OSC 133 command `B`).
    fn user_input_start(&mut self);

    /// Report command started and mark the start of its output (OSC 133
    /// command `C`).
    fn command_start(&mut self, _cmdline: Option<String>);

    /// Report command finished and make the end of its output (OSC
    /// 133 command `D`).
    fn command_finished(&mut self, _exit_code: Option<i32>);
}

/// Options for OSC 133 commands `A` or `N`.
#[derive(Debug, Eq, PartialEq, Default, Clone)]
pub(crate) struct NewPromptOptions {
    /// Identifies the kind of prompts.
    pub(crate) kind: Option<PromptKind>,

    /// Specifies how to move the cursor when the user clicks on the prompt.
    pub(crate) cl: Option<ClickLine>,

    /// The application is capable of handling mouse calls.
    ///
    /// This option tells the terminal that it can issue SGR mouse
    /// calls to move the cursor and click on expansion options.
    ///
    /// Only `click_events=1` is supported.
    ///
    /// This is a [Kitty extension to OSC 133].
    ///
    /// [Kitty extension to OSC 133]: https://sw.kovidgoyal.net/kitty/shell-integration/#notes-for-shell-developers
    pub(crate) click_events: bool,

    /// Use a special key instead of arrow keys to move the cursor.
    ///
    /// When this is set, the terminal can issue `CSI "1u"` for moving
    /// the cursor forward and `CSI "1;1u"` for moving the cursor
    /// backward.
    ///
    /// This is a [Kitty extension to OSC 133].
    ///
    /// [Kitty extension to OSC 133]: https://sw.kovidgoyal.net/kitty/shell-integration/#notes-for-shell-developers
    pub(crate) special_key: bool,
}

/// Ways in which the cursor can be moved to the position the user
/// clicked on supported by OSC 133.
#[derive(Debug, Eq, PartialEq, Copy, Clone)]
pub(crate) enum ClickLine {
    /// Move within a single line using the standard left/right arrow
    /// keys.
    Line,

    /// Move within multiple lines, only using he standard left/right
    /// arrow keys.
    Multiline,

    /// Carefully move within multiple lines, using the up/down arrow keys to
    /// move between lines.
    Vertical,
}

/// Kinds of prompts supported by OSC 133.
#[derive(Debug, Eq, PartialEq, Copy, Clone)]
pub(crate) enum PromptKind {
    /// Initial prompt, which is the default.
    Initial,

    /// Continuation prompt.
    ///
    /// A continuation prompt allows the user to go back up to the
    /// previous prompt.
    Continuation,

    /// Secondary prompt.
    ///
    /// A continuation prompt does *not* allow the user to go back up to
    /// the previous prompt.
    Secondary,

    /// Right-aligned prompt.
    Right,
}

/// Parse OSC 133 parameters and call the corresponding handler
/// method.
///
/// `params` is the text following `OSC "133;"`, split by semi-colon.
pub(crate) fn parse<H: Osc133Handler>(params: &[&[u8]], handler: &mut H) {
    if params.is_empty() {
        return;
    }
    match params[0] {
        b"A" | b"N" => {
            let mut options = NewPromptOptions::default();
            for param in params[1..].iter() {
                match *param {
                    b"k=i" => {
                        options.kind = Some(PromptKind::Initial);
                    }
                    b"k=c" => {
                        options.kind = Some(PromptKind::Continuation);
                    }
                    b"k=s" => {
                        options.kind = Some(PromptKind::Secondary);
                    }
                    b"k=r" => {
                        options.kind = Some(PromptKind::Right);
                    }
                    b"cl=line" => {
                        options.cl = Some(ClickLine::Line);
                    }
                    b"cl=m" => {
                        options.cl = Some(ClickLine::Multiline);
                    }
                    b"cl=v" | b"cl=w" => {
                        options.cl = Some(ClickLine::Vertical);
                    }
                    b"click_events=1" => {
                        options.click_events = true;
                    }
                    b"special_key=1" => {
                        options.special_key = true;
                    }
                    _ => {}
                }
            }

            handler.new_prompt(&options);
        }
        b"P" => {
            let mut kind = None;
            for param in params[1..].iter() {
                match *param {
                    b"k=i" => {
                        kind = Some(PromptKind::Initial);
                    }
                    b"k=c" => {
                        kind = Some(PromptKind::Continuation);
                    }
                    b"k=s" => {
                        kind = Some(PromptKind::Secondary);
                    }
                    b"k=r" => {
                        kind = Some(PromptKind::Right);
                    }
                    _ => {}
                }
            }
            handler.mark_prompt_start(kind);
        }
        b"B" => {
            handler.user_input_start();
        }
        b"C" => {
            let mut cmdline = None;
            for param in params[1..].iter() {
                if let Some(decoded) = param
                    .strip_prefix(b"cmdline=")
                    .and_then(|b| str::from_utf8(b).ok())
                    .and_then(decode::bash_printf_q)
                {
                    cmdline = Some(decoded);
                    break;
                }
                if let Some(decoded) = param
                    .strip_prefix(b"cmdline_url=")
                    .and_then(|s| percent_encoding::percent_decode(s).decode_utf8().ok())
                {
                    cmdline = Some(decoded.to_string());
                    break;
                }
            }
            handler.command_start(cmdline);
        }
        b"D" => {
            let exit_code = params
                .get(1)
                .and_then(|s| str::from_utf8(s).ok())
                .and_then(|s| s.parse::<i32>().ok());
            handler.command_finished(exit_code);
        }
        _ => {}
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Debug, Eq, PartialEq)]
    enum Call {
        NewPrompt(NewPromptOptions),
        PromptStart(Option<PromptKind>),
        UserInputStart,
        CommandStart(Option<String>),
        CommandFinished(Option<i32>),
    }

    #[derive(Default)]
    struct FakeHandler {
        calls: Vec<Call>,
    }

    impl Osc133Handler for FakeHandler {
        fn new_prompt(&mut self, options: &NewPromptOptions) {
            self.calls.push(Call::NewPrompt(options.clone()));
        }

        fn mark_prompt_start(&mut self, kind: Option<PromptKind>) {
            self.calls.push(Call::PromptStart(kind));
        }

        fn user_input_start(&mut self) {
            self.calls.push(Call::UserInputStart);
        }

        fn command_start(&mut self, cmdline: Option<String>) {
            self.calls.push(Call::CommandStart(cmdline));
        }

        fn command_finished(&mut self, exit_code: Option<i32>) {
            self.calls.push(Call::CommandFinished(exit_code));
        }
    }

    #[test]
    fn empty_params() {
        let mut handler = FakeHandler::default();

        parse(&[], &mut handler);

        assert_eq!(Vec::<Call>::new(), handler.calls);
    }

    #[test]
    fn unknown_command() {
        let mut handler = FakeHandler::default();

        parse(&[b"X"], &mut handler);

        assert_eq!(Vec::<Call>::new(), handler.calls);
    }

    #[test]
    fn new_prompt_a() {
        let mut handler = FakeHandler::default();

        parse(&[b"A"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions::default())],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_n() {
        let mut handler = FakeHandler::default();

        parse(&[b"N"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions::default())],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_kind_initial() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"k=i"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                kind: Some(PromptKind::Initial),
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_kind_continuation() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"k=c"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                kind: Some(PromptKind::Continuation),
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_kind_secondary() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"k=s"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                kind: Some(PromptKind::Secondary),
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_kind_right() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"k=r"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                kind: Some(PromptKind::Right),
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_click_line() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"cl=line"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                cl: Some(ClickLine::Line),
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_click_multiline() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"cl=m"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                cl: Some(ClickLine::Multiline),
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_click_vertical_v() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"cl=v"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                cl: Some(ClickLine::Vertical),
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_click_vertical_w() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"cl=w"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                cl: Some(ClickLine::Vertical),
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_click_events() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"click_events=1"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                click_events: true,
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_unsupported_click_events() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"click_events=2"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions::default())],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_special_key() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"special_key=1"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                special_key: true,
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_unsupported_special_key() {
        let mut handler = FakeHandler::default();

        parse(&[b"A", b"special_key=2"], &mut handler);

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions::default())],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_combined_options() {
        let mut handler = FakeHandler::default();

        parse(
            &[b"N", b"k=i", b"cl=m", b"click_events=1", b"special_key=1"],
            &mut handler,
        );

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                kind: Some(PromptKind::Initial),
                cl: Some(ClickLine::Multiline),
                click_events: true,
                special_key: true,
            })],
            handler.calls
        );
    }

    #[test]
    fn new_prompt_unsuported_options() {
        let mut handler = FakeHandler::default();

        parse(
            &[b"A", b"aid=123", b"k=x", b"cl=unknown", b"k=s"],
            &mut handler,
        );

        assert_eq!(
            vec![Call::NewPrompt(NewPromptOptions {
                kind: Some(PromptKind::Secondary),
                ..Default::default()
            })],
            handler.calls
        );
    }

    #[test]
    fn prompt_start() {
        let mut handler = FakeHandler::default();

        parse(&[b"P"], &mut handler);

        assert_eq!(vec![Call::PromptStart(None)], handler.calls);
    }

    #[test]
    fn prompt_start_kind_initial() {
        let mut handler = FakeHandler::default();

        parse(&[b"P", b"k=i"], &mut handler);

        assert_eq!(
            vec![Call::PromptStart(Some(PromptKind::Initial))],
            handler.calls
        );
    }

    #[test]
    fn prompt_start_kind_continuation() {
        let mut handler = FakeHandler::default();

        parse(&[b"P", b"k=c"], &mut handler);

        assert_eq!(
            vec![Call::PromptStart(Some(PromptKind::Continuation))],
            handler.calls
        );
    }

    #[test]
    fn prompt_start_kind_secondary() {
        let mut handler = FakeHandler::default();

        parse(&[b"P", b"k=s"], &mut handler);

        assert_eq!(
            vec![Call::PromptStart(Some(PromptKind::Secondary))],
            handler.calls
        );
    }

    #[test]
    fn prompt_start_kind_right() {
        let mut handler = FakeHandler::default();

        parse(&[b"P", b"k=r"], &mut handler);

        assert_eq!(
            vec![Call::PromptStart(Some(PromptKind::Right))],
            handler.calls
        );
    }

    #[test]
    fn prompt_start_unsupported_options() {
        let mut handler = FakeHandler::default();

        parse(
            &[b"P", b"cl=line", b"k=x", b"k=r", b"foo=bar"],
            &mut handler,
        );

        assert_eq!(
            vec![Call::PromptStart(Some(PromptKind::Right))],
            handler.calls
        );
    }

    #[test]
    fn user_input_start() {
        let mut handler = FakeHandler::default();

        parse(&[b"B"], &mut handler);

        assert_eq!(vec![Call::UserInputStart], handler.calls);
    }

    #[test]
    fn user_input_start_unsupported_options() {
        let mut handler = FakeHandler::default();

        parse(&[b"B", b"foo=bar"], &mut handler);

        assert_eq!(vec![Call::UserInputStart], handler.calls);
    }

    #[test]
    fn command_start() {
        let mut handler = FakeHandler::default();

        parse(&[b"C"], &mut handler);

        assert_eq!(vec![Call::CommandStart(None)], handler.calls);
    }

    #[test]
    fn command_start_cmdline() {
        let mut handler = FakeHandler::default();

        parse(&[b"C", br#"cmdline=echo\ \"hello\ world\""#], &mut handler);

        assert_eq!(
            vec![Call::CommandStart(Some("echo \"hello world\"".to_string()))],
            handler.calls
        );
    }

    #[test]
    fn command_start_empty_cmdline() {
        let mut handler = FakeHandler::default();

        parse(&[b"C", b"cmdline="], &mut handler);

        assert_eq!(vec![Call::CommandStart(Some(String::new()))], handler.calls);
    }

    #[test]
    fn command_start_cmdline_url() {
        let mut handler = FakeHandler::default();

        parse(
            &[b"C", b"cmdline_url=echo%20hello%20%E4%B8%96%E7%95%8C"],
            &mut handler,
        );

        assert_eq!(
            vec![Call::CommandStart(Some("echo hello 世界".to_string()))],
            handler.calls
        );
    }

    #[test]
    fn command_start_cmdline_url_empty() {
        let mut handler = FakeHandler::default();

        parse(&[b"C", b"cmdline_url="], &mut handler);

        assert_eq!(vec![Call::CommandStart(Some(String::new()))], handler.calls);
    }

    #[test]
    fn command_start_unsupported_options() {
        let mut handler = FakeHandler::default();

        parse(&[b"C", b"foo=bar", b"cmdline=ls", b"baz=qux"], &mut handler);

        assert_eq!(
            vec![Call::CommandStart(Some("ls".to_string()))],
            handler.calls
        );
    }

    #[test]
    fn command_finished_no_exit_code() {
        let mut handler = FakeHandler::default();

        parse(&[b"D"], &mut handler);

        assert_eq!(vec![Call::CommandFinished(None)], handler.calls);
    }

    #[test]
    fn command_finished_empty_exit_code() {
        let mut handler = FakeHandler::default();

        parse(&[b"D", b"", b"err=msg"], &mut handler);

        assert_eq!(vec![Call::CommandFinished(None)], handler.calls);
    }

    #[test]
    fn command_finished_exit_code_nonzero() {
        let mut handler = FakeHandler::default();

        parse(&[b"D", b"127"], &mut handler);

        assert_eq!(vec![Call::CommandFinished(Some(127))], handler.calls);
    }

    #[test]
    fn command_finished_exit_code_negative() {
        let mut handler = FakeHandler::default();

        parse(&[b"D", b"127"], &mut handler);

        assert_eq!(vec![Call::CommandFinished(Some(127))], handler.calls);
    }

    #[test]
    fn command_finished_invalid_exit_code() {
        let mut handler = FakeHandler::default();

        parse(&[b"D", b"fail"], &mut handler);

        assert_eq!(vec![Call::CommandFinished(None)], handler.calls);
    }
}
