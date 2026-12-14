use crate::types::Scrolline;
use alacritty_terminal::index::Column;
use emacs::{IntoLisp, Result, Value};

emacs::use_functions! {
    append_fn => "append"
}

emacs::use_symbols! {
    osc133_sym => "osc133"
    regexp_sym => "regexp"
    start_prompt_sym => "start-prompt"
    end_prompt_sym => "end-prompt"
    update_prompt_sym => "update-prompt"
    command_finished_sym => "command-finished"
    bracketed_paste_sym => "bracketed-paste"
    line_sym => "line"
    multiline_sym => "multiline"
    vertical_sym => "vertical"
    click_sym => "click"
    colon_user_input_start => ":user-input-start"
    colon_cmdline => ":cmdline"
    colon_movement_type => ":movement-type"
    colon_left_key => ":left-key"
    colon_right_key => ":right-key"
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub(crate) enum PromptChange {
    /// Report a new prompt start. Existing prompt is archived.
    Start(PromptSource, Scrolline),

    /// Report a prompt start. Existing prompt is replaced.
    StartOrReplace(PromptSource, Scrolline),

    /// End the current prompt, identified by its id.
    End(Scrolline),

    /// Update the current prompt, identified by its id.
    Update(PromptOptions),

    /// Report that the current command has finished and at what
    /// scrolline. The command line can be retrieved from the previous
    /// prompt, now ended.
    CommandFinished(Option<u8>, Scrolline),
}

#[derive(PartialEq, Eq, Debug, Copy, Clone)]
pub(crate) enum MovementType {
    /// move left and right, on a single line
    Line,
    /// move left and right, including through lines
    Multiline,
    /// move left, right, up, or down
    Vertical,
    /// to move the cursor, emit SGR click with terminal coordinates
    Click,
}

#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub(crate) struct PromptOptions {
    /// Position of the start of user input within the prompt.
    pub(crate) user_input_start: Option<(Scrolline, Column)>,

    /// The final command-line, as reported by the shell.
    pub(crate) cmdline: Option<String>,

    /// Movement type requested by the shell for this prompt.
    pub(crate) movement_type: Option<MovementType>,

    /// Sequence to send to the app for moving left
    pub(crate) left_key: Option<String>,

    /// Sequence to send to the app for moving right
    pub(crate) right_key: Option<String>,
}

impl PromptOptions {
    /// Apply changes from another instance to the current one.
    ///
    /// Values that are not None from the other instance override the
    /// current values.
    pub(crate) fn apply(&mut self, other: &PromptOptions) {
        if other.user_input_start.is_some() {
            self.user_input_start = other.user_input_start;
        }
        if other.cmdline.is_some() {
            self.cmdline = other.cmdline.clone();
        }
        if other.movement_type.is_some() {
            self.movement_type = other.movement_type;
        }
        if other.left_key.is_some() {
            self.left_key = other.left_key.clone();
        }
        if other.right_key.is_some() {
            self.right_key = other.right_key.clone();
        }
    }
}

impl<'e> IntoLisp<'e> for PromptOptions {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        (&self).into_lisp(env)
    }
}

impl<'e> IntoLisp<'e> for &PromptOptions {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        let nil = ().into_lisp(env)?;
        env.call(
            append_fn,
            (
                if let Some((scrolline, col)) = &self.user_input_start {
                    env.list((colon_user_input_start, env.cons(scrolline, col.0)?))?
                } else {
                    nil
                },
                if let Some(cmdline) = &self.cmdline {
                    env.list((colon_cmdline, cmdline))?
                } else {
                    nil
                },
                if let Some(movement_type) = &self.movement_type {
                    env.list((colon_movement_type, *movement_type))?
                } else {
                    nil
                },
                if let Some(left_key) = &self.left_key {
                    env.list((colon_left_key, left_key))?
                } else {
                    nil
                },
                if let Some(right_key) = &self.right_key {
                    env.list((colon_right_key, right_key))?
                } else {
                    nil
                },
            ),
        )
    }
}

impl<'e> IntoLisp<'e> for MovementType {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        Ok(match self {
            MovementType::Line => line_sym,
            MovementType::Multiline => multiline_sym,
            MovementType::Vertical => vertical_sym,
            MovementType::Click => click_sym,
        }
        .bind(env))
    }
}

impl<'e> IntoLisp<'e> for PromptChange {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        match self {
            PromptChange::Start(source, start) => {
                env.list((start_prompt_sym, source, start, false))
            }
            PromptChange::StartOrReplace(source, start) => {
                env.list((start_prompt_sym, source, start, true))
            }
            PromptChange::End(end) => env.list((end_prompt_sym, end)),
            PromptChange::Update(opts) => env.cons(update_prompt_sym, opts),
            PromptChange::CommandFinished(exit_status, scrolline) => {
                env.list((command_finished_sym, exit_status, scrolline))
            }
        }
    }
}

/// Prompt source, ordered from less to most trustworthy.
#[derive(Copy, Clone, PartialEq, Eq, Debug, PartialOrd, Ord)]
pub(crate) enum PromptSource {
    Regexp,
    BracketedPaste,
    Osc133,
}

impl<'e> IntoLisp<'e> for PromptSource {
    fn into_lisp(self, env: &'e emacs::Env) -> Result<Value<'e>> {
        match self {
            PromptSource::BracketedPaste => Ok(bracketed_paste_sym.bind(env)),
            PromptSource::Osc133 => Ok(osc133_sym.bind(env)),
            PromptSource::Regexp => Ok(regexp_sym.bind(env)),
        }
    }
}

/// Keep track of the current prompt.
#[derive(PartialEq, Eq, Debug)]
pub(crate) struct Prompt {
    pub(crate) start: Scrolline,
    pub(crate) end: Option<Scrolline>,
    pub(crate) source: PromptSource,
    pub(crate) options: PromptOptions,
}

impl Prompt {
    pub(crate) fn is_active(&self) -> bool {
        self.end.is_none()
    }

    pub(crate) fn is_ended(&self) -> bool {
        self.end.is_some()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn prompt_source_precedence() {
        assert!(PromptSource::Regexp < PromptSource::BracketedPaste);
        assert!(PromptSource::BracketedPaste < PromptSource::Osc133);
    }
}
