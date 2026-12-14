use alacritty_terminal::term::Osc52;
use emacs::{Result, Value};

emacs::use_functions! {
    cadr
    plist_member
}

emacs::use_symbols! {
    colon_allow_clearing_scrollback => ":allow-clearing-scrollback"
    colon_osc52 => ":osc52"
    copy_paste
    only_copy
    only_paste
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
