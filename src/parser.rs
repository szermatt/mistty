pub(crate) mod osc133;

use crate::parser::osc133::Osc133Handler;
use alacritty_terminal::vte::ansi;
use alacritty_terminal::vte::{self, Perform};

/// Parse terminal sequences and forward them to a [ansi::Handler].
pub(crate) struct Parser {
    parser: vte::Parser,
    performer: ansi::UnsyncedPerformer,
}

impl Parser {
    /// Create a new parser.
    pub(crate) fn new() -> Self {
        Self {
            parser: vte::Parser::new(),
            performer: ansi::UnsyncedPerformer::new(),
        }
    }

    /// Process bytes and forward calls to the given handler.
    pub(crate) fn process_bytes<H>(&mut self, handler: &mut H, bytes: &[u8])
    where
        H: ansi::Handler + Osc133Handler,
    {
        let mut dispatcher = Dispatcher {
            performer: &mut self.performer,
            handler,
        };
        self.parser.advance(&mut dispatcher, bytes);
    }
}

struct Dispatcher<'a, H> {
    performer: &'a mut ansi::UnsyncedPerformer,
    handler: &'a mut H,
}

impl<'a, H: ansi::Handler + Osc133Handler> Perform for Dispatcher<'a, H> {
    fn print(&mut self, c: char) {
        self.performer.with_handler(self.handler).print(c);
    }

    fn execute(&mut self, byte: u8) {
        self.performer.with_handler(self.handler).execute(byte)
    }

    fn hook(&mut self, params: &vte::Params, intermediates: &[u8], ignore: bool, action: char) {
        self.performer
            .with_handler(self.handler)
            .hook(params, intermediates, ignore, action);
    }

    fn put(&mut self, byte: u8) {
        self.performer.with_handler(self.handler).put(byte)
    }

    fn unhook(&mut self) {
        self.performer.with_handler(self.handler).unhook()
    }

    fn osc_dispatch(&mut self, params: &[&[u8]], bell_terminated: bool) {
        if !params.is_empty() && params[0] == b"133" {
            osc133::parse(&params[1..], self.handler);
        } else {
            self.performer
                .with_handler(self.handler)
                .osc_dispatch(params, bell_terminated);
        }
    }

    fn csi_dispatch(
        &mut self,
        params: &vte::Params,
        intermediates: &[u8],
        ignore: bool,
        action: char,
    ) {
        self.performer.with_handler(self.handler).csi_dispatch(
            params,
            intermediates,
            ignore,
            action,
        )
    }

    fn esc_dispatch(&mut self, intermediates: &[u8], ignore: bool, byte: u8) {
        self.performer
            .with_handler(self.handler)
            .esc_dispatch(intermediates, ignore, byte);
    }

    fn terminated(&self) -> bool {
        false
    }
}
