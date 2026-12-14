use alacritty_terminal::event::{Event, EventListener};
use alacritty_terminal::term::ClipboardType;
use alacritty_terminal::vte::ansi::Color;
use emacs::{Env, Result, Value};
use std::cell::RefCell;
use std::rc::Rc;

use crate::color;

emacs::use_functions! {
    current_kill
    kill_new
}

/// Accumulate terminal events and return when needed.
pub(crate) struct EventAccumulator {
    events: Rc<RefCell<Vec<Event>>>,
}

impl EventAccumulator {
    pub(crate) fn new(events: &Rc<RefCell<Vec<Event>>>) -> Self {
        EventAccumulator {
            events: Rc::clone(events),
        }
    }
}

impl EventListener for EventAccumulator {
    fn send_event(&self, event: Event) {
        self.events.borrow_mut().push(event);
    }
}

/// Helper for processing events and reporting them to the PTY.
pub(crate) struct EventProcessor<'e> {
    env: &'e Env,
    pty_write_func: Value<'e>,
}
impl<'e> EventProcessor<'e> {
    pub(crate) fn new(env: &'e Env, pty_write_func: Value<'e>) -> Self {
        Self {
            env,
            pty_write_func,
        }
    }

    fn internal_send_event(&self, event: Event) -> Result<()> {
        match event {
            Event::PtyWrite(data) => {
                self.pty_write_func.call((data,))?;
            }
            Event::ColorRequest(index, rgb_to_seq) => {
                if let Some(named) = color::named_color_for_color_request(index)
                    && let Some(color) =
                        color::to_emacs_color_rgb(self.env, Color::Named(named), true)?
                {
                    self.pty_write_func.call((&rgb_to_seq(color),))?;
                }
            }
            Event::ClipboardStore(clipboard, data) => match clipboard {
                ClipboardType::Clipboard => {
                    self.env.call(kill_new, (data,))?;
                }
                ClipboardType::Selection => {}
            },
            Event::ClipboardLoad(clipboard, formatter) => match clipboard {
                ClipboardType::Clipboard => {
                    let data: Option<String> = self
                        .env
                        .call(current_kill, (0,))
                        .and_then(|v| v.into_rust())
                        .unwrap_or(None);
                    if let Some(data) = data {
                        let _ = self.pty_write_func.call((formatter(&data),))?;
                    }
                }
                ClipboardType::Selection => {}
            },

            // Irrelevant
            Event::MouseCursorDirty | Event::CursorBlinkingChange => {}
            Event::Wakeup | Event::Bell | Event::Exit | Event::ChildExit(_) => {}

            // Unsupported
            Event::TextAreaSizeRequest(_) => {}

            // Intercepted in the handler
            Event::Title(_) => {}
            Event::ResetTitle => {}
        }

        Ok(())
    }
}

impl<'e> EventListener for EventProcessor<'e> {
    fn send_event(&self, event: Event) {
        let _ = self.internal_send_event(event);

        // TODO: forward errors to the lisp layer
    }
}
