use crate::gridext::GridExt;
use crate::testing::row_to_string;
use crate::vterm::{EventAccumulator, HandlerProxy, VTerm, VTermOptions, VTermProcessor};
use alacritty_terminal::event::Event;
use alacritty_terminal::index::Line;
use std::{cell::RefCell, rc::Rc};

pub(crate) struct Fixture {
    pub(crate) vterm: VTerm,
    processor: VTermProcessor,
    events: Rc<RefCell<Vec<Event>>>,
}

impl Fixture {
    pub(crate) fn setup(width: usize, height: usize) -> Self {
        Self {
            vterm: VTerm::new(width, height, VTermOptions::default()),
            processor: VTermProcessor::new(),
            events: Rc::new(RefCell::new(vec![])),
        }
    }

    pub(crate) fn handler(&mut self) -> HandlerProxy<'_, EventAccumulator> {
        HandlerProxy::new(
            &mut self.vterm,
            EventAccumulator {
                events: Rc::clone(&self.events),
            },
        )
    }

    pub(crate) fn row_to_string(&self, line: Line) -> String {
        row_to_string(&self.vterm.grid()[line])
    }

    pub(crate) fn process_bytes(&mut self, bytes: &[u8]) {
        self.processor.process_bytes(
            &mut self.vterm,
            bytes,
            EventAccumulator {
                events: Rc::clone(&self.events),
            },
        );
    }

    pub(crate) fn scrollback_rows(&self) -> Vec<String> {
        self.vterm
            .main_grid()
            .history_iter()
            .map(|(_, row)| row)
            .map(row_to_string)
            .collect::<Vec<String>>()
    }

    pub(crate) fn screen_rows(&self) -> Vec<String> {
        self.vterm
            .grid()
            .screen_iter()
            .map(|(_, r)| row_to_string(r))
            .collect::<Vec<String>>()
    }
}
