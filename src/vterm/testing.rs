use crate::gridext::GridExt;
use crate::testing::row_to_string;
use crate::vterm::events::EventAccumulator;
use crate::vterm::handler::HandlerProxy;
use crate::vterm::prompt::PromptSource;
use crate::vterm::{VTerm, VTermOptions, VTermProcessor};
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
        HandlerProxy::new(&mut self.vterm, EventAccumulator::new(&self.events))
    }

    pub(crate) fn row_to_string(&self, line: Line) -> String {
        row_to_string(&self.vterm.screen().grid()[line])
    }

    pub(crate) fn process_bytes(&mut self, bytes: &[u8]) {
        self.processor
            .process_bytes(&mut self.vterm, bytes, EventAccumulator::new(&self.events));
    }

    pub(crate) fn scrollback_rows(&self) -> Vec<String> {
        self.vterm
            .screen()
            .main_grid()
            .history_iter()
            .map(|(_, row)| row)
            .map(row_to_string)
            .collect::<Vec<String>>()
    }

    pub(crate) fn screen_rows(&self) -> Vec<String> {
        self.vterm
            .screen()
            .grid()
            .screen_iter()
            .map(|(_, r)| row_to_string(r))
            .collect::<Vec<String>>()
    }

    pub(crate) fn prompts(&self) -> Vec<(PromptSource, usize, Option<usize>)> {
        self.vterm
            .prompts
            .iter()
            .map(|p| (p.source, p.start.0, p.end.map(|e| e.0)))
            .collect::<Vec<_>>()
    }
}
