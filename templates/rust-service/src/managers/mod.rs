//! managers: each owns one piece of the app's state and the ways to change it
//!
//! To add one: a file here with a struct and its methods, a field on
//! `Managers`, and a line in `Managers::new`.  Routes reach it as
//! `state.managers.<name>`.

pub mod notes;

use luhtwin::LuhTwin;

use crate::config::Config;
use notes::NotesManager;

pub struct Managers {
    pub notes: NotesManager,
}

impl Managers {
    pub async fn new(_config: &Config) -> LuhTwin<Self> {
        Ok(Self { notes: NotesManager::new() })
    }

    /// what /health asks: is everything working?
    pub async fn health(&self) -> LuhTwin<()> {
        Ok(())
    }
}
