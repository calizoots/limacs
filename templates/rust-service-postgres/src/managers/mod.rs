//! managers: each owns one piece of the app's state and the ways to change it
//!
//! To add one: a file here with a struct and its methods, a field on
//! `Managers`, and a line in `Managers::new`.  Routes reach it as
//! `state.managers.<name>`.  Ones that need the database take a clone of
//! `DatabaseManager` (it's cheap: the pool is shared).

pub mod database;
pub mod notes;

use luhtwin::{Encase, LuhTwin};

use crate::config::Config;
use database::DatabaseManager;
use notes::NotesManager;

pub struct Managers {
    pub database: DatabaseManager,
    pub notes: NotesManager,
}

impl Managers {
    pub async fn new(config: &Config) -> LuhTwin<Self> {
        let database = DatabaseManager::connect(&config.database_url)
            .await
            .encase(|| "is the database container up? (SPC d u in Emacs)")?;
        let notes = NotesManager::new(database.clone());
        Ok(Self { database, notes })
    }

    /// what /health asks: is everything working?
    pub async fn health(&self) -> LuhTwin<()> {
        self.database.ping().await
    }
}
