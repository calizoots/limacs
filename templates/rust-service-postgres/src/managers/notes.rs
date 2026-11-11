//! an example manager: notes, kept in the database (migr/0001_notes.sql)

use luhtwin::{LuhTwin, Wrap};
use serde::Serialize;

use super::database::DatabaseManager;

#[derive(Clone, Serialize, sqlx::FromRow)]
pub struct Note {
    pub id: i64,
    pub body: String,
}

pub struct NotesManager {
    db: DatabaseManager,
}

impl NotesManager {
    pub fn new(db: DatabaseManager) -> Self {
        Self { db }
    }

    pub async fn all(&self) -> LuhTwin<Vec<Note>> {
        sqlx::query_as::<_, Note>("SELECT id, body FROM notes ORDER BY id")
            .fetch_all(&self.db.pool)
            .await
            .wrap(|| "failed to read the notes")
    }

    pub async fn add(&self, body: String) -> LuhTwin<Note> {
        sqlx::query_as::<_, Note>("INSERT INTO notes (body) VALUES ($1) RETURNING id, body")
            .bind(body)
            .fetch_one(&self.db.pool)
            .await
            .wrap(|| "failed to add the note")
    }
}
