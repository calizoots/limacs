//! an example manager: notes, kept in memory (gone on restart)

use luhtwin::LuhTwin;
use serde::Serialize;
use tokio::sync::RwLock;

#[derive(Clone, Serialize)]
pub struct Note {
    pub id: i64,
    pub body: String,
}

pub struct NotesManager {
    notes: RwLock<Vec<Note>>,
}

impl NotesManager {
    pub fn new() -> Self {
        Self { notes: RwLock::new(Vec::new()) }
    }

    pub async fn all(&self) -> LuhTwin<Vec<Note>> {
        Ok(self.notes.read().await.clone())
    }

    pub async fn add(&self, body: String) -> LuhTwin<Note> {
        let mut notes = self.notes.write().await;
        let note = Note { id: notes.len() as i64 + 1, body };
        notes.push(note.clone());
        Ok(note)
    }
}
