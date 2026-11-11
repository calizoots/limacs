//! a background worker, started next to the app by `app start`
//!
//! For jobs that aren't requests: cleaning up, syncing, indexing…  Its
//! output goes to its own log (`{{name}} app info` says where).  Another
//! one is a function like `run`, a variable in main.rs, and a line in
//! `process_manager!`.

use std::time::Duration;

use luhlog::info;
use luhtwin::{LuhTwin, Wrap};

pub fn run() -> LuhTwin<()> {
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
        .wrap(|| "failed to create the worker's runtime")?;

    runtime.block_on(async {
        let mut every_minute = tokio::time::interval(Duration::from_secs(60));
        loop {
            every_minute.tick().await;
            info!("worker: still here");
        }
    })
}
