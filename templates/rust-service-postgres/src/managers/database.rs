//! the database: one pool for the whole app, migrations run on connect
//!
//! Migrations are the .sql files in migr/, run in name order, each once
//! (sqlx keeps track in the _sqlx_migrations table).  To change the
//! schema, add migr/0002_what_it_does.sql; never edit one that has run.

use luhlog::info;
use luhtwin::{LuhTwin, Wrap};
use sqlx::{postgres::PgPoolOptions, PgPool};

#[derive(Clone)]
pub struct DatabaseManager {
    pub pool: PgPool,
}

impl DatabaseManager {
    pub async fn connect(url: &str) -> LuhTwin<Self> {
        let pool = PgPoolOptions::new()
            .max_connections(5)
            .connect(url)
            .await
            .wrap(|| format!("failed to connect to {}", url))?;

        sqlx::migrate!("./migr")
            .run(&pool)
            .await
            .wrap(|| "failed to run the migrations in migr/")?;

        info!("database ready");
        Ok(Self { pool })
    }

    pub async fn ping(&self) -> LuhTwin<()> {
        sqlx::query("SELECT 1").execute(&self.pool).await.wrap(|| "the database didn't answer")?;
        Ok(())
    }
}
