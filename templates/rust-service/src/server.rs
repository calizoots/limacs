//! the http app: routes, and the state they share
//!
//! A route is a function taking what it needs (State, Json, Path…) and
//! returning a response; list it in `routes`.  Anything that keeps state
//! is a manager (managers/), reached through `AppState`.

use std::sync::Arc;

use axum::{extract::State, http::StatusCode, routing::get, Json, Router};
use luhlog::{error, info};
use luhtwin::{AnyError, LuhTwin, Wrap};
use serde::Deserialize;
use serde_json::{json, Value};

use crate::config::Config;
use crate::managers::{notes::Note, Managers};

/// what every route can reach
#[derive(Clone)]
pub struct AppState {
    pub config: Arc<Config>,
    pub managers: Arc<Managers>,
}

/// a route's answer: json, or an error status (the details go to the log)
type Reply<T> = Result<Json<T>, (StatusCode, String)>;

fn failed(err: AnyError) -> (StatusCode, String) {
    error!("{}", err);
    (StatusCode::INTERNAL_SERVER_ERROR, "something went wrong".to_string())
}

pub fn routes(state: AppState) -> Router {
    Router::new()
        .route("/health", get(health))
        .route("/api/hello", get(hello))
        .route("/api/notes", get(list_notes).post(add_note))
        .with_state(state)
}

/// ok while every manager is (the database answers, …)
async fn health(State(state): State<AppState>) -> (StatusCode, &'static str) {
    match state.managers.health().await {
        Ok(()) => (StatusCode::OK, "ok"),
        Err(err) => {
            error!("unhealthy: {}", err);
            (StatusCode::SERVICE_UNAVAILABLE, "unhealthy")
        }
    }
}

async fn hello(State(state): State<AppState>) -> Json<Value> {
    Json(json!({ "message": format!("hello from {}", state.config.name) }))
}

async fn list_notes(State(state): State<AppState>) -> Reply<Vec<Note>> {
    state.managers.notes.all().await.map(Json).map_err(failed)
}

#[derive(Deserialize)]
struct NewNote {
    body: String,
}

async fn add_note(State(state): State<AppState>, Json(new): Json<NewNote>) -> Reply<Note> {
    state.managers.notes.add(new.body).await.map(Json).map_err(failed)
}

pub async fn serve(config: Config) -> LuhTwin<()> {
    let address = format!("{}:{}", config.host, config.port);
    let managers = Managers::new(&config).await?;
    let state = AppState { config: Arc::new(config), managers: Arc::new(managers) };

    let listener = tokio::net::TcpListener::bind(&address)
        .await
        .wrap(|| format!("failed to listen on {}", address))?;
    info!("listening on http://{}", address);

    axum::serve(listener, routes(state)).await.wrap(|| "the http server stopped")?;
    Ok(())
}
