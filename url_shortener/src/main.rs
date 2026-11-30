use axum::{
    extract::{Path, State},
    http::StatusCode,
    response::Redirect,
    routing::{get, post},
    Json, Router,
};
use nanoid::nanoid;
use serde::{Deserialize, Serialize};
use std::collections::HashMap;
use std::sync::{Arc, RwLock};

// 1. Define the shared state
type SharedState = Arc<RwLock<HashMap<String, String>>>;

#[derive(Deserialize)]
struct ShortenRequest {
    url: String,
}

#[derive(Serialize)]
struct ShortenResponse {
    short_url: String,
}

#[tokio::main]
async fn main() {
    let state = SharedState::default();

    let app = Router::new()
        .route("/shorten", post(shorten_url))
        // Updated syntax for Axum 0.7+
        .route("/{id}", get(redirect_url)) 
        .with_state(state);

    let listener = tokio::net::TcpListener::bind("127.0.0.1:3000").await.unwrap();
    println!("🚀 Server running on http://127.0.0.1:3000");
    axum::serve(listener, app).await.unwrap();
}

// 2. Handler to create the short link
async fn shorten_url(
    State(state): State<SharedState>,
    Json(payload): Json<ShortenRequest>,
) -> (StatusCode, Json<ShortenResponse>) {
    let id = nanoid!(8); // Generate an 8-character ID
    
    state.write().unwrap().insert(id.clone(), payload.url);

    let response = ShortenResponse {
        short_url: format!("http://localhost:3000/{}", id),
    };

    (StatusCode::CREATED, Json(response))
}

// 3. Handler to redirect to the original URL
async fn redirect_url(
    Path(id): Path<String>,
    State(state): State<SharedState>,
) -> Result<Redirect, StatusCode> {
    let store = state.read().unwrap();

    if let Some(url) = store.get(&id) {
        Ok(Redirect::temporary(url))
    } else {
        Err(StatusCode::NOT_FOUND)
    }
}