// Idiomatic actix-web — the extreme-speed case. HttpServer defaults its worker count
// to the number of logical CPUs, so this is multicore out of the box. CORES takes fewer.
use actix_web::{web, App, HttpResponse, HttpServer};

async fn plaintext() -> HttpResponse {
    HttpResponse::Ok().content_type("text/plain").body("Hello, World!")
}

async fn json() -> HttpResponse {
    HttpResponse::Ok()
        .content_type("application/json")
        .body("{\"message\":\"Hello, World!\"}")
}

async fn user(id: web::Path<String>) -> HttpResponse {
    HttpResponse::Ok().content_type("text/plain").body(id.into_inner())
}

async fn page(text: web::Data<web::Bytes>) -> HttpResponse {
    HttpResponse::Ok().content_type("text/html").body(web::Bytes::clone(&text))
}

async fn echo(body: web::Bytes) -> HttpResponse {
    HttpResponse::Ok().content_type("text/plain").body(body)
}

#[actix_web::main]
async fn main() -> std::io::Result<()> {
    let port: u16 = std::env::var("PORT")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or(8080);
    let cores = std::env::var("CORES")
        .ok()
        .and_then(|s| s.parse().ok())
        .unwrap_or_else(|| std::thread::available_parallelism().map_or(1, |n| n.get()));
    let lines: String = (0..400).map(|i| format!("<li>This is line {i} of a page</li>\n")).collect();
    let text = web::Bytes::from(lines);
    HttpServer::new(move || {
        App::new()
            .app_data(web::Data::new(text.clone()))
            .route("/page", web::get().to(page))
            .route("/echo", web::post().to(echo))
            .route("/plaintext", web::get().to(plaintext))
            .route("/json", web::get().to(json))
            .route("/user/{id}", web::get().to(user))
    })
    .bind_auto_h2c(("127.0.0.1", port))?
    .workers(cores)
    .run()
    .await
}
