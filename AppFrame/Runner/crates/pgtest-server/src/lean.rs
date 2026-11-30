use lean_ffi::{LeanIOResult, LeanOwned};

/// Start (or attach to) the shared PostgreSQL test container and return its connection URL.
///
/// ```lean
/// @[extern "pgtest_server_start"]
/// private opaque startRaw : IO String
/// ```
#[unsafe(no_mangle)]
pub extern "C" fn pgtest_server_start() -> LeanIOResult<LeanOwned> {
    let rt = match tokio::runtime::Builder::new_current_thread()
        .enable_all()
        .build()
    {
        Ok(rt) => rt,
        Err(e) => {
            return LeanIOResult::error_string(&format!("Failed to build Tokio runtime: {e}"));
        }
    };

    let url = rt.block_on(async {
        let server = crate::PgtestServer::start().await;
        server.database_url().await
    });
    LeanIOResult::ok(LeanOwned::from_str(&url))
}
