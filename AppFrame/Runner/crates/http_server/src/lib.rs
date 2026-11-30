use axum::{Router, http::StatusCode, routing::get};
use lean_ffi::{
    LeanShared,
    include::{
        lean_apply_1, lean_box, lean_io_mk_world, lean_io_result_get_value, lean_io_result_is_ok,
    },
    object::{LeanBorrowed, LeanIOResult, LeanOwned, LeanRef},
};

unsafe extern "C" {
    fn lean_initialize_thread();
    fn lean_finalize_thread();
}

/// FFI entry point called from Lean:
/// ```lean
/// @[extern "http_server_serve"]
/// private opaque serveRaw (addr : @& String) (paths : @& Array String) (handlers : @& Array Handler) : IO Unit
/// ```
#[unsafe(no_mangle)]
pub extern "C" fn http_server_serve(
    addr: LeanBorrowed<'_>,
    paths: LeanBorrowed<'_>,
    handlers: LeanBorrowed<'_>,
    _world: LeanOwned,
) -> LeanIOResult<LeanOwned> {
    let addr_str = addr.as_string().as_str().to_owned();
    let paths_arr = paths.as_array();
    let handlers_arr = handlers.as_array();

    if paths_arr.len() != handlers_arr.len() {
        return LeanIOResult::error_string("http_server_serve: paths and handlers length mismatch");
    }

    let routes: Vec<(String, LeanShared)> = paths_arr
        .iter()
        .zip(handlers_arr.iter())
        .map(|(path_obj, handler_obj)| {
            let path = path_obj.as_string().as_str().to_owned();
            // Promote borrowed closure to an owned MT-marked reference so it can be
            // safely shared and invoked across Tokio worker threads.
            let shared_handler = LeanShared::new(handler_obj.to_owned_ref());
            (path, shared_handler)
        })
        .collect();

    let rt = match tokio::runtime::Builder::new_multi_thread()
        .enable_all()
        .on_thread_start(|| unsafe { lean_initialize_thread() })
        .on_thread_stop(|| unsafe { lean_finalize_thread() })
        .build()
    {
        Ok(rt) => rt,
        Err(e) => {
            return LeanIOResult::error_string(&format!("Failed to build Tokio runtime: {e}"));
        }
    };

    let mut app = Router::new();
    for (path, handler) in routes {
        app = app.route(
            &path,
            get(move || {
                let handler = handler.clone();
                async move { invoke_lean_handler(handler) }
            }),
        );
    }

    let result = rt.block_on(async move {
        let listener = tokio::net::TcpListener::bind(&addr_str).await?;
        axum::serve(listener, app).await
    });

    match result {
        Ok(()) => {
            let unit = unsafe { LeanOwned::from_raw(lean_box(0)) };
            LeanIOResult::ok(unit)
        }
        Err(e) => LeanIOResult::error_string(&format!("Server error: {e}")),
    }
}

fn invoke_lean_handler(handler: LeanShared) -> (StatusCode, String) {
    let handler_owned = handler.into_owned();
    let res_raw = unsafe { lean_apply_1(handler_owned.into_raw(), lean_io_mk_world()) };
    let res = unsafe { LeanOwned::from_raw(res_raw) };

    if unsafe { lean_io_result_is_ok(res.as_raw()) } {
        let val_raw = unsafe { lean_io_result_get_value(res.as_raw()) };
        let val_borrowed = unsafe { LeanBorrowed::from_raw(val_raw) };
        let body = val_borrowed.as_string().as_str().to_owned();
        (StatusCode::OK, body)
    } else {
        (
            StatusCode::INTERNAL_SERVER_ERROR,
            "Lean handler error".to_string(),
        )
    }
}
