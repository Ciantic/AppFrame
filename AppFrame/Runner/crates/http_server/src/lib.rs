use std::collections::HashMap;

use axum::{
    Router,
    body::Bytes,
    http::{HeaderMap, HeaderName, HeaderValue, Method, StatusCode, Uri},
    response::{IntoResponse, Response},
    routing::{MethodRouter, delete, get, patch, post, put},
};
use lean_ffi::{
    LeanBorrowed, LeanIOResult, LeanOwned, LeanShared,
    raw::{
        lean_apply_2, lean_box, lean_finalize_thread, lean_initialize_thread, lean_io_mk_world,
        lean_io_result_get_value, lean_io_result_is_ok,
    },
};

/// FFI entry point called from Lean:
/// ```lean
/// @[extern "http_server_serve"]
/// private opaque serveRaw
///   (addr : @& String)
///   (methods : @& Array String)
///   (paths : @& Array String)
///   (handlers : @& Array RawHandler) : IO Unit
/// ```
#[unsafe(no_mangle)]
pub extern "C" fn http_server_serve(
    addr: LeanBorrowed<'_>,
    methods: LeanBorrowed<'_>,
    paths: LeanBorrowed<'_>,
    handlers: LeanBorrowed<'_>,
) -> LeanIOResult<LeanOwned> {
    let addr_str = addr.as_str().to_owned();
    let methods_arr = methods.as_array();
    let paths_arr = paths.as_array();
    let handlers_arr = handlers.as_array();

    if methods_arr.len() != paths_arr.len() || paths_arr.len() != handlers_arr.len() {
        return LeanIOResult::error_string(
            "http_server_serve: methods, paths, and handlers length mismatch",
        );
    }

    let routes: Vec<(String, String, LeanShared)> = methods_arr
        .iter()
        .zip(paths_arr.iter())
        .zip(handlers_arr.iter())
        .map(|((method_obj, path_obj), handler_obj)| {
            let method = method_obj.as_str().to_ascii_uppercase();
            let path = path_obj.as_str().to_owned();
            // Promote borrowed closure to an owned MT-marked reference so it can be
            // safely shared and invoked across Tokio worker threads.
            let shared_handler = LeanShared::new(handler_obj.to_owned_ref());
            (method, path, shared_handler)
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

    let mut path_routers: HashMap<String, MethodRouter> = HashMap::new();
    for (method, path, handler) in routes {
        let make_endpoint = move |method_router: Option<MethodRouter>| {
            let h = handler.clone();
            let service = move |req_method: Method, uri: Uri, headers: HeaderMap, body: Bytes| async move {
                invoke_lean_handler(h, req_method, uri, headers, body)
            };
            match (method_router, method.as_str()) {
                (None, "GET") => get(service),
                (None, "POST") => post(service),
                (None, "PUT") => put(service),
                (None, "DELETE") => delete(service),
                (None, "PATCH") => patch(service),
                (Some(mr), "GET") => mr.get(service),
                (Some(mr), "POST") => mr.post(service),
                (Some(mr), "PUT") => mr.put(service),
                (Some(mr), "DELETE") => mr.delete(service),
                (Some(mr), "PATCH") => mr.patch(service),
                (Some(mr), _) => mr.get(service),
                (None, _) => get(service),
            }
        };

        let existing = path_routers.remove(&path);
        path_routers.insert(path, make_endpoint(existing));
    }

    let mut app = Router::new();
    for (path, method_router) in path_routers {
        app = app.route(&path, method_router);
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

fn invoke_lean_handler(
    handler: LeanShared,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
    body: Bytes,
) -> Response {
    let mut header_items = Vec::with_capacity(headers.len() * 2);
    for (name, value) in headers.iter() {
        header_items.push(LeanOwned::from_str(name.as_str()));
        header_items.push(LeanOwned::from_str(value.to_str().unwrap_or("")));
    }

    let body_str = String::from_utf8_lossy(&body);
    let raw_req = LeanOwned::from_ctor(
        0,
        vec![
            LeanOwned::from_str(method.as_str()),
            LeanOwned::from_str(uri.path()),
            LeanOwned::from_str(uri.query().unwrap_or("")),
            LeanOwned::from_array(header_items),
            LeanOwned::from_str(&body_str),
        ],
    );

    let handler_owned = handler.into_owned();
    let res_raw = unsafe {
        lean_apply_2(
            handler_owned.into_raw(),
            raw_req.into_raw(),
            lean_io_mk_world(),
        )
    };
    let res = unsafe { LeanOwned::from_raw(res_raw) };

    if unsafe { lean_io_result_is_ok(res.as_raw()) } {
        let val_raw = unsafe { lean_io_result_get_value(res.as_raw()) };
        let val_borrowed = unsafe { LeanBorrowed::from_raw(val_raw) };

        let status_code = unsafe { val_borrowed.ctor_get(0) }.as_unboxed_usize();
        let status = StatusCode::from_u16(status_code as u16).unwrap_or(StatusCode::OK);

        let headers_arr = unsafe { val_borrowed.ctor_get(1) }.as_array();
        let mut out_headers = HeaderMap::new();
        let mut i = 0;
        while i + 1 < headers_arr.len() {
            if let (Some(k_obj), Some(v_obj)) = (headers_arr.get(i), headers_arr.get(i + 1)) {
                if let (Ok(name), Ok(val)) = (
                    HeaderName::from_bytes(k_obj.as_str().as_bytes()),
                    HeaderValue::from_str(v_obj.as_str()),
                ) {
                    out_headers.append(name, val);
                }
            }
            i += 2;
        }

        let body_out = unsafe { val_borrowed.ctor_get(2) }.as_str().to_owned();
        (status, out_headers, body_out).into_response()
    } else {
        (
            StatusCode::INTERNAL_SERVER_ERROR,
            "Lean handler error".to_string(),
        )
            .into_response()
    }
}
