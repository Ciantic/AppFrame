use std::collections::HashMap;
use std::convert::Infallible;
use std::sync::Arc;

use bytes::Bytes;
use http::header::ALLOW;
use http::{HeaderMap, HeaderName, HeaderValue, Method, Request, Response, StatusCode, Uri};
use http_body_util::{BodyExt, Full, LengthLimitError, Limited};
use hyper::body::Incoming;
use hyper::server::conn::http1;
use hyper::service::service_fn;
use hyper_util::rt::TokioIo;
use lean_ffi::{
    LeanBorrowed, LeanIOResult, LeanOwned, LeanShared,
    raw::{
        lean_apply_2, lean_box, lean_finalize_thread, lean_initialize_thread, lean_io_mk_world,
        lean_io_result_get_value, lean_io_result_is_ok,
    },
};

const MAX_BODY_BYTES: usize = 2 * 1024 * 1024;

type RouteTable = HashMap<String, HashMap<Method, LeanShared>>;

/// FFI entry point called from Lean:
/// ```lean
/// @[extern "http_server_serve"]
/// public opaque serve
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

    let mut routes: RouteTable = HashMap::new();
    for ((method_obj, path_obj), handler_obj) in methods_arr
        .iter()
        .zip(paths_arr.iter())
        .zip(handlers_arr.iter())
    {
        let method_str = method_obj.as_str().to_ascii_uppercase();
        let method = match Method::from_bytes(method_str.as_bytes()) {
            Ok(m) => m,
            Err(_) => {
                return LeanIOResult::error_string(&format!(
                    "http_server_serve: invalid HTTP method '{method_str}'"
                ));
            }
        };
        let path = path_obj.as_str().to_owned();
        // Promote borrowed closure to an owned MT-marked reference so it can be
        // safely shared and invoked across Tokio worker threads.
        let shared_handler = LeanShared::new(handler_obj.to_owned_ref());
        routes.entry(path).or_default().insert(method, shared_handler);
    }

    let routes = Arc::new(routes);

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

    let result: std::io::Result<()> = rt.block_on(async move {
        let listener = tokio::net::TcpListener::bind(&addr_str).await?;
        loop {
            let (stream, _) = match listener.accept().await {
                Ok(conn) => conn,
                Err(_) => continue,
            };
            let io = TokioIo::new(stream);
            let routes = Arc::clone(&routes);
            tokio::spawn(async move {
                let service = service_fn(move |req: Request<Incoming>| {
                    let routes = Arc::clone(&routes);
                    async move { Ok::<_, Infallible>(handle_request(routes, req).await) }
                });
                let _ = http1::Builder::new().serve_connection(io, service).await;
            });
        }
    });

    match result {
        Ok(()) => {
            let unit = unsafe { LeanOwned::from_raw(lean_box(0)) };
            LeanIOResult::ok(unit)
        }
        Err(e) => LeanIOResult::error_string(&format!("Server error: {e}")),
    }
}

async fn handle_request(routes: Arc<RouteTable>, req: Request<Incoming>) -> Response<Full<Bytes>> {
    let Some(method_map) = routes.get(req.uri().path()) else {
        return empty_response(StatusCode::NOT_FOUND);
    };

    let is_head = *req.method() == Method::HEAD;
    let handler = match method_map.get(req.method()) {
        Some(h) => h.clone(),
        None if is_head => match method_map.get(&Method::GET) {
            Some(h) => h.clone(),
            None => return method_not_allowed(method_map),
        },
        None => return method_not_allowed(method_map),
    };

    let (parts, body) = req.into_parts();
    let body_bytes = match Limited::new(body, MAX_BODY_BYTES).collect().await {
        Ok(collected) => collected.to_bytes(),
        Err(err) => {
            let status = if err.downcast_ref::<LengthLimitError>().is_some() {
                StatusCode::PAYLOAD_TOO_LARGE
            } else {
                StatusCode::BAD_REQUEST
            };
            return empty_response(status);
        }
    };

    let mut response = invoke_lean_handler(
        handler,
        parts.method,
        parts.uri,
        parts.headers,
        body_bytes,
    );
    if is_head {
        *response.body_mut() = Full::new(Bytes::new());
    }
    response
}

fn empty_response(status: StatusCode) -> Response<Full<Bytes>> {
    let mut res = Response::new(Full::new(Bytes::new()));
    *res.status_mut() = status;
    res
}

fn method_not_allowed(method_map: &HashMap<Method, LeanShared>) -> Response<Full<Bytes>> {
    let mut allowed: Vec<&str> = method_map.keys().map(Method::as_str).collect();
    if method_map.contains_key(&Method::GET) && !method_map.contains_key(&Method::HEAD) {
        allowed.push(Method::HEAD.as_str());
    }
    allowed.sort_unstable();
    let mut res = empty_response(StatusCode::METHOD_NOT_ALLOWED);
    if let Ok(val) = HeaderValue::from_str(&allowed.join(", ")) {
        res.headers_mut().insert(ALLOW, val);
    }
    res
}

fn invoke_lean_handler(
    handler: LeanShared,
    method: Method,
    uri: Uri,
    headers: HeaderMap,
    body: Bytes,
) -> Response<Full<Bytes>> {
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
        let mut response = Response::new(Full::new(Bytes::from(body_out)));
        *response.status_mut() = status;
        *response.headers_mut() = out_headers;
        response
    } else {
        let mut response = Response::new(Full::new(Bytes::from_static(b"Lean handler error")));
        *response.status_mut() = StatusCode::INTERNAL_SERVER_ERROR;
        response
    }
}
