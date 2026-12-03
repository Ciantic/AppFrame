module

namespace AppFrame.FFI.HTTP

-- Flat FFI representations matching `http_server` in Rust (all object fields, no scalar packing).
public structure RawRequest where
  method : String
  path : String
  query : String
  headers : Array String
  body : String

public structure RawResponse where
  status : Nat
  headers : Array String
  body : String

public abbrev RawHandler := RawRequest → IO RawResponse

@[extern "http_server_serve"]
public opaque serve
  (addr : @& String)
  (methods : @& Array String)
  (paths : @& Array String)
  (handlers : @& Array RawHandler) : IO Unit

end AppFrame.FFI.HTTP
