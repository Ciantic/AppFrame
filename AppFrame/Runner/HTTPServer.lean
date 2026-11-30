namespace HTTPServer

/-- A route handler producing an HTTP response body in `IO`. -/
abbrev Handler := IO String

/-- A registered HTTP GET route. -/
structure Route where
  path : String
  handler : Handler

/-- An HTTP server configuration holding registered routes. -/
structure Server where
  routes : Array Route := #[]

/-- Create an empty `Server`. -/
def Server.new : Server :=
  { routes := #[] }

/-- Register a GET endpoint handled by an `IO String` action. -/
def Server.get (server : Server) (path : String) (handler : Handler) : Server :=
  { routes := server.routes.push { path, handler } }

/-- Register a GET endpoint handled by a pure `Unit → String` function. -/
def Server.getPure (server : Server) (path : String) (handler : Unit → String) : Server :=
  server.get path (pure (handler ()))

@[extern "http_server_serve"]
private opaque serveRaw
  (addr : @& String)
  (paths : @& Array String)
  (handlers : @& Array Handler) : IO Unit

/-- Start the Axum HTTP server on `addr` (e.g. `"127.0.0.1:3000"`). -/
def Server.serve (server : Server) (addr : String := "127.0.0.1:3000") : IO Unit :=
  let paths := server.routes.map (·.path)
  let handlers := server.routes.map (·.handler)
  serveRaw addr paths handlers

end HTTPServer
