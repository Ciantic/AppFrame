import AppFrame.Runner

structure HelloInfo where
  message : String
  method : String
  path : String
  userAgent : String
  deriving Lean.ToJson

def helloWorld (_req : HTTPServer.Request) : IO HTTPServer.Response :=
  pure <| HTTPServer.Response.text "Hello, world!"

def somethingElse (req : HTTPServer.Request) : IO HTTPServer.Response :=
  let userAgent := req.header "user-agent" |>.getD "unknown"
  pure <| HTTPServer.Response.json (HelloInfo.mk "Something else" req.method req.path userAgent)
    |>.withHeader "x-appframe" "example"

def main : IO Unit := do
  let addr := "127.0.0.1:3000"
  IO.println s!"Listening on http://{addr}/hello-world"
  let server := HTTPServer.Server.new
    |>.get "/hello-world" helloWorld
    |>.get "/something-else" somethingElse
    |>.getPure "/pure" (fun req => HTTPServer.Response.text s!"Pure response for {req.path}")
  server.serve addr
