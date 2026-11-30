import AppFrame.Runner

structure HelloInfo where
  message : String
  method : String
  path : String
  userAgent : String
  deriving Lean.ToJson

@[HTTPServer.text]
def helloWorld : String :=
  "Hello, world!"

@[HTTPServer.json]
def somethingElse (req : HTTPServer.Request) : HelloInfo :=
  let userAgent := req.header "user-agent" |>.getD "unknown"
  HelloInfo.mk "Something else" req.method req.path userAgent

def main : IO Unit := do
  let addr := "127.0.0.1:3000"
  IO.println s!"Listening on http://{addr}/hello-world"
  let server := HTTPServer.Server.new
    |>.get "/hello-world" helloWorld.handler
    |>.get "/something-else" somethingElse.handler
    |>.getPure "/pure" (fun req => HTTPServer.Response.text s!"Pure response for {req.path}")
  server.serve addr
