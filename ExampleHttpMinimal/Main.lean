import AppFrame.Runner

def helloWorld : IO String :=
  pure "Hello, world!"

def somethingElse : IO String :=
  pure "Something else"

def main : IO Unit := do
  let addr := "127.0.0.1:3000"
  IO.println s!"Listening on http://{addr}/hello-world"
  let server := HTTPServer.Server.new
    |>.get "/hello-world" helloWorld
    |>.get "/something-else" somethingElse
    |>.getPure "/pure" (fun _ => "Pure response")
  server.serve addr
