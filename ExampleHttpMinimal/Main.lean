module

import AppFrame.HTTP
import AppFrame.Payload

open AppFrame

structure HelloInfo where
  message : String
  method : String
  path : String
  userAgent : String
  deriving Lean.ToJson

structure CreateInput where
  id : String
  content : String
  deriving Lean.FromJson, Validation.ValidateFields

structure SomethingInput where
  something : String
  another : Option String := none
  deriving Lean.FromJson, Validation.ValidateFields

@[http_route text get "/hello-world"]
def helloWorld : String :=
  "Hello, world!"

@[http_route post "/create-something"]
def createSomething (input : CreateInput) : String :=
  "Created: " ++ input.id ++ " (" ++ input.content ++ ")"

@[http_route get "/something-else"]
def somethingElse (req : HTTP.Request) : HelloInfo :=
  let userAgent := req.header "user-agent" |>.getD "unknown"
  HelloInfo.mk "Something else" req.method req.path userAgent

@[http_route get "/something-from-query", http_query_param something]
def exampleOfQueryInput (something : SomethingInput) : String :=
  "Got something: " ++ something.something ++ " (another: " ++ something.another.getD "none" ++ ")"

-- Plain handler without attributes, built with `HTTP.Route.json`
def withoutAttributes (query : HTTP.Query SomethingInput) (input : CreateInput) : String :=
  s!"Without attributes: query={query.val.something}, id={input.id}, content={input.content}"

public def main : IO Unit := do
  let addr := "127.0.0.1:3000"
  IO.println s!"Listening on:"
  IO.println s!"http://{addr}/hello-world"
  IO.println s!"http://{addr}/something-else"
  IO.println s!"curl --json '\{ \"id\": \"1\", \"content\": \"test\" }' \"http://{addr}/create-something\""
  IO.println s!"http://{addr}/something-from-query?something=hello"
  IO.println s!"curl --json '\{ \"id\": \"1\", \"content\": \"test\" }' \"http://{addr}/without-attributes?something=hello\""

  let router := HTTP.Router.empty
    |>.addRoute helloWorld.route
    |>.addRoute somethingElse.route
    |>.addRoute createSomething.route
    |>.addRoute exampleOfQueryInput.route
    |>.addRoute (HTTP.Route.json "POST" "/without-attributes" withoutAttributes)

  let server := HTTP.Server.new
    |>.addEndpoints router.toEndpoints
    |>.addEndpoint (HTTP.Endpoint.getPure "/pure" (fun req => HTTP.Response.text s!"Pure response for {req.path}"))
  server.serve addr
