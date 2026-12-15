module

public meta import Lean
public import AppFrame.Api.Attributes

namespace AppFrame.HTTP

namespace Attr
syntax (name := http_route) &"http_route" ident (ident)? str : attr
end Attr

meta section

private def validHttpMethods : List String :=
  ["GET", "POST", "PUT", "DELETE", "PATCH"]

private def validCodecs : List String :=
  ["json", "text"]

private structure HttpRouteConfig where
  codec : String
  method : String
  path : String

private def parseHttpRouteConfig (stx : Lean.Syntax) : Lean.CoreM HttpRouteConfig := do
  let (codec, method) :=
    match stx[2].getOptional? with
    | none => ("json", stx[1].getId.toString.toUpper)
    | some methodStx => (stx[1].getId.toString.toLower, methodStx.getId.toString.toUpper)
  if !(codec ∈ validCodecs) then
    throwError "invalid codec `{codec}` in @[http_route]; expected one of {validCodecs}"
  if !(method ∈ validHttpMethods) then
    throwError "invalid HTTP method `{method}` in @[http_route]; expected one of {validHttpMethods}"
  let path ←
    match stx[3].isStrLit? with
    | some p => pure p
    | none => throwError "invalid @[http_route] syntax; expected path string literal"
  return { codec, method, path }

meta initialize Lean.registerBuiltinAttribute {
  name := `http_route
  descr := "Derive `<decl>.route` (with HTTP binding) and `<decl>.handler` from `@[http_route (json|text)? <method> \"/path\"]`"
  applicationTime := .afterCompilation
  add := fun decl stx _kind => do
    let cfg ← parseHttpRouteConfig stx
    if cfg.codec == "text" then
      AppFrame.Api.buildDerivedRoute decl "http_route" (some (cfg.method, cfg.path))
        ``AppFrame.Api.TextMode ``AppFrame.Api.FromRequest
    else
      AppFrame.Api.buildDerivedRoute decl "http_route" (some (cfg.method, cfg.path))
        ``AppFrame.Api.JsonMode ``AppFrame.Api.FromRequestBody
    AppFrame.Api.buildDerivedHandler decl "http_route"
}

end

end AppFrame.HTTP
