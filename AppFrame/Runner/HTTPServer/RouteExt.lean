module

public import AppFrame.Runner.HTTPServer.Core

namespace HTTPServer

/-- An extended typed HTTP route with explicit lifecycle stages:
1. `beforeValidation`: guards running before request parsing/validation (return `some res` to short-circuit).
2. `validate`: extracts and validates the request input `I` (scoped CPS so `WithState` resources stay live).
3. `afterValidation`: guards running after `validate` succeeds with the validated input `I`.
4. `handle`: executes the handler with the validated input `I`. -/
public structure RouteExt (S : Type) (I : Type) where
  method : String
  path : String
  beforeValidation : Array (S → Request → IO (Option Response)) := #[]
  validate : S → Request → (I → IO Response) → IO Response
  afterValidation : Array (S → Request → I → IO (Option Response)) := #[]
  handle : S → Request → I → IO Response

/-- Build a CPS `RouteExt.validate` function from an `IO (Except Response I)` validator. -/
public def RouteExt.validateExcept {S I : Type} (f : S → Request → IO (Except Response I)) :
    S → Request → (I → IO Response) → IO Response :=
  fun state req k => do
    match ← f state req with
    | .ok input => k input
    | .error res => pure res

/-- Append a `beforeValidation` guard to a `RouteExt`. -/
public def RouteExt.withBeforeValidation {S I : Type} (route : RouteExt S I)
    (guard : S → Request → IO (Option Response)) : RouteExt S I :=
  { route with beforeValidation := route.beforeValidation.push guard }

/-- Append an `afterValidation` guard to a `RouteExt`. -/
public def RouteExt.withAfterValidation {S I : Type} (route : RouteExt S I)
    (guard : S → Request → I → IO (Option Response)) : RouteExt S I :=
  { route with afterValidation := route.afterValidation.push guard }

/-- Compile a `RouteExt S I` into an erased `Handler S` executing all stages in order. -/
public def RouteExt.toHandler {S I : Type} (route : RouteExt S I) : Handler S :=
  fun state req => do
    for guard in route.beforeValidation do
      if let some res ← guard state req then
        return res
    route.validate state req fun input => do
      for guard in route.afterValidation do
        if let some res ← guard state req input then
          return res
      route.handle state req input

/-- Erase a `RouteExt S I` into a `Route S` for server registration. -/
public def RouteExt.toRoute {S I : Type} (route : RouteExt S I) : Route S :=
  { method := route.method, path := route.path, handler := route.toHandler }

end HTTPServer
