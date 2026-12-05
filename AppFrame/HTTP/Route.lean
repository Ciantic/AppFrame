module

public import AppFrame.HTTP.Core
public import AppFrame.Zod.Core

namespace AppFrame.HTTP

/-- Route-level metadata that middlewares can inspect or update when attached to a `Route`. -/
public structure RouteMeta where
  operationId : Option String := none
  batchable : Bool := true
  transactional : Bool := false
  permissions : List String := []
  tenantPermissions : List String := []
  requireAuth : Bool := false
  querySchema : Option AppFrame.Zod.ZodExpr := none
  bodySchema : Option AppFrame.Zod.ZodExpr := none
  outputSchema : Option AppFrame.Zod.ZodExpr := none
  deriving Repr, BEq

/-- A composable middleware adapting a `Handler SIn` into a `Handler SOut`,
optionally updating route-level metadata (`RouteMeta`).
Non-enriching middlewares use `Middleware S S`. -/
public structure Middleware (SOut : Type) (SIn : Type) where
  apply : Handler SIn → Handler SOut
  updateMeta : RouteMeta → RouteMeta := id

/-- Lift a plain handler transformer into a `Middleware` that leaves `RouteMeta` unchanged. -/
public def Middleware.ofFn {SOut SIn : Type} (apply : Handler SIn → Handler SOut) :
    Middleware SOut SIn :=
  { apply }

/-- Return a copy of `mw` that also applies `f` to `RouteMeta` after `mw.updateMeta`. -/
public def Middleware.withMeta {SOut SIn : Type} (mw : Middleware SOut SIn)
    (f : RouteMeta → RouteMeta) : Middleware SOut SIn :=
  { mw with updateMeta := fun m => f (mw.updateMeta m) }

/-- Identity middleware that passes state, requests, and `RouteMeta` through unchanged. -/
public def Middleware.id {S : Type} : Middleware S S :=
  { apply := fun next => next }

/-- Compose two middlewares left-to-right: `mw1` runs first (outer), then `mw2` (inner).
Metadata updates are applied inner-to-outer (`mw2` then `mw1`), so outer middlewares can override inner ones. -/
public def Middleware.andThen {S1 S2 S3 : Type}
    (mw1 : Middleware S1 S2) (mw2 : Middleware S2 S3) : Middleware S1 S3 :=
  { apply := fun next => mw1.apply (mw2.apply next)
    updateMeta := fun m => mw1.updateMeta (mw2.updateMeta m) }

/-- Lift a short-circuiting pre-handler guard into a `Middleware S S`. -/
public def Middleware.guard {S : Type} (g : S → Request → IO (Option Response)) : Middleware S S :=
  Middleware.ofFn fun next state req => do
    if let some res ← g state req then
      return res
    next state req

/-- Wrapper around a validated route input `I` stored in `State.WithCtx (Validated I) S`
so `I` never shadows same-typed fields in `S` via `FromState`. -/
public structure Validated (I : Type) where
  val : I
  deriving Repr, BEq

/-- A composable HTTP route with an open splice point between its outer `middleware`
(which adapts `SOut` into `SIn`, e.g. via validation) and its inner `handle`. -/
public structure Route (SOut : Type) (SIn : Type) where
  method : String
  path : String
  middleware : Middleware SOut SIn
  handle : Handler SIn
  operationId : Option String := none
  batchable : Bool := true
  transactional : Bool := false
  permissions : List String := []
  tenantPermissions : List String := []
  requireAuth : Bool := false
  querySchema : Option AppFrame.Zod.ZodExpr := none
  bodySchema : Option AppFrame.Zod.ZodExpr := none
  outputSchema : Option AppFrame.Zod.ZodExpr := none

/-- Construct a `Route S S` from a plain `Handler S` with identity middleware. -/
public def Route.ofHandler {S : Type} (method path : String) (handler : Handler S) : Route S S :=
  { method
    path
    middleware := Middleware.id
    handle := handler }

/-- Lift a scoped CPS extractor `S → Request → (I → IO Response) → IO Response` into a
state-enriching validation `Middleware S (WithCtx (Validated I) S)`. -/
public def Route.validateCps {S I : Type} (f : S → Request → (I → IO Response) → IO Response) :
    Middleware S (AppFrame.State.WithCtx (Validated I) S) :=
  Middleware.ofFn fun next state req =>
    f state req fun input =>
      next { ctx := { val := input }, inner := state } req

/-- Build a state-enriching validation `Middleware` from an `IO (Except Response I)` validator. -/
public def Route.validateExcept {S I : Type} (f : S → Request → IO (Except Response I)) :
    Middleware S (AppFrame.State.WithCtx (Validated I) S) :=
  Middleware.ofFn fun next state req => do
    match ← f state req with
    | .ok input => next { ctx := { val := input }, inner := state } req
    | .error res => pure res

/-- Extract the `RouteMeta` fields from a `Route`. -/
public def Route.meta {SOut SIn : Type} (route : Route SOut SIn) : RouteMeta :=
  { operationId := route.operationId
    batchable := route.batchable
    transactional := route.transactional
    permissions := route.permissions
    tenantPermissions := route.tenantPermissions
    requireAuth := route.requireAuth
    querySchema := route.querySchema
    bodySchema := route.bodySchema
    outputSchema := route.outputSchema }

/-- Replace the `RouteMeta` fields on a `Route`. -/
public def Route.withMeta {SOut SIn : Type} (route : Route SOut SIn) (m : RouteMeta) : Route SOut SIn :=
  { route with
    operationId := m.operationId
    batchable := m.batchable
    transactional := m.transactional
    permissions := m.permissions
    tenantPermissions := m.tenantPermissions
    requireAuth := m.requireAuth
    querySchema := m.querySchema
    bodySchema := m.bodySchema
    outputSchema := m.outputSchema }

/-- Wrap a `Route` with an outer `Middleware SNew SOut` running before `route.middleware`,
applying `mw.updateMeta` to the route's metadata. -/
public def Route.withMiddleware {SNew SOut SIn : Type} (route : Route SOut SIn)
    (mw : Middleware SNew SOut) : Route SNew SIn :=
  { route.withMeta (mw.updateMeta route.meta) with
    middleware := mw.andThen route.middleware }

/-- Wrap a `Route` with an array of homogeneous outer middlewares applied outer-to-inner (`mws[0]` runs first). -/
public def Route.withMiddlewares {SOut SIn : Type} (route : Route SOut SIn)
    (mws : Array (Middleware SOut SOut)) : Route SOut SIn :=
  mws.foldr (fun mw acc => acc.withMiddleware mw) route

/-- Wrap `route.handle` with an inner `Middleware SIn SIn` (running after `route.middleware`, e.g. after validation),
applying `mw.updateMeta` to the route's metadata. -/
public def Route.withAfterValidation {SOut SIn : Type} (route : Route SOut SIn)
    (mw : Middleware SIn SIn) : Route SOut SIn :=
  { route.withMeta (mw.updateMeta route.meta) with
    handle := mw.apply route.handle }

/-- Convenience helper to wrap `route.handle` with a short-circuiting post-validation guard. -/
public def Route.withAfterValidationGuard {SOut SIn I : Type}
    (route : Route SOut (AppFrame.State.WithCtx (Validated I) SIn))
    (guard : SIn → Request → I → IO (Option Response)) :
    Route SOut (AppFrame.State.WithCtx (Validated I) SIn) :=
  route.withAfterValidation <| Middleware.ofFn fun next w req => do
    if let some res ← guard w.inner req w.ctx.val then
      return res
    next w req

/-- Set the `operationId` on a `Route`. -/
public def Route.withOperationId {SOut SIn : Type} (route : Route SOut SIn) (operationId : String) : Route SOut SIn :=
  { route with operationId := some operationId }

/-- Set whether a `Route` can be invoked inside a batch request. -/
public def Route.withBatchable {SOut SIn : Type} (route : Route SOut SIn) (batchable : Bool) : Route SOut SIn :=
  { route with batchable }

/-- Set whether a `Route` can be invoked inside a batch transaction block. -/
public def Route.withTransactional {SOut SIn : Type} (route : Route SOut SIn) (transactional : Bool) : Route SOut SIn :=
  { route with transactional }

/-- Set the `querySchema` on a `Route`. -/
public def Route.withQuerySchema {SOut SIn : Type} (route : Route SOut SIn)
    (querySchema : AppFrame.Zod.ZodExpr) : Route SOut SIn :=
  { route with querySchema := some querySchema }

/-- Set the `bodySchema` on a `Route`. -/
public def Route.withBodySchema {SOut SIn : Type} (route : Route SOut SIn)
    (bodySchema : AppFrame.Zod.ZodExpr) : Route SOut SIn :=
  { route with bodySchema := some bodySchema }

/-- Set the `outputSchema` on a `Route`. -/
public def Route.withOutputSchema {SOut SIn : Type} (route : Route SOut SIn)
    (outputSchema : AppFrame.Zod.ZodExpr) : Route SOut SIn :=
  { route with outputSchema := some outputSchema }

/-- Compile a `Route SOut SIn` into an erased `Handler SOut`. -/
public def Route.toHandler {SOut SIn : Type} (route : Route SOut SIn) : Handler SOut :=
  route.middleware.apply route.handle

/-- Seal a `Route SOut SIn` into a homogeneous `Route SOut SOut` by folding `middleware` into `handle`. -/
public def Route.seal {SOut SIn : Type} (route : Route SOut SIn) : Route SOut SOut :=
  { route with
    middleware := Middleware.id
    handle := route.toHandler }

/-- Lower a `Route SOut SIn` into a server-ready `Endpoint SOut`. -/
public def Route.toEndpoint {SOut SIn : Type} (route : Route SOut SIn) : Endpoint SOut :=
  { method := route.method
    path := route.path
    handler := route.toHandler }

/-- Marker wrapper for extracting a handler parameter from URL query parameters. -/
public structure Query (α : Type) where
  val : α
  deriving Repr, BEq

/-- Marker wrapper for explicitly extracting a handler parameter from the request body. -/
public structure Body (α : Type) where
  val : α
  deriving Repr, BEq

/-- Route mode for plain-text responses (`FromRequest` default parameter extraction). -/
public structure TextMode

/-- Route mode for JSON responses (`FromRequestBody` default parameter extraction). -/
public structure JsonMode

/-- Typeclass converting a handler return value `R` into `IO Response` for a given route `Mode`. -/
public class IntoResponse (Mode : Type) (R : Type) where
  intoResponse : R → IO Response
  outputSchema? : Option AppFrame.Zod.ZodExpr := none

/-- Typeclass extracting a single handler parameter of type `P` under `Mode`, exposing the
unwrapped value type `V` in `Route S (WithCtx (Validated V) S)` and reconstructing `P` via `toParam`. -/
public class ExtractParam (Mode : Type) (S : Type) (P : Type) (V : outParam Type) where
  withExtracted : S → Request → (V → IO Response) → IO Response
  toParam : V → P
  querySchema? : Option AppFrame.Zod.ZodExpr := none
  bodySchema? : Option AppFrame.Zod.ZodExpr := none

public instance {S I : Type} [FromRequestQuery S I] :
    ExtractParam TextMode S (Query I) I where
  withExtracted := FromRequestQuery.withExtracted
  toParam := Query.mk
  querySchema? := FromRequestQuery.querySchema? S I

public instance {S I : Type} [FromRequestQuery S I] :
    ExtractParam JsonMode S (Query I) I where
  withExtracted := FromRequestQuery.withExtracted
  toParam := Query.mk
  querySchema? := FromRequestQuery.querySchema? S I

public instance {S I : Type} [FromRequestBody S I] :
    ExtractParam TextMode S (Body I) I where
  withExtracted := FromRequestBody.withExtracted
  toParam := Body.mk
  bodySchema? := FromRequestBody.bodySchema? S I

public instance {S I : Type} [FromRequestBody S I] :
    ExtractParam JsonMode S (Body I) I where
  withExtracted := FromRequestBody.withExtracted
  toParam := Body.mk
  bodySchema? := FromRequestBody.bodySchema? S I

public instance (priority := low) {S I : Type} [FromRequest S I] :
    ExtractParam TextMode S I I where
  withExtracted := FromRequest.withExtracted
  toParam := id

public instance (priority := low) {S I : Type} [FromRequestBody S I] :
    ExtractParam JsonMode S I I where
  withExtracted := FromRequestBody.withExtracted
  toParam := id
  bodySchema? := FromRequestBody.bodySchema? S I

/-- Recursive typeclass turning a plain Lean function `F` (with 0 or more non-dependent
parameters) into the `validate` and `handle` stages of a `Route`. -/
public class ToRoute (Mode : Type) (S : Type) (F : Type) (I : outParam Type) where
  validate : S → Request → (I → IO Response) → IO Response
  handle : F → S → Request → I → IO Response
  querySchema? : Option AppFrame.Zod.ZodExpr := none
  bodySchema? : Option AppFrame.Zod.ZodExpr := none
  outputSchema? : Option AppFrame.Zod.ZodExpr := none

public instance (priority := high) {Mode S A B Rest V I : Type}
    [ExtractParam Mode S A V] [ToRoute Mode S (B → Rest) I] :
    ToRoute Mode S (A → B → Rest) (V × I) where
  validate state req k :=
    ExtractParam.withExtracted (Mode := Mode) (P := A) state req fun v =>
      ToRoute.validate (Mode := Mode) (F := B → Rest) state req fun rest =>
        k (v, rest)
  handle f state req := fun (v, rest) =>
    ToRoute.handle (Mode := Mode) (f (ExtractParam.toParam (Mode := Mode) (S := S) v)) state req rest
  querySchema? :=
    ExtractParam.querySchema? Mode S A |>.orElse fun _ => ToRoute.querySchema? Mode S (B → Rest)
  bodySchema? :=
    ExtractParam.bodySchema? Mode S A |>.orElse fun _ => ToRoute.bodySchema? Mode S (B → Rest)
  outputSchema? := ToRoute.outputSchema? Mode S (B → Rest)

public instance {Mode S A R V : Type}
    [ExtractParam Mode S A V] [IntoResponse Mode R] :
    ToRoute Mode S (A → R) V where
  validate state req k :=
    ExtractParam.withExtracted (Mode := Mode) (P := A) state req k
  handle f _ _ v :=
    IntoResponse.intoResponse (Mode := Mode) (f (ExtractParam.toParam (Mode := Mode) (S := S) v))
  querySchema? := ExtractParam.querySchema? Mode S A
  bodySchema? := ExtractParam.bodySchema? Mode S A
  outputSchema? := IntoResponse.outputSchema? Mode R

public instance (priority := low) {Mode S R : Type}
    [IntoResponse Mode R] :
    ToRoute Mode S R Unit where
  validate _ _ k := k ()
  handle r _ _ _ := IntoResponse.intoResponse (Mode := Mode) r
  outputSchema? := IntoResponse.outputSchema? Mode R

/-- Build a `Route S (WithCtx (Validated I) S)` from a plain Lean function `f : F` under `Mode`. -/
public def Route.fromFn (Mode : Type) {S F I : Type} [ToRoute Mode S F I]
    (method path : String) (f : F) : Route S (AppFrame.State.WithCtx (Validated I) S) :=
  { method
    path
    middleware := Route.validateCps (ToRoute.validate (Mode := Mode) (F := F))
    handle := fun w req => ToRoute.handle (Mode := Mode) f w.inner req w.ctx.val
    querySchema := ToRoute.querySchema? Mode S F
    bodySchema := ToRoute.bodySchema? Mode S F
    outputSchema := ToRoute.outputSchema? Mode S F }

/-- Build a plain-text `Route` from a function returning `String` or `IO String`. -/
public def Route.text {S F I : Type} [ToRoute TextMode S F I]
    (method path : String) (f : F) : Route S (AppFrame.State.WithCtx (Validated I) S) :=
  Route.fromFn TextMode method path f

/-- Build a JSON `Route` from a function returning `α` or `IO α`. -/
public def Route.json {S F I : Type} [ToRoute JsonMode S F I]
    (method path : String) (f : F) : Route S (AppFrame.State.WithCtx (Validated I) S) :=
  Route.fromFn JsonMode method path f

end AppFrame.HTTP
