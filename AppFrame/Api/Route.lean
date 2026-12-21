module

public import AppFrame.Api.Core
public import AppFrame.Repository.Queryable.Schema
public import AppFrame.Schema.Core

namespace AppFrame.Api

/-- Optional HTTP transport binding (`method` and `path`) attached to an `Api.Route`. -/
public structure HttpBinding where
  method : String
  path : String
  deriving Repr, BEq, Inhabited

/-- Route-level metadata that middlewares can inspect or update when attached to a `Route`. -/
public structure RouteMeta where
  batchable : Bool := true
  transactional : Bool := false
  databaseKeys : List Lean.Name := []
  permissions : List String := []
  scopedPermissions : List String := []
  requireAuth : Bool := false
  querySchema : Option AppFrame.Schema.SchemaExpr := none
  bodySchema : Option AppFrame.Schema.SchemaExpr := none
  outputSchema : Option AppFrame.Schema.SchemaExpr := none
  extraSchemas : Array AppFrame.Schema.SchemaExpr := #[]
  queryRoute : Option AppFrame.Repository.Queryable.QueryRouteSpec := none
  errors : Array RouteErrorSpec := #[]
  deriving Repr, BEq, Inhabited

/-- Append error specs to `m.errors`, deduplicating exact matches. -/
public def RouteMeta.addErrors (m : RouteMeta) (extra : Array RouteErrorSpec) : RouteMeta :=
  { m with errors := appendUniqueErrors m.errors extra }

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

/-- Typeclass lifting a function whose parameters are resolved via `FromRequest S`
and returning `IO Unit` into a pre-handler `Handler S → Handler S` transformer. -/
public class ToBefore (S : Type) (F : Type) where
  apply : F → Handler S → Handler S

public instance (priority := low) {S : Type} : ToBefore S (IO Unit) where
  apply act next state req := do
    act
    next state req

public instance (priority := high) {S A Rest : Type}
    [FromRequest S A] [ToBefore S Rest] :
    ToBefore S (A → Rest) where
  apply f next state req :=
    FromRequest.withExtracted state req fun a =>
      ToBefore.apply (f a) next state req

/-- Lift a pre-handler side effect into a `Middleware S S`. -/
public def Middleware.before {S : Type} (f : S → Request → IO Unit) : Middleware S S :=
  Middleware.ofFn fun next state req => do
    f state req
    next state req

/-- Lift a dependency-injected `IO Unit` function (e.g. `(reqId : RequestId) → (req : Request) → IO Unit`)
into a `Middleware S S`. -/
public def Middleware.beforeFn {S F : Type} [ToBefore S F] (f : F) : Middleware S S :=
  Middleware.ofFn (ToBefore.apply f)

/-- Lift a pure `S → Request → α` extractor into a state-enriching `Middleware S (WithCtx α S)`. -/
public def Middleware.provide {S α : Type} (f : S → Request → α) :
    Middleware S (AppFrame.State.WithCtx α S) :=
  Middleware.ofFn fun next state req =>
    next { ctx := f state req, inner := state } req

/-- Lift a pure `Request → α` extractor into a state-enriching `Middleware S (WithCtx α S)`. -/
public def Middleware.provideRequest {S α : Type} (f : Request → α) :
    Middleware S (AppFrame.State.WithCtx α S) :=
  Middleware.provide fun _ req => f req

/-- Lift an `IO`-based `S → Request → IO α` extractor into a state-enriching
`Middleware S (WithCtx α S)`. -/
public def Middleware.provideIO {S α : Type} (f : S → Request → IO α) :
    Middleware S (AppFrame.State.WithCtx α S) :=
  Middleware.ofFn fun next state req => do
    let ctx ← f state req
    next { ctx, inner := state } req

/-- Lift a fallible `S → Request → IO (Except Response α)` extractor into a state-enriching
`Middleware S (WithCtx α S)` that short-circuits with the `Response` on `.error`. -/
public def Middleware.provideExcept {S α : Type} (f : S → Request → IO (Except Response α)) :
    Middleware S (AppFrame.State.WithCtx α S) :=
  Middleware.ofFn fun next state req => do
    match ← f state req with
    | .ok ctx => next { ctx, inner := state } req
    | .error res => pure res

/-- Wrapper around a validated route input `I` stored in `State.WithCtx (Validated I) S`
so `I` never shadows same-typed fields in `S` via `FromState`. -/
public structure Validated (I : Type) where
  val : I
  deriving Repr, BEq

/-- A composable transport-agnostic route with a required `operationId`, optional `http?` binding,
and an open splice point between its outer `middleware` (which adapts `SOut` into `SIn`, e.g. via
validation) and its inner `handle`. -/
public structure Route (SOut : Type) (SIn : Type) where
  operationId : String
  http? : Option HttpBinding := none
  middleware : Middleware SOut SIn
  handle : Handler SIn
  metadata : RouteMeta := {}

/-- Construct a `Route S S` from a plain `Handler S` with identity middleware. -/
public def Route.ofHandler {S : Type} (operationId : String) (handler : Handler S)
    (http? : Option HttpBinding := none) : Route S S :=
  { operationId
    http?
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

/-- Replace the `RouteMeta` on a `Route`. -/
public def Route.withMeta {SOut SIn : Type} (route : Route SOut SIn) (m : RouteMeta) : Route SOut SIn :=
  { route with metadata := m }

/-- Wrap a `Route` with an outer `Middleware SNew SOut` running before `route.middleware`,
applying `mw.updateMeta` to the route's metadata. -/
public def Route.withMiddleware {SNew SOut SIn : Type} (route : Route SOut SIn)
    (mw : Middleware SNew SOut) : Route SNew SIn :=
  { route with
    middleware := mw.andThen route.middleware
    metadata := mw.updateMeta route.metadata }

/-- Wrap a `Route` with an array of homogeneous outer middlewares applied outer-to-inner (`mws[0]` runs first). -/
public def Route.withMiddlewares {SOut SIn : Type} (route : Route SOut SIn)
    (mws : Array (Middleware SOut SOut)) : Route SOut SIn :=
  mws.foldr (fun mw acc => acc.withMiddleware mw) route

/-- Wrap `route.handle` with an inner `Middleware SIn SIn` (running after `route.middleware`, e.g. after validation),
applying `mw.updateMeta` to the route's metadata. -/
public def Route.withAfterValidation {SOut SIn : Type} (route : Route SOut SIn)
    (mw : Middleware SIn SIn) : Route SOut SIn :=
  { route with
    handle := mw.apply route.handle
    metadata := mw.updateMeta route.metadata }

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
  { route with operationId }

/-- Attach or override the HTTP transport binding (`method`, `path`) on a `Route`. -/
public def Route.withHttp {SOut SIn : Type} (route : Route SOut SIn) (method path : String) : Route SOut SIn :=
  { route with http? := some { method, path } }

/-- Remove the HTTP transport binding from a `Route`. -/
public def Route.withoutHttp {SOut SIn : Type} (route : Route SOut SIn) : Route SOut SIn :=
  { route with http? := none }

/-- Set whether a `Route` can be invoked inside a batch request. -/
public def Route.withBatchable {SOut SIn : Type} (route : Route SOut SIn) (batchable : Bool) : Route SOut SIn :=
  { route with metadata := { route.metadata with batchable } }

/-- Set whether a `Route` can be invoked inside a batch transaction block. -/
public def Route.withTransactional {SOut SIn : Type} (route : Route SOut SIn) (transactional : Bool) : Route SOut SIn :=
  { route with metadata := { route.metadata with transactional } }

/-- Database requirements are internal to dispatch and never supplied by clients. -/
public def Route.withDatabaseKeys {SOut SIn : Type} (route : Route SOut SIn)
    (keys : List Lean.Name) : Route SOut SIn :=
  { route with metadata := { route.metadata with databaseKeys := keys ++ route.metadata.databaseKeys } }

/-- Set the `querySchema` on a `Route`. -/
public def Route.withQuerySchema {SOut SIn : Type} (route : Route SOut SIn)
    (querySchema : AppFrame.Schema.SchemaExpr) : Route SOut SIn :=
  { route with metadata := { route.metadata with querySchema := some querySchema } }

/-- Set the `bodySchema` on a `Route`. -/
public def Route.withBodySchema {SOut SIn : Type} (route : Route SOut SIn)
    (bodySchema : AppFrame.Schema.SchemaExpr) : Route SOut SIn :=
  { route with metadata := { route.metadata with bodySchema := some bodySchema } }

/-- Set the `outputSchema` on a `Route`. -/
public def Route.withOutputSchema {SOut SIn : Type} (route : Route SOut SIn)
    (outputSchema : AppFrame.Schema.SchemaExpr) : Route SOut SIn :=
  { route with metadata := { route.metadata with outputSchema := some outputSchema } }

/-- Append error specs to a `Route`'s metadata, deduplicating exact matches. -/
public def Route.withErrorSpecs {SOut SIn : Type} (route : Route SOut SIn)
    (errors : Array RouteErrorSpec) : Route SOut SIn :=
  { route with metadata := route.metadata.addErrors errors }

/-- Compile a `Route SOut SIn` into an erased `Handler SOut`. -/
public def Route.toHandler {SOut SIn : Type} (route : Route SOut SIn) : Handler SOut :=
  route.middleware.apply route.handle

/-- Seal a `Route SOut SIn` into a homogeneous `Route SOut SOut` by folding `middleware` into `handle`. -/
public def Route.seal {SOut SIn : Type} (route : Route SOut SIn) : Route SOut SOut :=
  { route with
    middleware := Middleware.id
    handle := route.toHandler }

/-- Marker wrapper for extracting a handler parameter from query parameters. -/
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
  outputSchema? : Option AppFrame.Schema.SchemaExpr := none
  errors : Array RouteErrorSpec := #[]

/-- Typeclass extracting a single handler parameter of type `P` under `Mode`, exposing the
unwrapped value type `V` in `Route S (WithCtx (Validated V) S)` and reconstructing `P` via `toParam`. -/
public class ExtractParam (Mode : Type) (S : Type) (P : Type) (V : outParam Type) where
  withExtracted : S → Request → (V → IO Response) → IO Response
  toParam : V → P
  querySchema? : Option AppFrame.Schema.SchemaExpr := none
  bodySchema? : Option AppFrame.Schema.SchemaExpr := none
  databaseKeys : List Lean.Name := []
  errors : Array RouteErrorSpec := #[]

public instance {S I : Type} [FromRequestQuery S I] :
    ExtractParam TextMode S (Query I) I where
  withExtracted := FromRequestQuery.withExtracted
  toParam := Query.mk
  querySchema? := FromRequestQuery.querySchema? S I
  errors := FromRequestQuery.errors S I

public instance {S I : Type} [FromRequestQuery S I] :
    ExtractParam JsonMode S (Query I) I where
  withExtracted := FromRequestQuery.withExtracted
  toParam := Query.mk
  querySchema? := FromRequestQuery.querySchema? S I
  errors := FromRequestQuery.errors S I

public instance {S I : Type} [FromRequestBody S I] :
    ExtractParam TextMode S (Body I) I where
  withExtracted := FromRequestBody.withExtracted
  toParam := Body.mk
  databaseKeys := FromRequestBody.databaseKeys S I
  bodySchema? := FromRequestBody.bodySchema? S I
  errors := FromRequestBody.errors S I

public instance {S I : Type} [FromRequestBody S I] :
    ExtractParam JsonMode S (Body I) I where
  withExtracted := FromRequestBody.withExtracted
  toParam := Body.mk
  databaseKeys := FromRequestBody.databaseKeys S I
  bodySchema? := FromRequestBody.bodySchema? S I
  errors := FromRequestBody.errors S I

public instance (priority := low) {S I : Type} [FromRequest S I] :
    ExtractParam TextMode S I I where
  withExtracted := FromRequest.withExtracted
  toParam := id
  errors := FromRequest.errors S I

public instance (priority := low) {S I : Type} [FromRequestBody S I] :
    ExtractParam JsonMode S I I where
  withExtracted := FromRequestBody.withExtracted
  toParam := id
  databaseKeys := FromRequestBody.databaseKeys S I
  bodySchema? := FromRequestBody.bodySchema? S I
  errors := FromRequestBody.errors S I

/-- Recursive typeclass turning a plain Lean function `F` (with 0 or more non-dependent
parameters) into the `validate` and `handle` stages of a `Route`. -/
public class ToRoute (Mode : Type) (S : Type) (F : Type) (I : outParam Type) where
  validate : S → Request → (I → IO Response) → IO Response
  handle : F → S → Request → I → IO Response
  querySchema? : Option AppFrame.Schema.SchemaExpr := none
  bodySchema? : Option AppFrame.Schema.SchemaExpr := none
  outputSchema? : Option AppFrame.Schema.SchemaExpr := none
  databaseKeys : List Lean.Name := []
  errors : Array RouteErrorSpec := #[]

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
  databaseKeys := ExtractParam.databaseKeys Mode S A ++ ToRoute.databaseKeys Mode S (B → Rest)
  outputSchema? := ToRoute.outputSchema? Mode S (B → Rest)
  errors := appendUniqueErrors (ExtractParam.errors Mode S A) (ToRoute.errors Mode S (B → Rest))

public instance {Mode S A R V : Type}
    [ExtractParam Mode S A V] [IntoResponse Mode R] :
    ToRoute Mode S (A → R) V where
  validate state req k :=
    ExtractParam.withExtracted (Mode := Mode) (P := A) state req k
  handle f _ _ v :=
    IntoResponse.intoResponse (Mode := Mode) (f (ExtractParam.toParam (Mode := Mode) (S := S) v))
  querySchema? := ExtractParam.querySchema? Mode S A
  databaseKeys := ExtractParam.databaseKeys Mode S A
  bodySchema? := ExtractParam.bodySchema? Mode S A
  outputSchema? := IntoResponse.outputSchema? Mode R
  errors := appendUniqueErrors (ExtractParam.errors Mode S A) (IntoResponse.errors Mode R)

public instance (priority := low) {Mode S R : Type}
    [IntoResponse Mode R] :
    ToRoute Mode S R Unit where
  validate _ _ k := k ()
  handle r _ _ _ := IntoResponse.intoResponse (Mode := Mode) r
  outputSchema? := IntoResponse.outputSchema? Mode R
  errors := IntoResponse.errors Mode R

/-- Build a `Route S (WithCtx (Validated I) S)` from a plain Lean function `f : F` under `Mode`. -/
public def Route.fromFn (Mode : Type) {S F I : Type} [ToRoute Mode S F I]
    (operationId : String) (f : F) (http? : Option HttpBinding := none) :
    Route S (AppFrame.State.WithCtx (Validated I) S) :=
  { operationId
    http?
    middleware := Route.validateCps (ToRoute.validate (Mode := Mode) (F := F))
    handle := fun w req => ToRoute.handle (Mode := Mode) f w.inner req w.ctx.val
    metadata := {
      querySchema := ToRoute.querySchema? Mode S F
      bodySchema := ToRoute.bodySchema? Mode S F
      outputSchema := ToRoute.outputSchema? Mode S F
      databaseKeys := ToRoute.databaseKeys Mode S F
      errors := ToRoute.errors Mode S F
    } }

/-- Build a plain-text `Route` from a function returning `String` or `IO String`. -/
public def Route.text {S F I : Type} [ToRoute TextMode S F I]
    (operationId : String) (f : F) (http? : Option HttpBinding := none) :
    Route S (AppFrame.State.WithCtx (Validated I) S) :=
  Route.fromFn TextMode operationId f http?

/-- Build a JSON `Route` from a function returning `α` or `IO α`. -/
public def Route.json {S F I : Type} [ToRoute JsonMode S F I]
    (operationId : String) (f : F) (http? : Option HttpBinding := none) :
    Route S (AppFrame.State.WithCtx (Validated I) S) :=
  Route.fromFn JsonMode operationId f http?

end AppFrame.Api
