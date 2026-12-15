module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Repository.Insertable
public import AppFrame.Repository.Insertable.SQLx
public import AppFrame.Repository.Authorization
public import AppFrame.HTTP
public import AppFrame.SQLx.Core

namespace AppFrame.Repository.Insertable.HTTP

open AppFrame.Repository.Insertable

/-- Typed HTTP errors raised by `publicInsertRoute` and `insertRoute`. -/
@[http_error emptyBatch 400 "Insert request must contain at least one record.",
  http_error batchTooLarge 400,
  http_error duplicateKey 400,
  http_error conflict 409,
  http_error foreignKeyViolation 409]
public inductive InsertHttpError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | conflict (message : String)
  | foreignKeyViolation (message : String)
  deriving Repr, BEq, AppFrame.HTTP.HttpError

/-- Map a domain `InsertError` to an `InsertHttpError`. -/
public def insertErrorToHttpError : InsertError → InsertHttpError
  | .emptyBatch => .emptyBatch
  | .batchTooLarge actual max => .batchTooLarge actual max
  | .duplicateKey detail => .duplicateKey detail
  | .conflict msg => .conflict msg
  | .foreignKeyViolation msg => .foreignKeyViolation msg
  | .sqlError msg => .conflict msg

/-- Compute the default `operationId` for an `Insertable` model `M` (e.g. `Invoice` → `"insertInvoice"`). -/
public def defaultInsertOperationId (M : Type) [Insertable M] : String :=
  match (Insertable.entityName M).toList with
  | [] => "insert"
  | c :: rest => s!"insert{String.ofList (c.toUpper :: rest)}"

private def insertRouteErrors : Array AppFrame.HTTP.RouteErrorSpec :=
  let e1 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.InvalidJsonError
  let e2 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.ValidationFailedError
  let e3 := AppFrame.HTTP.HttpError.errorSpecs InsertHttpError
  AppFrame.HTTP.appendUniqueErrors (AppFrame.HTTP.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `POST` `HTTP.Route` for an `Insertable` model `M`.
Stage 1 decodes `Array (Insertable.Insert M)`, validates each element via `Validatable`,
and checks batch preconditions (non-empty, `maxBatchSize`, duplicate keys);
the open `afterValidation` splice point allows post-validation guards (such as tenant/global
authorization) to run before SQL execution; Stage 2 executes `db.insert` and returns
`201 Created` with `Array (Insertable.Key M)` (or `409 Conflict` on unique/FK violations).
For authenticated routes, use `insertRoute` (requires `InsertAuthorizer S M`), or
`AppFrame.UserService.Permissions.globalInsertRoute` / `tenantInsertRoute`. -/
public def publicInsertRoute (M : Type) (path : String)
    {S : Type} [Insertable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  let _ := hPath
  let _ := hBatch
  let limits : InsertLimits := { maxBatchSize }
  let opId := operationId.getD (defaultInsertOperationId M)
  let validateMw :
      AppFrame.HTTP.Middleware S
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
    AppFrame.HTTP.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Insertable.Insert M))) with
      | .error err =>
        return .error (AppFrame.HTTP.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.HTTP.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.HTTP.HttpError.toResponse (insertErrorToHttpError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.HTTP.Handler
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
    fun w _req => do
      let db : AppFrame.SQLx.Db := AppFrame.State.FromState.fromState w.inner
      match ← AppFrame.SQLx.Db.insert (M := M) db w.ctx.val limits with
      | .ok keys =>
        return AppFrame.HTTP.Response.json keys (status := 201)
      | .error err =>
        return AppFrame.HTTP.HttpError.toResponse (insertErrorToHttpError err)
  { method := "POST"
    path
    middleware := validateMw
    handle := handleFn
    metadata := {
      operationId := some opId
      batchable
      transactional
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Insertable.Insert M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Insertable.Key M)))
      errors := insertRouteErrors
    } }

/-- Build an authorized composable `POST` `HTTP.Route` for an `Insertable` model `M`,
dispatching authorization to the `InsertAuthorizer S M` instance for state `S`. -/
public def insertRoute (M : Type) (path : String)
    {S : Type} [Insertable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.Repository.InsertAuthorizer S M]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  let base := publicInsertRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AppFrame.Repository.withInsertAuthorizer M base

end AppFrame.Repository.Insertable.HTTP
