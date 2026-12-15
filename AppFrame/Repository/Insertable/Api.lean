module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Repository.Insertable
public import AppFrame.Repository.Insertable.SQLx
public import AppFrame.Repository.Authorization
public import AppFrame.Api
public import AppFrame.SQLx.Core

namespace AppFrame.Repository.Insertable.Api

open AppFrame.Repository.Insertable

/-- Typed API errors raised by `publicInsertRoute` and `insertRoute`. -/
@[api_error emptyBatch 400 "Insert request must contain at least one record.",
  api_error batchTooLarge 400,
  api_error duplicateKey 400,
  api_error conflict 409,
  api_error foreignKeyViolation 409]
public inductive InsertApiError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | conflict (message : String)
  | foreignKeyViolation (message : String)
  deriving Repr, BEq, AppFrame.Api.ApiError

/-- Map a domain `InsertError` to an `InsertApiError`. -/
public def insertErrorToApiError : InsertError → InsertApiError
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

private def insertRouteErrors : Array AppFrame.Api.RouteErrorSpec :=
  let e1 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.InvalidJsonError
  let e2 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.ValidationFailedError
  let e3 := AppFrame.Api.ApiError.errorSpecs InsertApiError
  AppFrame.Api.appendUniqueErrors (AppFrame.Api.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `Api.Route` (`POST`) for an `Insertable` model `M`. -/
public def publicInsertRoute (M : Type) (path : String)
    {S : Type} [Insertable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
  let _ := hPath
  let _ := hBatch
  let limits : InsertLimits := { maxBatchSize }
  let opId := operationId.getD (defaultInsertOperationId M)
  let validateMw :
      AppFrame.Api.Middleware S
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
    AppFrame.Api.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Insertable.Insert M))) with
      | .error err =>
        return .error (AppFrame.Api.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.Api.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.Api.ApiError.toResponse (insertErrorToApiError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.Api.Handler
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
    fun w _req => do
      let db : AppFrame.SQLx.Db := AppFrame.State.FromState.fromState w.inner
      match ← AppFrame.SQLx.Db.insert (M := M) db w.ctx.val limits with
      | .ok keys =>
        return AppFrame.Api.Response.json keys (status := 201)
      | .error err =>
        return AppFrame.Api.ApiError.toResponse (insertErrorToApiError err)
  { operationId := opId
    http? := some { method := "POST", path }
    middleware := validateMw
    handle := handleFn
    metadata := {
      batchable
      transactional
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Insertable.Insert M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Insertable.Key M)))
      errors := insertRouteErrors
    } }

/-- Build an authorized composable `Api.Route` (`POST`) for an `Insertable` model `M`,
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
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert M))) S) :=
  let base := publicInsertRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AppFrame.Repository.withInsertAuthorizer M base

end AppFrame.Repository.Insertable.Api
