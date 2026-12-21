module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Sql.Target
public import AppFrame.Planning
public import AppFrame.Repository.Deleteable
public import AppFrame.Repository.Deleteable.Db
public import AppFrame.Repository.Authorization
public import AppFrame.Api
public import AppFrame.Database

namespace AppFrame.Repository.Deleteable.Api

open AppFrame.Sql (PlanError Dialect)
open AppFrame.Repository.Deleteable

/-- Typed API errors raised by `publicDeleteRoute` and `deleteRoute`. -/
@[api_error emptyBatch 400 "Delete request must contain at least one record.",
  api_error batchTooLarge 400,
  api_error duplicateKey 400,
  api_error notFound 404,
  api_error versionConflict 409,
  api_error foreignKeyViolation 409,
  api_error databaseBusy 503 "Database is temporarily busy. Please retry later.",
  api_error internalError 500 "Internal server error."]
public inductive DeleteApiError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | foreignKeyViolation (message : String)
  | databaseBusy
  | internalError
  deriving Repr, BEq, AppFrame.Api.ApiError

/-- Map a domain `DeleteError` to a `DeleteApiError`. -/
public def deleteErrorToApiError : DeleteError → DeleteApiError
  | .emptyBatch => .emptyBatch
  | .batchTooLarge actual max => .batchTooLarge actual max
  | .duplicateKey detail => .duplicateKey detail
  | .notFound detail => .notFound detail
  | .versionConflict detail => .versionConflict detail
  | .foreignKeyViolation msg => .foreignKeyViolation msg
  | .busy _ => .databaseBusy
  | .planError _ => .internalError
  | .sqlError _ => .internalError

/-- Compute the default `operationId` for a `Deleteable` model `M` (e.g. `Invoice` → `"deleteInvoice"`). -/
public def defaultDeleteOperationId {b : AppFrame.Sql.Backend} (M : Type) [Deleteable b M] : String :=
  match (Deleteable.entityName b M).toList with
  | [] => "delete"
  | c :: rest => s!"delete{String.ofList (c.toUpper :: rest)}"

private def deleteRouteErrors : Array AppFrame.Api.RouteErrorSpec :=
  let e1 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.InvalidJsonError
  let e2 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.ValidationFailedError
  let e3 := AppFrame.Api.ApiError.errorSpecs DeleteApiError
  AppFrame.Api.appendUniqueErrors (AppFrame.Api.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `Api.Route` (`DELETE`) for a `Deleteable` model `M` on the selected database. -/
public def publicDeleteRoute (M : Type) (path : String)
    {S : Type} {b : AppFrame.Sql.Backend} [Deleteable b M]
    (database : RouteDatabase S b)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete b M))) S)) := do
  let _ := hPath
  let _ := hBatch
  database.checkTable (Deleteable.table b M)
  AppFrame.Planning.validateTableSchema database.target (Deleteable.table b M)
  let limits : DeleteLimits := { maxBatchSize }
  let opId := operationId.getD (defaultDeleteOperationId (b := b) M)
  let validateMw :
      AppFrame.Api.Middleware S
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete b M))) S) :=
    AppFrame.Api.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Deleteable.Delete b M))) with
      | .error err =>
        return .error (AppFrame.Api.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.Api.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (b := b) (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.Api.ApiError.toResponse (deleteErrorToApiError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.Api.Handler
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete b M))) S) :=
    fun w _req => do
      let db : AppFrame.Db b := database.get w.inner
      match ← AppFrame.Db.delete (b := b) (M := M) db w.ctx.val limits with
      | .ok keys =>
        return AppFrame.Api.Response.json keys (status := 200)
      | .error err =>
        return AppFrame.Api.ApiError.toResponse (deleteErrorToApiError err)
  return {
    operationId := opId
    http? := some { method := "DELETE", path }
    middleware := validateMw
    handle := handleFn
    metadata := {
      batchable
      transactional
      databaseKeys := [database.key]
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Deleteable.Delete b M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Deleteable.Key b M)))
      errors := deleteRouteErrors
    }
  }

/-- Build an authorized composable `Api.Route` (`DELETE`) for a `Deleteable` model `M` on the selected database,
dispatching authorization to the `DeleteAuthorizer b S M` instance for state `S`. -/
public def deleteRoute (M : Type) (path : String)
    {S : Type} {b : AppFrame.Sql.Backend} [Deleteable b M]
    [AppFrame.Repository.DeleteAuthorizer b S M]
    (database : RouteDatabase S b)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Deleteable.Delete b M))) S)) := do
  let base ← publicDeleteRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  return AppFrame.Repository.withDeleteAuthorizer (b := b) M base

end AppFrame.Repository.Deleteable.Api
