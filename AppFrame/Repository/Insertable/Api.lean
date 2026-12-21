module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Sql.Target
public import AppFrame.Planning
public import AppFrame.Repository.Insertable
public import AppFrame.Repository.Insertable.Db
public import AppFrame.Repository.Authorization
public import AppFrame.Api
public import AppFrame.Database

namespace AppFrame.Repository.Insertable.Api

open AppFrame.Sql (PlanError Dialect)
open AppFrame.Repository.Insertable

/-- Typed API errors raised by `publicInsertRoute` and `insertRoute`. -/
@[api_error emptyBatch 400 "Insert request must contain at least one record.",
  api_error batchTooLarge 400,
  api_error duplicateKey 400,
  api_error conflict 409,
  api_error foreignKeyViolation 409,
  api_error databaseBusy 503 "Database is temporarily busy. Please retry later.",
  api_error internalError 500 "Internal server error."]
public inductive InsertApiError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | conflict (message : String)
  | foreignKeyViolation (message : String)
  | databaseBusy
  | internalError
  deriving Repr, BEq, AppFrame.Api.ApiError

/-- Map a domain `InsertError` to an `InsertApiError` (sanitizing internal/generator errors). -/
public def insertErrorToApiError : InsertError → InsertApiError
  | .emptyBatch => .emptyBatch
  | .batchTooLarge actual max => .batchTooLarge actual max
  | .duplicateKey detail => .duplicateKey detail
  | .conflict msg => .conflict msg
  | .foreignKeyViolation msg => .foreignKeyViolation msg
  | .busy _ => .databaseBusy
  | .defaultGenerationFailed _ _ _ _ => .internalError
  | .planError _ => .internalError
  | .sqlError _ => .internalError

/-- Compute the default `operationId` for an `Insertable` model `M` (e.g. `Invoice` → `"insertInvoice"`). -/
public def defaultInsertOperationId {b : AppFrame.Sql.Backend} (M : Type) [Insertable b M] : String :=
  match (Insertable.entityName b M).toList with
  | [] => "insert"
  | c :: rest => s!"insert{String.ofList (c.toUpper :: rest)}"

private def insertRouteErrors : Array AppFrame.Api.RouteErrorSpec :=
  let e1 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.InvalidJsonError
  let e2 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.ValidationFailedError
  let e3 := AppFrame.Api.ApiError.errorSpecs InsertApiError
  AppFrame.Api.appendUniqueErrors (AppFrame.Api.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `Api.Route` (`POST`) for an `Insertable` model `M` on the selected database. -/
public def publicInsertRoute (M : Type) (path : String)
    {S : Type} {b : AppFrame.Sql.Backend} [Insertable b M]
    (database : RouteDatabase S b)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert b M))) S)) := do
  let _ := hPath
  let _ := hBatch
  database.checkTable (Insertable.table b M)
  AppFrame.Planning.validateTableSchema database.target (Insertable.table b M)
  let limits : InsertLimits := { maxBatchSize }
  let opId := operationId.getD (defaultInsertOperationId (b := b) M)
  let validateMw :
      AppFrame.Api.Middleware S
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert b M))) S) :=
    AppFrame.Api.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Insertable.Insert b M))) with
      | .error err =>
        return .error (AppFrame.Api.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.Api.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (b := b) (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.Api.ApiError.toResponse (insertErrorToApiError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.Api.Handler
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert b M))) S) :=
    fun w _req => do
      let db : AppFrame.Db b := database.get w.inner
      match ← AppFrame.Db.insert (b := b) (M := M) db w.ctx.val limits with
      | .ok keys =>
        return AppFrame.Api.Response.json keys (status := 201)
      | .error err =>
        return AppFrame.Api.ApiError.toResponse (insertErrorToApiError err)
  return {
    operationId := opId
    http? := some { method := "POST", path }
    middleware := validateMw
    handle := handleFn
    metadata := {
      batchable
      transactional
      databaseKeys := [database.key]
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Insertable.Insert b M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Insertable.Key b M)))
      errors := insertRouteErrors
    }
  }

/-- Build an authorized composable `Api.Route` (`POST`) for an `Insertable` model `M` on the selected database,
dispatching authorization to the `InsertAuthorizer b S M` instance for state `S`. -/
public def insertRoute (M : Type) (path : String)
    {S : Type} {b : AppFrame.Sql.Backend} [Insertable b M]
    [AppFrame.Repository.InsertAuthorizer b S M]
    (database : RouteDatabase S b)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Insertable.Insert b M))) S)) := do
  let base ← publicInsertRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  return AppFrame.Repository.withInsertAuthorizer (b := b) M base

end AppFrame.Repository.Insertable.Api
