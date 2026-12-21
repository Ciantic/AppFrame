module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Sql.Target
public import AppFrame.Planning
public import AppFrame.Repository.Mergeable
public import AppFrame.Repository.Mergeable.Db
public import AppFrame.Repository.Authorization
public import AppFrame.Api
public import AppFrame.Database

namespace AppFrame.Repository.Mergeable.Api

open AppFrame.Sql (PlanError Dialect)
open AppFrame.Repository.Mergeable

/-- Typed API errors raised by `publicMergeRoute` and `mergeRoute`. -/
@[api_error emptyBatch 400 "Merge request must contain at least one record.",
  api_error batchTooLarge 400,
  api_error duplicateKey 400,
  api_error notFound 404,
  api_error versionConflict 409,
  api_error conflict 409,
  api_error foreignKeyViolation 409,
  api_error databaseBusy 503 "Database is temporarily busy. Please retry later.",
  api_error internalError 500 "Internal server error."]
public inductive MergeApiError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | conflict (message : String)
  | foreignKeyViolation (message : String)
  | databaseBusy
  | internalError
  deriving Repr, BEq, AppFrame.Api.ApiError

/-- Map a domain `MergeError` to a `MergeApiError` (sanitizing internal/generator errors). -/
public def mergeErrorToApiError : MergeError → MergeApiError
  | .emptyBatch => .emptyBatch
  | .batchTooLarge actual max => .batchTooLarge actual max
  | .duplicateKey detail => .duplicateKey detail
  | .notFound detail => .notFound detail
  | .versionConflict detail => .versionConflict detail
  | .conflict msg => .conflict msg
  | .foreignKeyViolation msg => .foreignKeyViolation msg
  | .busy _ => .databaseBusy
  | .defaultGenerationFailed _ _ _ _ => .internalError
  | .planError _ => .internalError
  | .sqlError _ => .internalError

/-- Compute the default `operationId` for a `Mergeable` model `M` (e.g. `Invoice` → `"mergeInvoice"`). -/
public def defaultMergeOperationId {b : AppFrame.Sql.Backend} (M : Type) [Mergeable b M] : String :=
  match (Mergeable.entityName b M).toList with
  | [] => "merge"
  | c :: rest => s!"merge{String.ofList (c.toUpper :: rest)}"

private def mergeRouteErrors : Array AppFrame.Api.RouteErrorSpec :=
  let e1 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.InvalidJsonError
  let e2 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.ValidationFailedError
  let e3 := AppFrame.Api.ApiError.errorSpecs MergeApiError
  AppFrame.Api.appendUniqueErrors (AppFrame.Api.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `Api.Route` (`PUT`) for a `Mergeable` model `M` on the selected database. -/
public def publicMergeRoute (M : Type) (path : String)
    {S : Type} {b : AppFrame.Sql.Backend} [Mergeable b M]
    (database : RouteDatabase S b)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge b M))) S)) := do
  let _ := hPath
  let _ := hBatch
  database.checkTable (Mergeable.table b M)
  AppFrame.Planning.validateTableSchema database.target (Mergeable.table b M)
  let limits : MergeLimits := { maxBatchSize }
  let opId := operationId.getD (defaultMergeOperationId (b := b) M)
  let validateMw :
      AppFrame.Api.Middleware S
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge b M))) S) :=
    AppFrame.Api.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Mergeable.Merge b M))) with
      | .error err =>
        return .error (AppFrame.Api.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.Api.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (b := b) (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.Api.ApiError.toResponse (mergeErrorToApiError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.Api.Handler
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge b M))) S) :=
    fun w _req => do
      let db : AppFrame.Db b := database.get w.inner
      match ← AppFrame.Db.merge (b := b) (M := M) db w.ctx.val limits with
      | .ok results =>
        return AppFrame.Api.Response.json results (status := 200)
      | .error err =>
        return AppFrame.Api.ApiError.toResponse (mergeErrorToApiError err)
  return {
    operationId := opId
    http? := some { method := "PUT", path }
    middleware := validateMw
    handle := handleFn
    metadata := {
      batchable
      transactional
      databaseKeys := [database.key]
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Mergeable.Merge b M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (MergeOutcome (Mergeable.Result b M))))
      errors := mergeRouteErrors
    }
  }

/-- Build an authorized composable `Api.Route` (`PUT`) for a `Mergeable` model `M` on the selected database,
dispatching authorization to the `MergeAuthorizer b S M` instance for state `S`. -/
public def mergeRoute (M : Type) (path : String)
    {S : Type} {b : AppFrame.Sql.Backend} [Mergeable b M]
    [AppFrame.Repository.MergeAuthorizer b S M]
    (database : RouteDatabase S b)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge b M))) S)) := do
  let base ← publicMergeRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  return AppFrame.Repository.withMergeAuthorizer (b := b) M base

end AppFrame.Repository.Mergeable.Api
