module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Sql.Target
public import AppFrame.Planning
public import AppFrame.Repository.Patchable
public import AppFrame.Repository.Patchable.Db
public import AppFrame.Repository.Authorization
public import AppFrame.Api
public import AppFrame.Database

namespace AppFrame.Repository.Patchable.Api

open AppFrame.Sql (PlanError Dialect)
open AppFrame.Repository.Patchable

/-- Typed API errors raised by `publicPatchRoute` and `patchRoute`. -/
@[api_error emptyBatch 400 "Patch request must contain at least one record.",
  api_error batchTooLarge 400,
  api_error duplicateKey 400,
  api_error emptyPatch 400,
  api_error notFound 404,
  api_error versionConflict 409,
  api_error conflict 409,
  api_error foreignKeyViolation 409,
  api_error databaseBusy 503 "Database is temporarily busy. Please retry later.",
  api_error internalError 500 "Internal server error."]
public inductive PatchApiError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | emptyPatch (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | conflict (message : String)
  | foreignKeyViolation (message : String)
  | databaseBusy
  | internalError
  deriving Repr, BEq, AppFrame.Api.ApiError

/-- Map a domain `PatchError` to a `PatchApiError` (sanitizing internal/generator errors). -/
public def patchErrorToApiError : PatchError → PatchApiError
  | .emptyBatch => .emptyBatch
  | .batchTooLarge actual max => .batchTooLarge actual max
  | .duplicateKey detail => .duplicateKey detail
  | .emptyPatch detail => .emptyPatch detail
  | .notFound detail => .notFound detail
  | .versionConflict detail => .versionConflict detail
  | .conflict msg => .conflict msg
  | .foreignKeyViolation msg => .foreignKeyViolation msg
  | .busy _ => .databaseBusy
  | .defaultGenerationFailed _ _ _ _ => .internalError
  | .planError _ => .internalError
  | .sqlError _ => .internalError

/-- Compute the default `operationId` for a `Patchable` model `M` (e.g. `Invoice` → `"patchInvoice"`). -/
public def defaultPatchOperationId (M : Type) [Patchable M] : String :=
  match (Patchable.entityName M).toList with
  | [] => "patch"
  | c :: rest => s!"patch{String.ofList (c.toUpper :: rest)}"

private def patchRouteErrors : Array AppFrame.Api.RouteErrorSpec :=
  let e1 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.InvalidJsonError
  let e2 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.ValidationFailedError
  let e3 := AppFrame.Api.ApiError.errorSpecs PatchApiError
  AppFrame.Api.appendUniqueErrors (AppFrame.Api.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `Api.Route` (`PATCH`) for a `Patchable` model `M` on the selected database. -/
public def publicPatchRoute (M : Type) (path : String)
    {S : Type} [Patchable M]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S)) := do
  let _ := hPath
  let _ := hBatch
  database.checkTable (Patchable.table M)
  AppFrame.Planning.validateTableSchema database.target (Patchable.table M)
  let limits : PatchLimits := { maxBatchSize }
  let opId := operationId.getD (defaultPatchOperationId M)
  let validateMw :
      AppFrame.Api.Middleware S
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S) :=
    AppFrame.Api.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Patchable.Patch M))) with
      | .error err =>
        return .error (AppFrame.Api.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.Api.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.Api.ApiError.toResponse (patchErrorToApiError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.Api.Handler
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S) :=
    fun w _req => do
      let db : AppFrame.Db := database.get w.inner
      if db.target.backend != database.target.backend then
        return AppFrame.Api.ApiError.toResponse PatchApiError.internalError
      match ← AppFrame.Db.patch (M := M) db w.ctx.val limits with
      | .ok results =>
        return AppFrame.Api.Response.json results (status := 200)
      | .error err =>
        return AppFrame.Api.ApiError.toResponse (patchErrorToApiError err)
  return {
    operationId := opId
    http? := some { method := "PATCH", path }
    middleware := validateMw
    handle := handleFn
    metadata := {
      batchable
      transactional
      databaseKeys := [database.key]
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Patchable.Patch M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Patchable.Result M)))
      errors := patchRouteErrors
    }
  }

/-- Build an authorized composable `Api.Route` (`PATCH`) for a `Patchable` model `M` on the selected database,
dispatching authorization to the `PatchAuthorizer S M` instance for state `S`. -/
public def patchRoute (M : Type) (path : String)
    {S : Type} [Patchable M]
    [AppFrame.Repository.PatchAuthorizer S M]
    (database : RouteDatabase S)
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    Except PlanError
      (AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Patchable.Patch M))) S)) := do
  let base ← publicPatchRoute M path
    (database := database)
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  return AppFrame.Repository.withPatchAuthorizer M base

end AppFrame.Repository.Patchable.Api
