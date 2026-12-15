module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Repository.Mergeable
public import AppFrame.Repository.Mergeable.SQLx
public import AppFrame.Repository.Authorization
public import AppFrame.Api
public import AppFrame.SQLx.Core

namespace AppFrame.Repository.Mergeable.Api

open AppFrame.Repository.Mergeable

/-- Typed API errors raised by `publicMergeRoute` and `mergeRoute`. -/
@[api_error emptyBatch 400 "Merge request must contain at least one record.",
  api_error batchTooLarge 400,
  api_error duplicateKey 400,
  api_error notFound 404,
  api_error versionConflict 409,
  api_error conflict 409,
  api_error foreignKeyViolation 409]
public inductive MergeApiError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | conflict (message : String)
  | foreignKeyViolation (message : String)
  deriving Repr, BEq, AppFrame.Api.ApiError

/-- Map a domain `MergeError` to a `MergeApiError`. -/
public def mergeErrorToApiError : MergeError → MergeApiError
  | .emptyBatch => .emptyBatch
  | .batchTooLarge actual max => .batchTooLarge actual max
  | .duplicateKey detail => .duplicateKey detail
  | .notFound detail => .notFound detail
  | .versionConflict detail => .versionConflict detail
  | .conflict msg => .conflict msg
  | .foreignKeyViolation msg => .foreignKeyViolation msg
  | .sqlError msg => .conflict msg

/-- Compute the default `operationId` for a `Mergeable` model `M` (e.g. `Invoice` → `"mergeInvoice"`). -/
public def defaultMergeOperationId (M : Type) [Mergeable M] : String :=
  match (Mergeable.entityName M).toList with
  | [] => "merge"
  | c :: rest => s!"merge{String.ofList (c.toUpper :: rest)}"

private def mergeRouteErrors : Array AppFrame.Api.RouteErrorSpec :=
  let e1 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.InvalidJsonError
  let e2 := AppFrame.Api.ApiError.errorSpecs AppFrame.Api.ValidationFailedError
  let e3 := AppFrame.Api.ApiError.errorSpecs MergeApiError
  AppFrame.Api.appendUniqueErrors (AppFrame.Api.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `Api.Route` (`PUT`) for a `Mergeable` model `M`. -/
public def publicMergeRoute (M : Type) (path : String)
    {S : Type} [Mergeable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
  let _ := hPath
  let _ := hBatch
  let limits : MergeLimits := { maxBatchSize }
  let opId := operationId.getD (defaultMergeOperationId M)
  let validateMw :
      AppFrame.Api.Middleware S
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
    AppFrame.Api.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Mergeable.Merge M))) with
      | .error err =>
        return .error (AppFrame.Api.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.Api.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.Api.ApiError.toResponse (mergeErrorToApiError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.Api.Handler
        (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
    fun w _req => do
      let db : AppFrame.SQLx.Db := AppFrame.State.FromState.fromState w.inner
      match ← AppFrame.SQLx.Db.merge (M := M) db w.ctx.val limits with
      | .ok results =>
        return AppFrame.Api.Response.json results (status := 200)
      | .error err =>
        return AppFrame.Api.ApiError.toResponse (mergeErrorToApiError err)
  { operationId := opId
    http? := some { method := "PUT", path }
    middleware := validateMw
    handle := handleFn
    metadata := {
      batchable
      transactional
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Mergeable.Merge M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (MergeOutcome (Mergeable.Result M))))
      errors := mergeRouteErrors
    } }

/-- Build an authorized composable `Api.Route` (`PUT`) for a `Mergeable` model `M`,
dispatching authorization to the `MergeAuthorizer S M` instance for state `S`. -/
public def mergeRoute (M : Type) (path : String)
    {S : Type} [Mergeable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.Repository.MergeAuthorizer S M]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.Api.Route S (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array (Mergeable.Merge M))) S) :=
  let base := publicMergeRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AppFrame.Repository.withMergeAuthorizer M base

end AppFrame.Repository.Mergeable.Api
