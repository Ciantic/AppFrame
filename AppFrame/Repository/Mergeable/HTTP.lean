module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Repository.Mergeable
public import AppFrame.Repository.Mergeable.SQLx
public import AppFrame.Repository.Authorization
public import AppFrame.HTTP
public import AppFrame.SQLx.Core

namespace AppFrame.Repository.Mergeable.HTTP

open AppFrame.Repository.Mergeable

/-- Typed HTTP errors raised by `publicMergeRoute` and `mergeRoute`. -/
@[http_error emptyBatch 400 "Merge request must contain at least one record.",
  http_error batchTooLarge 400,
  http_error duplicateKey 400,
  http_error notFound 404,
  http_error versionConflict 409,
  http_error conflict 409,
  http_error foreignKeyViolation 409]
public inductive MergeHttpError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | conflict (message : String)
  | foreignKeyViolation (message : String)
  deriving Repr, BEq, AppFrame.HTTP.HttpError

/-- Map a domain `MergeError` to a `MergeHttpError`. -/
public def mergeErrorToHttpError : MergeError → MergeHttpError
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

private def mergeRouteErrors : Array AppFrame.HTTP.RouteErrorSpec :=
  let e1 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.InvalidJsonError
  let e2 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.ValidationFailedError
  let e3 := AppFrame.HTTP.HttpError.errorSpecs MergeHttpError
  AppFrame.HTTP.appendUniqueErrors (AppFrame.HTTP.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `PUT` `HTTP.Route` for a `Mergeable` model `M`.
Stage 1 decodes `Array (Mergeable.Merge M)`, validates each element via `Validatable`,
and checks batch preconditions (non-empty, `maxBatchSize`, duplicate keys);
the open `afterValidation` splice point allows post-validation guards (such as tenant/global
authorization) to run before SQL execution; Stage 2 executes `db.merge` and returns
`200 OK` with `Array (MergeOutcome (Mergeable.Result M))` (or `404 Not Found` / `409 Conflict`
on missing rows, version conflicts, or unique/FK violations).
For authenticated routes, use `mergeRoute` (requires `MergeAuthorizer S M`), or
`AppFrame.UserService.Permissions.globalMergeRoute` / `tenantMergeRoute`. -/
public def publicMergeRoute (M : Type) (path : String)
    {S : Type} [Mergeable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
  let _ := hPath
  let _ := hBatch
  let limits : MergeLimits := { maxBatchSize }
  let opId := operationId.getD (defaultMergeOperationId M)
  let validateMw :
      AppFrame.HTTP.Middleware S
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
    AppFrame.HTTP.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Mergeable.Merge M))) with
      | .error err =>
        return .error (AppFrame.HTTP.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.HTTP.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.HTTP.HttpError.toResponse (mergeErrorToHttpError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.HTTP.Handler
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
    fun w _req => do
      let db : AppFrame.SQLx.Db := AppFrame.State.FromState.fromState w.inner
      match ← AppFrame.SQLx.Db.merge (M := M) db w.ctx.val limits with
      | .ok results =>
        return AppFrame.HTTP.Response.json results (status := 200)
      | .error err =>
        return AppFrame.HTTP.HttpError.toResponse (mergeErrorToHttpError err)
  { method := "PUT"
    path
    middleware := validateMw
    handle := handleFn
    metadata := {
      operationId := some opId
      batchable
      transactional
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Mergeable.Merge M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (MergeOutcome (Mergeable.Result M))))
      errors := mergeRouteErrors
    } }

/-- Build an authorized composable `PUT` `HTTP.Route` for a `Mergeable` model `M`,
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
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Mergeable.Merge M))) S) :=
  let base := publicMergeRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AppFrame.Repository.withMergeAuthorizer M base

end AppFrame.Repository.Mergeable.HTTP
