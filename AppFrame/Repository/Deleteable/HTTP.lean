module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Repository.Deleteable
public import AppFrame.Repository.Deleteable.SQLx
public import AppFrame.Repository.Authorization
public import AppFrame.HTTP
public import AppFrame.SQLx.Core

namespace AppFrame.Repository.Deleteable.HTTP

open AppFrame.Repository.Deleteable

/-- Typed HTTP errors raised by `publicDeleteRoute` and `deleteRoute`. -/
@[http_error emptyBatch 400 "Delete request must contain at least one record.",
  http_error batchTooLarge 400,
  http_error duplicateKey 400,
  http_error notFound 404,
  http_error versionConflict 409,
  http_error foreignKeyViolation 409,
  http_error conflict 409]
public inductive DeleteHttpError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | foreignKeyViolation (message : String)
  | conflict (message : String)
  deriving Repr, BEq, AppFrame.HTTP.HttpError

/-- Map a domain `DeleteError` to a `DeleteHttpError`. -/
public def deleteErrorToHttpError : DeleteError → DeleteHttpError
  | .emptyBatch => .emptyBatch
  | .batchTooLarge actual max => .batchTooLarge actual max
  | .duplicateKey detail => .duplicateKey detail
  | .notFound detail => .notFound detail
  | .versionConflict detail => .versionConflict detail
  | .foreignKeyViolation msg => .foreignKeyViolation msg
  | .sqlError msg => .conflict msg

/-- Compute the default `operationId` for a `Deleteable` model `M` (e.g. `Invoice` → `"deleteInvoice"`). -/
public def defaultDeleteOperationId (M : Type) [Deleteable M] : String :=
  match (Deleteable.entityName M).toList with
  | [] => "delete"
  | c :: rest => s!"delete{String.ofList (c.toUpper :: rest)}"

private def deleteRouteErrors : Array AppFrame.HTTP.RouteErrorSpec :=
  let e1 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.InvalidJsonError
  let e2 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.ValidationFailedError
  let e3 := AppFrame.HTTP.HttpError.errorSpecs DeleteHttpError
  AppFrame.HTTP.appendUniqueErrors (AppFrame.HTTP.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `DELETE` `HTTP.Route` for a `Deleteable` model `M`.
Stage 1 decodes `Array (Deleteable.Delete M)`, validates each element via `Validatable`,
and checks batch preconditions (non-empty, `maxBatchSize`, duplicate keys);
the open `afterValidation` splice point allows post-validation guards (such as tenant/global
authorization) to run before SQL execution; Stage 2 executes `db.delete` and returns
`200 OK` with `Array (Deleteable.Key M)` (or `404 Not Found` / `409 Conflict` on missing rows,
version conflicts, or foreign key violations).
For authenticated routes, use `deleteRoute` (requires `DeleteAuthorizer S M`), or
`AppFrame.UserService.Permissions.globalDeleteRoute` / `tenantDeleteRoute`. -/
public def publicDeleteRoute (M : Type) (path : String)
    {S : Type} [Deleteable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  let _ := hPath
  let _ := hBatch
  let limits : DeleteLimits := { maxBatchSize }
  let opId := operationId.getD (defaultDeleteOperationId M)
  let validateMw :
      AppFrame.HTTP.Middleware S
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
    AppFrame.HTTP.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Deleteable.Delete M))) with
      | .error err =>
        return .error (AppFrame.HTTP.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.HTTP.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.HTTP.HttpError.toResponse (deleteErrorToHttpError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.HTTP.Handler
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
    fun w _req => do
      let db : AppFrame.SQLx.Db := AppFrame.State.FromState.fromState w.inner
      match ← AppFrame.SQLx.Db.delete (M := M) db w.ctx.val limits with
      | .ok keys =>
        return AppFrame.HTTP.Response.json keys (status := 200)
      | .error err =>
        return AppFrame.HTTP.HttpError.toResponse (deleteErrorToHttpError err)
  { method := "DELETE"
    path
    middleware := validateMw
    handle := handleFn
    metadata := {
      operationId := some opId
      batchable
      transactional
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Deleteable.Delete M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Deleteable.Key M)))
      errors := deleteRouteErrors
    } }

/-- Build an authorized composable `DELETE` `HTTP.Route` for a `Deleteable` model `M`,
dispatching authorization to the `DeleteAuthorizer S M` instance for state `S`. -/
public def deleteRoute (M : Type) (path : String)
    {S : Type} [Deleteable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.Repository.DeleteAuthorizer S M]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Deleteable.Delete M))) S) :=
  let base := publicDeleteRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AppFrame.Repository.withDeleteAuthorizer M base

end AppFrame.Repository.Deleteable.HTTP
