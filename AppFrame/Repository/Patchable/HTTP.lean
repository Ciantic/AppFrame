module

public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Repository.Patchable
public import AppFrame.Repository.Patchable.SQLx
public import AppFrame.Repository.Authorization
public import AppFrame.HTTP
public import AppFrame.SQLx.Core

namespace AppFrame.Repository.Patchable.HTTP

open AppFrame.Repository.Patchable

/-- Typed HTTP errors raised by `publicPatchRoute` and `patchRoute`. -/
@[http_error emptyBatch 400 "Patch request must contain at least one record.",
  http_error batchTooLarge 400,
  http_error duplicateKey 400,
  http_error emptyPatch 400,
  http_error notFound 404,
  http_error versionConflict 409,
  http_error conflict 409,
  http_error foreignKeyViolation 409]
public inductive PatchHttpError where
  | emptyBatch
  | batchTooLarge (actual : Nat) (max : Nat)
  | duplicateKey (detail : String)
  | emptyPatch (detail : String)
  | notFound (detail : String)
  | versionConflict (detail : String)
  | conflict (message : String)
  | foreignKeyViolation (message : String)
  deriving Repr, BEq, AppFrame.HTTP.HttpError

/-- Map a domain `PatchError` to a `PatchHttpError`. -/
public def patchErrorToHttpError : PatchError → PatchHttpError
  | .emptyBatch => .emptyBatch
  | .batchTooLarge actual max => .batchTooLarge actual max
  | .duplicateKey detail => .duplicateKey detail
  | .emptyPatch detail => .emptyPatch detail
  | .notFound detail => .notFound detail
  | .versionConflict detail => .versionConflict detail
  | .conflict msg => .conflict msg
  | .foreignKeyViolation msg => .foreignKeyViolation msg
  | .sqlError msg => .conflict msg

/-- Compute the default `operationId` for a `Patchable` model `M` (e.g. `Invoice` → `"patchInvoice"`). -/
public def defaultPatchOperationId (M : Type) [Patchable M] : String :=
  match (Patchable.entityName M).toList with
  | [] => "patch"
  | c :: rest => s!"patch{String.ofList (c.toUpper :: rest)}"

private def patchRouteErrors : Array AppFrame.HTTP.RouteErrorSpec :=
  let e1 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.InvalidJsonError
  let e2 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.ValidationFailedError
  let e3 := AppFrame.HTTP.HttpError.errorSpecs PatchHttpError
  AppFrame.HTTP.appendUniqueErrors (AppFrame.HTTP.appendUniqueErrors e1 e2) e3

/-- Build an unauthenticated composable `PATCH` `HTTP.Route` for a `Patchable` model `M`.
Stage 1 decodes `Array (Patchable.Patch M)`, validates each element via `Validatable`,
and checks batch preconditions (non-empty, `maxBatchSize`, duplicate keys, non-empty patches);
the open `afterValidation` splice point allows post-validation guards (such as tenant/global
authorization) to run before SQL execution; Stage 2 executes `db.patch` and returns
`200 OK` with `Array (Patchable.Result M)` (or `404 Not Found` / `409 Conflict` on missing rows,
version conflicts, or unique/FK violations).
For authenticated routes, use `patchRoute` (requires `PatchAuthorizer S M`), or
`AppFrame.UserService.Permissions.globalPatchRoute` / `tenantPatchRoute`. -/
public def publicPatchRoute (M : Type) (path : String)
    {S : Type} [Patchable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
  let _ := hPath
  let _ := hBatch
  let limits : PatchLimits := { maxBatchSize }
  let opId := operationId.getD (defaultPatchOperationId M)
  let validateMw :
      AppFrame.HTTP.Middleware S
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
    AppFrame.HTTP.Route.validateExcept fun _ req => do
      match (req.json : Except String (Array (Patchable.Patch M))) with
      | .error err =>
        return .error (AppFrame.HTTP.Response.badRequestJson err)
      | .ok rawItems =>
        match AppFrame.Validation.each AppFrame.Validation.validate rawItems with
        | .errors errs =>
          return .error (AppFrame.HTTP.Response.validationError errs)
        | .ok validItems =>
          match checkBatchPreconditions (M := M) validItems limits with
          | .error err =>
            return .error (AppFrame.HTTP.HttpError.toResponse (patchErrorToHttpError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.HTTP.Handler
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
    fun w _req => do
      let db : AppFrame.SQLx.Db := AppFrame.State.FromState.fromState w.inner
      match ← AppFrame.SQLx.Db.patch (M := M) db w.ctx.val limits with
      | .ok results =>
        return AppFrame.HTTP.Response.json results (status := 200)
      | .error err =>
        return AppFrame.HTTP.HttpError.toResponse (patchErrorToHttpError err)
  { method := "PATCH"
    path
    middleware := validateMw
    handle := handleFn
    metadata := {
      operationId := some opId
      batchable
      transactional
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Patchable.Patch M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Patchable.Result M)))
      errors := patchRouteErrors
    } }

/-- Build an authorized composable `PATCH` `HTTP.Route` for a `Patchable` model `M`,
dispatching authorization to the `PatchAuthorizer S M` instance for state `S`. -/
public def patchRoute (M : Type) (path : String)
    {S : Type} [Patchable M]
    [AppFrame.State.FromState S AppFrame.SQLx.Db]
    [AppFrame.Repository.PatchAuthorizer S M]
    (operationId : Option String := none)
    (maxBatchSize : Nat := 1000)
    (batchable : Bool := true)
    (transactional : Bool := true)
    (hPath : path.toList.head? = some '/' := by decide)
    (hBatch : 1 ≤ maxBatchSize := by decide) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Patchable.Patch M))) S) :=
  let base := publicPatchRoute M path
    (operationId := operationId)
    (maxBatchSize := maxBatchSize)
    (batchable := batchable)
    (transactional := transactional)
    (hPath := hPath)
    (hBatch := hBatch)
  AppFrame.Repository.withPatchAuthorizer M base

end AppFrame.Repository.Patchable.HTTP
