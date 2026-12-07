module

public meta import Lean
public import AppFrame.State.Core
public import AppFrame.Validation
public import AppFrame.Schema.Core
public import AppFrame.Repository.Insertable
public meta import AppFrame.Repository.Insertable.Core
public import AppFrame.Repository.Insertable.SQLx
public import AppFrame.HTTP
public import AppFrame.SQLx.Core

namespace AppFrame.Repository.Insertable.HTTP

open AppFrame.Repository.Insertable

/-- Typed HTTP errors raised by `insertRoute` and `insert_route`. -/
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

/-- Compute the default `operationId` for an `Insertable` model `M` (e.g. `Invoice` → `"invoiceInsert"`). -/
public def defaultInsertOperationId (M : Type) [Insertable M] : String :=
  let name := Insertable.entityName M
  let camel :=
    match name.toList with
    | [] => "insert"
    | c :: rest => String.ofList (c.toLower :: rest)
  s!"{camel}Insert"

/-- Configuration options for `AppFrame.Repository.Insertable.HTTP.insertRoute`. -/
public structure InsertRouteOptions where
  operationId : Option String := none
  limits : InsertLimits := {}
  batchable : Bool := true
  transactional : Bool := true

private def insertRouteErrors : Array AppFrame.HTTP.RouteErrorSpec :=
  let e1 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.InvalidJsonError
  let e2 := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.ValidationFailedError
  let e3 := AppFrame.HTTP.HttpError.errorSpecs InsertHttpError
  AppFrame.HTTP.appendUniqueErrors (AppFrame.HTTP.appendUniqueErrors e1 e2) e3

/-- Build a composable `POST` `HTTP.Route` for an `Insertable` model `M`.
Stage 1 decodes `Array (Insertable.Insert M)`, validates each element via `Validatable`,
and checks batch preconditions (non-empty, `maxBatchSize`, duplicate keys);
the open `afterValidation` splice point allows post-validation guards (such as tenant/global
authorization) to run before SQL execution; Stage 2 executes `tx.insert` and returns
`201 Created` with `Array (Insertable.Key M)` (or `409 Conflict` on unique/FK violations). -/
public def insertRoute (M : Type) [Insertable M]
    {S : Type} [AppFrame.State.FromState S AppFrame.SQLx.TxNestable]
    (path : String) (opts : InsertRouteOptions := {}) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
  let opId := opts.operationId.getD (defaultInsertOperationId M)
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
          match checkBatchPreconditions (M := M) validItems opts.limits with
          | .error err =>
            return .error (AppFrame.HTTP.HttpError.toResponse (insertErrorToHttpError err))
          | .ok () =>
            return .ok validItems
  let handleFn :
      AppFrame.HTTP.Handler
        (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (Insertable.Insert M))) S) :=
    fun w _req => do
      let tx : AppFrame.SQLx.TxNestable := AppFrame.State.FromState.fromState w.inner
      match ← AppFrame.SQLx.TxNestable.insert (M := M) tx w.ctx.val opts.limits with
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
      batchable := opts.batchable
      transactional := opts.transactional
      bodySchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Insertable.Insert M)))
      outputSchema := some (AppFrame.Schema.SchemaExpr.array (AppFrame.Schema.Schema.schema (Insertable.Key M)))
      errors := insertRouteErrors
    } }

meta section

/-- Authorization mode accepted by the `insert_route` command. -/
public inductive InsertRouteAuthMode where
  | auto
  | global
  | tenant
  | none
  deriving Repr, BEq, Inhabited

/-- Inputs passed to a registered `InsertRouteAuthHook` when elaborating `insert_route`. -/
public structure InsertRouteAuthHookInput where
  modelName : Lean.Name
  modelId : Lean.TSyntax `ident
  hasOwnerTenant : Bool
  permOverride? : Option String
  authMode : InsertRouteAuthMode
  baseRouteTerm : Lean.TSyntax `term

/-- Result returned by a registered `InsertRouteAuthHook`: additional instance binders for `S`
and the wrapped route term. -/
public structure InsertRouteAuthHookOutput where
  extraBinders : Array (Lean.TSyntax ``Lean.Parser.Term.instBinder)
  wrappedRoute : Lean.TSyntax `term

/-- Compile-time hook allowing `AppFrame.Repository.Insertable.Permissions` to attach default
insert authorization to `insert_route` without coupling `Insertable.HTTP` to `UserService`. -/
public abbrev InsertRouteAuthHook :=
  InsertRouteAuthHookInput → Lean.Elab.Command.CommandElabM InsertRouteAuthHookOutput

private initialize insertRouteAuthHookRef : IO.Ref (Option InsertRouteAuthHook) ←
  IO.mkRef none

/-- Register the default authorization hook used by `insert_route` when `auth != none`. -/
public def registerInsertRouteAuthHook (hook : InsertRouteAuthHook) : IO Unit :=
  insertRouteAuthHookRef.set (some hook)

private def unwrapOptionExpr (ty : Lean.Expr) : Lean.Expr :=
  if ty.isAppOfArity ``Option 1 then ty.appArg! else ty

/-- Inspect an `Insertable` structure at compile time to check whether it has an owner-tenant
column (`tenantId` or `ownerTenantId` with `PgTenantKey`). -/
private def inspectOwnerTenant (modelName : Lean.Name) :
    Lean.Elab.Command.CommandElabM Bool := do
  let env ← Lean.getEnv
  if !Lean.isStructure env modelName then
    return false
  let fields := Lean.getStructureFields env modelName
  for fieldName in fields do
    let rawStr := fieldName.toString
    if rawStr == "tenantId" || rawStr == "ownerTenantId" then
      let projName := modelName ++ fieldName
      if let some cinfo := env.find? projName then
        let isTenantKey ← Lean.Elab.Command.liftTermElabM do
          Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
            let innerTy := unwrapOptionExpr body
            let inst ← Lean.Meta.synthInstance?
              (← Lean.Meta.mkAppM ``AppFrame.Postgres.PgTenantKey #[innerTy])
            pure inst.isSome
        if isTenantKey then
          return true
  return false

private def parseNatLit? (t : Lean.TSyntax `term) : Option Nat :=
  t.raw.isNatLit?

private def parseStrLit? (t : Lean.TSyntax `term) : Option String :=
  t.raw.isStrLit?

private def parseBoolLit? (t : Lean.TSyntax `term) : Option Bool :=
  match t.raw.getId with
  | `true => some true
  | `false => some false
  | _ => none

private def parseAuthMode (t : Lean.TSyntax `term) :
    Lean.Elab.Command.CommandElabM InsertRouteAuthMode := do
  let rawName := t.raw.getId.toString
  let shortName :=
    if rawName.startsWith "." then rawName.drop 1 |>.toString
    else match rawName.splitOn "." |>.getLast? with
      | some s => s
      | none => rawName
  match shortName with
  | "auto" => pure .auto
  | "global" => pure .global
  | "tenant" => pure .tenant
  | "none" => pure .none
  | _ =>
    throwErrorAt t "insert_route: invalid `auth` value `{t}`; expected `auto`, `global`, `tenant`, or `none`"

end

syntax (name := insertRouteCmd) (&"private ")? "insert_route " ident str ("(" ident ":=" term ")")* : command

meta section

@[command_elab insertRouteCmd]
public def elabInsertRouteCmd : Lean.Elab.Command.CommandElab := fun stx => do
  let explicitPrivate := !stx[0].isNone
  let modelId : Lean.TSyntax `ident := ⟨stx[2]⟩
  let pathStx := stx[3]
  let optStxs := stx[4].getArgs

  let some path := pathStx.isStrLit?
    | throwErrorAt pathStx "insert_route: expected a string literal path"
  if path.trimAscii.toString.isEmpty || !path.startsWith "/" then
    throwErrorAt pathStx "insert_route: path `{path}` must be non-empty and start with `/`"

  let modelName ← Lean.Elab.Command.liftCoreM <| Lean.Elab.realizeGlobalConstNoOverloadWithInfo modelId
  let hasInsertable ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance?
      (← Lean.Meta.mkAppM ``AppFrame.Repository.Insertable.Insertable #[Lean.mkConst modelName])
    pure inst.isSome
  if !hasInsertable then
    throwErrorAt modelId
      "insert_route: `{modelName}` does not have an `Insertable` instance (add `deriving DbKeys, DbInsertable`)"

  let mut maxBatchSize? : Option Nat := none
  let mut operationId? : Option String := none
  let mut batchable? : Option Bool := none
  let mut transactional? : Option Bool := none
  let mut authMode : InsertRouteAuthMode := .auto
  let mut permOverride? : Option String := none
  let mut customName? : Option Lean.Name := none

  for optStx in optStxs do
    let keyName := optStx[1].getId
    let valTerm : Lean.TSyntax `term := ⟨optStx[3]⟩
    match keyName with
    | `maxBatchSize =>
      let some n := parseNatLit? valTerm
        | throwErrorAt valTerm "insert_route: `maxBatchSize` must be a natural number literal"
      maxBatchSize? := some n
    | `operationId =>
      let some s := parseStrLit? valTerm
        | throwErrorAt valTerm "insert_route: `operationId` must be a string literal"
      if s.trimAscii.toString.isEmpty then
        throwErrorAt valTerm "insert_route: `operationId` must not be empty"
      operationId? := some s
    | `batchable =>
      let some b := parseBoolLit? valTerm
        | throwErrorAt valTerm "insert_route: `batchable` must be `true` or `false`"
      batchable? := some b
    | `transactional =>
      let some b := parseBoolLit? valTerm
        | throwErrorAt valTerm "insert_route: `transactional` must be `true` or `false`"
      transactional? := some b
    | `auth =>
      authMode ← parseAuthMode valTerm
    | `permission =>
      let some s := parseStrLit? valTerm
        | throwErrorAt valTerm "insert_route: `permission` must be a string literal"
      if s.trimAscii.toString.isEmpty then
        throwErrorAt valTerm "insert_route: `permission` must not be empty"
      permOverride? := some s
    | `name =>
      if !valTerm.raw.isIdent then
        throwErrorAt valTerm "insert_route: `name` must be an identifier"
      customName? := some valTerm.raw.getId
    | other =>
      throwErrorAt optStx[1] "insert_route: unknown option `{other}`"

  let defaults : InsertLimits := {}
  let effMaxBatchSize := maxBatchSize?.getD defaults.maxBatchSize
  if effMaxBatchSize < 1 then
    throwError "insert_route: `maxBatchSize` must be >= 1 (got {effMaxBatchSize})"

  let hasOwnerTenant ← inspectOwnerTenant modelName
  if authMode == .tenant && !hasOwnerTenant then
    throwError "insert_route: `(auth := tenant)` requires `{modelName}` to have an owner-tenant column (`tenantId` or `ownerTenantId`)"

  let resolvedModelId := Lean.mkIdent modelName
  let pathLit := Lean.Syntax.mkStrLit path
  let maxBatchLit := Lean.Syntax.mkNumLit (toString effMaxBatchSize)
  let opIdTerm ← match operationId? with
    | some s => `(some $(Lean.Syntax.mkStrLit s))
    | none => `(none)
  let batchableIdent := Lean.mkIdent (if batchable?.getD true then ``true else ``false)
  let txIdent := Lean.mkIdent (if transactional?.getD true then ``true else ``false)

  let baseRouteTerm ← `(
    AppFrame.Repository.Insertable.HTTP.insertRoute $resolvedModelId $pathLit {
      operationId := $opIdTerm
      limits := { maxBatchSize := $maxBatchLit }
      batchable := $batchableIdent
      transactional := $txIdent
    }
  )

  let (extraBinders, finalRouteTerm) ←
    if authMode == .none then
      if permOverride?.isSome then
        throwError "insert_route: `permission` cannot be combined with `(auth := none)`"
      pure (#[], baseRouteTerm)
    else
      match ← insertRouteAuthHookRef.get with
      | some hook =>
        let out ← hook {
          modelName
          modelId := resolvedModelId
          hasOwnerTenant
          permOverride?
          authMode
          baseRouteTerm
        }
        pure (out.extraBinders, out.wrappedRoute)
      | none =>
        throwError
          "insert_route: authentication and permissions are enabled by default; import `AppFrame.Repository.Insertable.Permissions` or pass `(auth := none)` to opt out"

  let isPriv := explicitPrivate || Lean.isPrivateName modelName
  let currNs ← Lean.getCurrNamespace
  let userModelName := Lean.privateToUserName modelName
  let targetDeclName : Lean.Name :=
    match customName? with
    | some n => n
    | none =>
      if currNs.isPrefixOf userModelName then
        (userModelName.replacePrefix currNs .anonymous) ++ `insertRoute
      else if isPriv then
        let shortName := match userModelName with
          | .str _ s => Lean.Name.mkSimple s
          | other => other
        shortName ++ `insertRoute
      else
        `_root_ ++ userModelName ++ `insertRoute
  let targetId := Lean.mkIdent targetDeclName

  let cmd ← if isPriv then
    `(
      private def $targetId {S : Type}
          [AppFrame.State.FromState S AppFrame.SQLx.TxNestable]
          $extraBinders:instBinder* :
          AppFrame.HTTP.Route S
            (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (AppFrame.Repository.Insertable.Insertable.Insert $resolvedModelId))) S) :=
        $finalRouteTerm
    )
  else
    `(
      public def $targetId {S : Type}
          [AppFrame.State.FromState S AppFrame.SQLx.TxNestable]
          $extraBinders:instBinder* :
          AppFrame.HTTP.Route S
            (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Array (AppFrame.Repository.Insertable.Insertable.Insert $resolvedModelId))) S) :=
        $finalRouteTerm
    )
  Lean.Elab.Command.elabCommand cmd

end

end AppFrame.Repository.Insertable.HTTP
