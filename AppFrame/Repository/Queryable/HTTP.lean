module

public meta import Lean
public import AppFrame.State.Core
public import AppFrame.Validation.Core
public import AppFrame.Schema.Core
public import AppFrame.Repository.Queryable.Schema
public import AppFrame.Repository.Queryable.SDK
public import AppFrame.Repository.Queryable
public import AppFrame.Repository.Queryable.SQLx
public import AppFrame.HTTP
public import AppFrame.SQLx.Core

namespace AppFrame.Repository.Queryable.HTTP

open AppFrame.Repository.Queryable

/-- Compute the default `operationId` for a `Queryable` model `M` (e.g. `Invoice` → `"invoiceQuery"`). -/
public def defaultQueryOperationId (M : Type) [Queryable M] : String :=
  let name := Queryable.entityName M
  let camel :=
    match name.toList with
    | [] => "query"
    | c :: rest => String.ofList (c.toLower :: rest)
  s!"{camel}Query"

/-- Decode the `?q=` wire parameter of an incoming `HTTP.Request` into a validated `Query M`. -/
public def decodeRequestQuery (M : Type) [Queryable M] (req : AppFrame.HTTP.Request)
    (graph : QueryGraph) (limits : QueryLimits := {}) : Except String (Query M) := do
  let rawParam := req.queryParam "q" |>.getD ""
  let json ← decodeQueryWireParam rawParam
  Query.fromJson? (M := M) json graph limits

/-- Decode a `Query M` from URL query parameters (`?q=...`), enabling `@[http_query_param]` on
custom `@[http_route]` handlers. -/
public instance {M : Type} [Queryable M] [OptQueryGraph M] : AppFrame.HTTP.FromQuery (Query M) where
  fromQuery params := do
    let rawParam :=
      params.findSome? (fun (k, v) => if k == "q" then some v else none) |>.getD ""
    let json ← decodeQueryWireParam rawParam
    Query.fromJson? (M := M) json (OptQueryGraph.graph M)

/-- `Query M` is validated during `Query.fromJson?` decoding. -/
public instance {M : Type} : AppFrame.Validation.Validatable (Query M) where
  validate := pure

/-- Configuration options for `AppFrame.Repository.Queryable.HTTP.queryRoute`. -/
public structure QueryRouteOptions where
  operationId : Option String := none
  limits : QueryLimits := {}
  graph : Option QueryGraph := none
  batchable : Bool := true
  transactional : Bool := true

private def toQueryRelationCardinality : AppFrame.Relations.Cardinality → QueryRelationCardinality
  | .one => .one
  | .optionalOne => .optionalOne
  | .many => .many

private def graphTableToEntitySpec (graph : QueryGraph) (gt : GraphTable) : QueryEntitySpec :=
  let fields := gt.columns.toArray.map fun c =>
    { name := c.name
      scalarSchema := c.scalarSchema
      elemSchema := c.elemSchema
      nullable := c.nullable
      orderable := c.orderable
      allowedOps := c.allowedOps.toArray.map QueryOp.toWireName }
  let relations := (graph.relationsFrom gt.table.name).toArray.filterMap fun r =>
    (graph.findTable? r.dstTable).map fun dst =>
      { name := r.name
        targetEntity := dst.entityName
        cardinality := toQueryRelationCardinality r.cardinality }
  { entityName := gt.entityName, fields, relations }

/-- Build a target-neutral `QueryRouteSpec` for root model `M` and its reachable `include` graph. -/
public def buildQueryRouteSpec (M : Type) [Queryable M] (graph : QueryGraph) :
    QueryRouteSpec := Id.run do
  let rootTableName := (Queryable.table M).name
  let rootEntity := Queryable.entityName M
  let effectiveGraph := graph.addModel M
  let mut queue : List String := [rootTableName]
  let mut visited : Array String := #[]
  let mut entities : Array QueryEntitySpec := #[]
  while !queue.isEmpty do
    match queue with
    | [] => break
    | tbl :: rest =>
      queue := rest
      if visited.contains tbl then
        continue
      visited := visited.push tbl
      if let some gt := effectiveGraph.findTable? tbl then
        entities := entities.push (graphTableToEntitySpec effectiveGraph gt)
        for rel in effectiveGraph.relationsFrom tbl do
          if !visited.contains rel.dstTable then
            queue := queue ++ [rel.dstTable]
  return { rootEntity, entities }

/-- Build a composable `GET` `HTTP.Route` for a `Queryable` model `M`.
Stage 1 decodes `?q=` into `Validated (Query M)` (returning `400` on invalid queries);
the open `afterValidation` splice point allows post-validation guards (such as tenant/include
authorization) to run before SQL execution; Stage 2 executes `tx.queryProjections` and returns
a JSON array of `Queryable.Projection M`. -/
public def queryRoute (M : Type) [Queryable M] [OptQueryGraph M]
    {S : Type} [AppFrame.State.FromState S AppFrame.SQLx.TxNestable]
    (path : String) (opts : QueryRouteOptions := {}) :
    AppFrame.HTTP.Route S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
  let effectiveGraph := opts.graph.getD (OptQueryGraph.graph M)
  let opId := opts.operationId.getD (defaultQueryOperationId M)
  let querySpec := buildQueryRouteSpec M effectiveGraph
  let rootSpec? := querySpec.findEntity? querySpec.rootEntity
  let validateMw :
      AppFrame.HTTP.Middleware S (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    AppFrame.HTTP.Route.validateExcept fun _ req =>
      match decodeRequestQuery M req effectiveGraph opts.limits with
      | .ok q => pure (.ok q)
      | .error err => pure (.error (AppFrame.HTTP.Response.badRequestQuery err))
  let handleFn :
      AppFrame.HTTP.Handler (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query M)) S) :=
    fun w _req => do
      let tx : AppFrame.SQLx.TxNestable := AppFrame.State.FromState.fromState w.inner
      let rows ← tx.queryProjections w.ctx.val (graph := effectiveGraph) (limits := opts.limits)
      return AppFrame.HTTP.Response.json rows
  { method := "GET"
    path
    middleware := validateMw
    handle := handleFn
    metadata := {
      operationId := some opId
      batchable := opts.batchable
      transactional := opts.transactional
      querySchema := rootSpec?.map QueryEntitySpec.querySchemaExpr
      outputSchema := rootSpec?.map fun e => AppFrame.Schema.SchemaExpr.array e.projectionSchemaExpr
      extraSchemas := querySpec.allSchemaExprs
      queryRoute := some querySpec
      errors := AppFrame.HTTP.HttpError.errorSpecs AppFrame.HTTP.InvalidQueryError
    } }

meta section

/-- Authorization mode accepted by the `query_route` command. -/
public inductive QueryRouteAuthMode where
  | auto
  | global
  | tenant
  | none
  deriving Repr, BEq, Inhabited

/-- Inputs passed to a registered `QueryRouteAuthHook` when elaborating `query_route`. -/
public structure QueryRouteAuthHookInput where
  modelName : Lean.Name
  modelId : Lean.TSyntax `ident
  hasOwnerTenant : Bool
  graphTerm? : Option (Lean.TSyntax `term)
  permOverride? : Option String
  authMode : QueryRouteAuthMode
  baseRouteTerm : Lean.TSyntax `term

/-- Result returned by a registered `QueryRouteAuthHook`: additional instance binders for `S`
and the wrapped route term. -/
public structure QueryRouteAuthHookOutput where
  extraBinders : Array (Lean.TSyntax ``Lean.Parser.Term.instBinder)
  wrappedRoute : Lean.TSyntax `term

/-- Compile-time hook allowing `AppFrame.Repository.Queryable.Permissions` to attach default query
authorization to `query_route` without coupling `AppFrame.Repository.Queryable.HTTP` to `UserService`. -/
public abbrev QueryRouteAuthHook :=
  QueryRouteAuthHookInput → Lean.Elab.Command.CommandElabM QueryRouteAuthHookOutput

private initialize queryRouteAuthHookRef : IO.Ref (Option QueryRouteAuthHook) ←
  IO.mkRef none

/-- Register the default authorization hook used by `query_route` when `auth != none`. -/
public def registerQueryRouteAuthHook (hook : QueryRouteAuthHook) : IO Unit :=
  queryRouteAuthHookRef.set (some hook)

private def unwrapOptionExpr (ty : Lean.Expr) : Lean.Expr :=
  if ty.isAppOfArity ``Option 1 then ty.appArg! else ty

private partial def parseQueryOpListExpr (e : Lean.Expr) : List Lean.Name :=
  let rec go (curr : Lean.Expr) (acc : List Lean.Name) : List Lean.Name :=
    if curr.isAppOfArity ``List.cons 3 then
      let args := curr.getAppArgs
      let headName := args[1]!.getAppFn.constName?.getD .anonymous
      go args[2]! (acc ++ [headName])
    else
      acc
  go e []

/-- Inspect a `Queryable` structure at compile time to check whether it has an owner-tenant
column (`tenantId` or `ownerTenantId` with `PgTenantKey`), and whether that column allows
`eq` or `any` filtering in `M.Cols`. -/
private def inspectOwnerTenant (modelName : Lean.Name) :
    Lean.Elab.Command.CommandElabM (Option (Lean.Name × Bool)) := do
  let env ← Lean.getEnv
  if !Lean.isStructure env modelName then
    return none
  let fields := Lean.getStructureFields env modelName
  let mut found : Option Lean.Name := none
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
          found := some fieldName
          break
  let some tenantField := found | return none
  let colsProjName := (modelName ++ `Cols) ++ tenantField
  let allowsEqOrAny ←
    if let some colsInfo := env.find? colsProjName then
      Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing colsInfo.type fun _ body => do
          let bodyWhnf ← Lean.Meta.whnf body
          if bodyWhnf.isAppOfArity ``AppFrame.Repository.Queryable.ColRef 4 then
            let opsExpr ← Lean.Meta.whnf (bodyWhnf.getAppArgs[2]!)
            let ops := parseQueryOpListExpr opsExpr
            return ops.contains ``AppFrame.Repository.Queryable.QueryOp.eq || ops.contains ``AppFrame.Repository.Queryable.QueryOp.any
          else
            return false
    else
      pure false
  return some (tenantField, allowsEqOrAny)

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
    Lean.Elab.Command.CommandElabM QueryRouteAuthMode := do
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
    throwErrorAt t "query_route: invalid `auth` value `{t}`; expected `auto`, `global`, `tenant`, or `none`"

end

syntax (name := queryRouteCmd) (&"private ")? "query_route " ident str ("(" ident ":=" term ")")* : command

meta section

@[command_elab queryRouteCmd]
public def elabQueryRouteCmd : Lean.Elab.Command.CommandElab := fun stx => do
  let explicitPrivate := !stx[0].isNone
  let modelId : Lean.TSyntax `ident := ⟨stx[2]⟩
  let pathStx := stx[3]
  let optStxs := stx[4].getArgs

  let some path := pathStx.isStrLit?
    | throwErrorAt pathStx "query_route: expected a string literal path"
  if path.trimAscii.toString.isEmpty || !path.startsWith "/" then
    throwErrorAt pathStx "query_route: path `{path}` must be non-empty and start with `/`"

  let modelName ← Lean.Elab.Command.liftCoreM <| Lean.Elab.realizeGlobalConstNoOverloadWithInfo modelId
  let hasQueryable ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance?
      (← Lean.Meta.mkAppM ``AppFrame.Repository.Queryable.Queryable #[Lean.mkConst modelName])
    pure inst.isSome
  if !hasQueryable then
    throwErrorAt modelId
      "query_route: `{modelName}` does not have a `Queryable` instance (add `deriving DbQueryable`)"

  let mut defaultLimit? : Option Nat := none
  let mut maxLimit? : Option Nat := none
  let mut maxFilterDepth? : Option Nat := none
  let mut maxFilterNodes? : Option Nat := none
  let mut maxIncludeDepth? : Option Nat := none
  let mut operationId? : Option String := none
  let mut graphTerm? : Option (Lean.TSyntax `term) := none
  let mut batchable? : Option Bool := none
  let mut transactional? : Option Bool := none
  let mut authMode : QueryRouteAuthMode := .auto
  let mut permOverride? : Option String := none
  let mut customName? : Option Lean.Name := none

  for optStx in optStxs do
    let keyName := optStx[1].getId
    let valTerm : Lean.TSyntax `term := ⟨optStx[3]⟩
    match keyName with
    | `defaultLimit =>
      let some n := parseNatLit? valTerm
        | throwErrorAt valTerm "query_route: `defaultLimit` must be a natural number literal"
      defaultLimit? := some n
    | `maxLimit =>
      let some n := parseNatLit? valTerm
        | throwErrorAt valTerm "query_route: `maxLimit` must be a natural number literal"
      maxLimit? := some n
    | `maxFilterDepth =>
      let some n := parseNatLit? valTerm
        | throwErrorAt valTerm "query_route: `maxFilterDepth` must be a natural number literal"
      maxFilterDepth? := some n
    | `maxFilterNodes =>
      let some n := parseNatLit? valTerm
        | throwErrorAt valTerm "query_route: `maxFilterNodes` must be a natural number literal"
      maxFilterNodes? := some n
    | `maxIncludeDepth =>
      let some n := parseNatLit? valTerm
        | throwErrorAt valTerm "query_route: `maxIncludeDepth` must be a natural number literal"
      maxIncludeDepth? := some n
    | `operationId =>
      let some s := parseStrLit? valTerm
        | throwErrorAt valTerm "query_route: `operationId` must be a string literal"
      if s.trimAscii.toString.isEmpty then
        throwErrorAt valTerm "query_route: `operationId` must not be empty"
      operationId? := some s
    | `graph =>
      graphTerm? := some valTerm
    | `batchable =>
      let some b := parseBoolLit? valTerm
        | throwErrorAt valTerm "query_route: `batchable` must be `true` or `false`"
      batchable? := some b
    | `transactional =>
      let some b := parseBoolLit? valTerm
        | throwErrorAt valTerm "query_route: `transactional` must be `true` or `false`"
      transactional? := some b
    | `auth =>
      authMode ← parseAuthMode valTerm
    | `permission =>
      let some s := parseStrLit? valTerm
        | throwErrorAt valTerm "query_route: `permission` must be a string literal"
      if s.trimAscii.toString.isEmpty then
        throwErrorAt valTerm "query_route: `permission` must not be empty"
      permOverride? := some s
    | `name =>
      if !valTerm.raw.isIdent then
        throwErrorAt valTerm "query_route: `name` must be an identifier"
      customName? := some valTerm.raw.getId
    | other =>
      throwErrorAt optStx[1] "query_route: unknown option `{other}`"

  let defaults : QueryLimits := {}
  let effDefaultLimit := defaultLimit?.getD defaults.defaultLimit
  let effMaxLimit := maxLimit?.getD defaults.maxLimit
  if effDefaultLimit < 1 || effMaxLimit < 1 || effDefaultLimit > effMaxLimit then
    throwError
      "query_route: invalid limits for `{modelName}` (defaultLimit={effDefaultLimit}, maxLimit={effMaxLimit}); both must be >= 1 and defaultLimit <= maxLimit"

  let ownerTenantInfo ← inspectOwnerTenant modelName
  let hasOwnerTenant := ownerTenantInfo.isSome
  if authMode == .tenant && !hasOwnerTenant then
    throwError "query_route: `(auth := tenant)` requires `{modelName}` to have an owner-tenant column (`tenantId` or `ownerTenantId`)"

  let effectiveTenantAuth :=
    authMode == .tenant || (authMode == .auto && hasOwnerTenant)
  if effectiveTenantAuth then
    if let some (tenantField, allowsEqOrAny) := ownerTenantInfo then
      if !allowsEqOrAny then
        throwError
          "query_route: tenant-scoped model `{modelName}` must allow `eq` or `any` in `@[db_query_ops {tenantField} (...)]` so tenant-scoped callers can filter by tenant"

  let resolvedModelId := Lean.mkIdent modelName
  let pathLit := Lean.Syntax.mkStrLit path
  let defLimLit := Lean.Syntax.mkNumLit (toString effDefaultLimit)
  let maxLimLit := Lean.Syntax.mkNumLit (toString effMaxLimit)
  let maxDepthLit := Lean.Syntax.mkNumLit (toString (maxFilterDepth?.getD defaults.maxFilterDepth))
  let maxNodesLit := Lean.Syntax.mkNumLit (toString (maxFilterNodes?.getD defaults.maxFilterNodes))
  let maxIncLit := Lean.Syntax.mkNumLit (toString (maxIncludeDepth?.getD defaults.maxIncludeDepth))
  let opIdTerm ← match operationId? with
    | some s => `(some $(Lean.Syntax.mkStrLit s))
    | none => `(none)
  let graphOptTerm ← match graphTerm? with
    | some g => `(some $g)
    | none => `(none)
  let batchableIdent := Lean.mkIdent (if batchable?.getD true then ``true else ``false)
  let txIdent := Lean.mkIdent (if transactional?.getD true then ``true else ``false)

  let baseRouteTerm ← `(
    AppFrame.Repository.Queryable.HTTP.queryRoute $resolvedModelId $pathLit {
      operationId := $opIdTerm
      limits := {
        defaultLimit := $defLimLit
        maxLimit := $maxLimLit
        maxFilterDepth := $maxDepthLit
        maxFilterNodes := $maxNodesLit
        maxIncludeDepth := $maxIncLit
      }
      graph := $graphOptTerm
      batchable := $batchableIdent
      transactional := $txIdent
    }
  )

  let (extraBinders, finalRouteTerm) ←
    if authMode == .none then
      if permOverride?.isSome then
        throwError "query_route: `permission` cannot be combined with `(auth := none)`"
      pure (#[], baseRouteTerm)
    else
      match ← queryRouteAuthHookRef.get with
      | some hook =>
        let out ← hook {
          modelName
          modelId := resolvedModelId
          hasOwnerTenant
          graphTerm?
          permOverride?
          authMode
          baseRouteTerm
        }
        pure (out.extraBinders, out.wrappedRoute)
      | none =>
        throwError
          "query_route: authentication and permissions are enabled by default; import `AppFrame.Repository.Queryable.Permissions` or pass `(auth := none)` to opt out"

  let isPriv := explicitPrivate || Lean.isPrivateName modelName
  let currNs ← Lean.getCurrNamespace
  let userModelName := Lean.privateToUserName modelName
  let targetDeclName : Lean.Name :=
    match customName? with
    | some n => n
    | none =>
      if currNs.isPrefixOf userModelName then
        (userModelName.replacePrefix currNs .anonymous) ++ `queryRoute
      else if isPriv then
        let shortName := match userModelName with
          | .str _ s => Lean.Name.mkSimple s
          | other => other
        shortName ++ `queryRoute
      else
        `_root_ ++ userModelName ++ `queryRoute
  let targetId := Lean.mkIdent targetDeclName

  let cmd ← if isPriv then
    `(
      private def $targetId {S : Type}
          [AppFrame.State.FromState S AppFrame.SQLx.TxNestable]
          $extraBinders:instBinder* :
          AppFrame.HTTP.Route S
            (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (AppFrame.Repository.Queryable.Query $resolvedModelId)) S) :=
        $finalRouteTerm
    )
  else
    `(
      public def $targetId {S : Type}
          [AppFrame.State.FromState S AppFrame.SQLx.TxNestable]
          $extraBinders:instBinder* :
          AppFrame.HTTP.Route S
            (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (AppFrame.Repository.Queryable.Query $resolvedModelId)) S) :=
        $finalRouteTerm
    )
  Lean.Elab.Command.elabCommand cmd

end

end AppFrame.Repository.Queryable.HTTP
