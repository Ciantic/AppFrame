module

public meta import Lean
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.RouteExt
public import AppFrame.HTTP.Helpers
public import AppFrame.HTTP.Json
public import AppFrame.HTTP.Query

namespace AppFrame.HTTP

meta section

/-- A compile-time route guard registered for a `@[http_route ...]` declaration.
Arguments: `declName`, `sFVar`, `inputTy`, `inputFVar`, `projExprs`, `argTys`, and continuation
`k extraInsts middlewares afterGuards`. -/
public abbrev RouteGuard :=
  Lean.Name →
  Lean.Expr →
  Lean.Expr →
  Lean.Expr →
  Array Lean.Expr →
  Array Lean.Expr →
  (Array Lean.Expr → Array Lean.Expr → Array Lean.Expr → Lean.MetaM (Lean.Expr × Lean.Expr)) →
  Lean.MetaM (Lean.Expr × Lean.Expr)

private initialize routeGuardExt : Lean.EnvExtension (Lean.NameMap (Array RouteGuard)) ←
  Lean.registerEnvExtension (pure {})

/-- Compile-time predicate checking whether a `@[http_route]` handler's parameter types
make it eligible to run inside batch transactions. -/
public abbrev TransactionalCheck := Array Lean.Expr → Lean.MetaM Bool

private initialize transactionalChecksRef : IO.Ref (Array TransactionalCheck) ←
  IO.mkRef #[]

/-- Register a compile-time `TransactionalCheck` executed when `@[http_route]` elaborates `decl.routeExt`. -/
public def registerTransactionalCheck (check : TransactionalCheck) : IO Unit :=
  transactionalChecksRef.modify (·.push check)

private initialize operationIdExt : Lean.EnvExtension (Lean.NameMap String) ←
  Lean.registerEnvExtension (pure {})

private initialize notBatchableExt : Lean.EnvExtension Lean.NameSet ←
  Lean.registerEnvExtension (pure {})

private initialize notTransactionalExt : Lean.EnvExtension Lean.NameSet ←
  Lean.registerEnvExtension (pure {})

private inductive ParamSource where
  | query
  | body
  deriving BEq, Inhabited

private initialize paramSourceExt : Lean.EnvExtension (Lean.NameMap (Lean.NameMap ParamSource)) ←
  Lean.registerEnvExtension (pure {})

private def registerParamSource (decl : Lean.Name) (attrName : String)
    (paramName : Lean.Name) (source : ParamSource) : Lean.CoreM Unit := do
  let info ← Lean.getConstInfo decl
  let hasParam ← Lean.Meta.MetaM.run' do
    Lean.Meta.forallTelescope info.type fun xs _ => do
      for x in xs do
        if (← x.fvarId!.getUserName) == paramName then
          return true
      return false
  if !hasParam then
    throwError "@[{attrName}] unknown parameter `{paramName}` on `{decl}`"
  let env ← Lean.getEnv
  let declMap := (paramSourceExt.getState env).find? decl |>.getD {}
  if let some existing := declMap.find? paramName then
    if existing != source then
      throwError "@[{attrName}] conflicting source for parameter `{paramName}` on `{decl}`"
  Lean.modifyEnv fun env =>
    paramSourceExt.modifyState env fun m =>
      let existing := m.find? decl |>.getD {}
      m.insert decl (existing.insert paramName source)

/-- Register a compile-time `RouteGuard` for `decl`, executed when `@[http_route]` elaborates `decl.routeExt`. -/
public def registerRouteGuard (decl : Lean.Name) (guard : RouteGuard) : Lean.CoreM Unit :=
  Lean.modifyEnv fun env =>
    routeGuardExt.modifyState env fun m =>
      let existing := m.find? decl |>.getD #[]
      m.insert decl (existing.push guard)

private partial def withRouteGuards
    (decl : Lean.Name) (guards : Array RouteGuard) (sFVar inputTy inputFVar : Lean.Expr)
    (projExprs argTys : Array Lean.Expr) (idx : Nat)
    (extraInsts middlewares afterGuards : Array Lean.Expr)
    (k : Array Lean.Expr → Array Lean.Expr → Array Lean.Expr → Lean.MetaM (Lean.Expr × Lean.Expr)) :
    Lean.MetaM (Lean.Expr × Lean.Expr) := do
  if h : idx < guards.size then
    guards[idx] decl sFVar inputTy inputFVar projExprs argTys fun newInsts newMiddlewares newAfter =>
      withRouteGuards decl guards sFVar inputTy inputFVar projExprs argTys (idx + 1)
        (extraInsts ++ newInsts) (middlewares ++ newMiddlewares) (afterGuards ++ newAfter) k
  else
    k extraInsts middlewares afterGuards

private partial def withExtractorInstances
    (extractClasses : Array Lean.Name) (sFVar : Lean.Expr) (argTys : Array Lean.Expr) (idx : Nat)
    (insts : Array Lean.Expr) (k : Array Lean.Expr → Lean.MetaM α) : Lean.MetaM α := do
  if h : idx < argTys.size then
    let argTy := argTys[idx]
    let extractClass := extractClasses[idx]!
    let instTy := Lean.mkApp2 (Lean.mkConst extractClass) sFVar argTy
    Lean.Meta.withLocalDecl (Lean.Name.appendIndexAfter `inst idx) .instImplicit instTy fun instFVar =>
      withExtractorInstances extractClasses sFVar argTys (idx + 1) (insts.push instFVar) k
  else
    k insts

private def mkProjections (inputFVar : Lean.Expr) (n : Nat) : Lean.MetaM (Array Lean.Expr) := do
  if n == 0 then
    return #[]
  else if n == 1 then
    return #[inputFVar]
  else
    let mut out := #[]
    let mut cur := inputFVar
    for _ in [:(n - 1)] do
      out := out.push (← Lean.Meta.mkAppM ``Prod.fst #[cur])
      cur ← Lean.Meta.mkAppM ``Prod.snd #[cur]
    out := out.push cur
    return out

private def wrapParamSources (fnExpr : Lean.Expr) (xs : Array Lean.Expr)
    (argTys : Array Lean.Expr) (sources : Array (Option ParamSource)) :
    Lean.MetaM Lean.Expr := do
  if sources.all (·.isNone) then
    return fnExpr
  let rec go (idx : Nat) (lamVars callArgs : Array Lean.Expr) : Lean.MetaM Lean.Expr := do
    if idx < xs.size then
      let name ← xs[idx]!.fvarId!.getUserName
      let ty := argTys[idx]!
      match sources[idx]! with
      | some .query =>
        let qTy := Lean.mkApp (Lean.mkConst ``Query) ty
        Lean.Meta.withLocalDecl name .default qTy fun qVar => do
          let unwrapped ← Lean.Meta.mkAppM ``Query.val #[qVar]
          go (idx + 1) (lamVars.push qVar) (callArgs.push unwrapped)
      | some .body =>
        let bTy := Lean.mkApp (Lean.mkConst ``Body) ty
        Lean.Meta.withLocalDecl name .default bTy fun bVar => do
          let unwrapped ← Lean.Meta.mkAppM ``Body.val #[bVar]
          go (idx + 1) (lamVars.push bVar) (callArgs.push unwrapped)
      | none =>
        Lean.Meta.withLocalDecl name .default ty fun vVar =>
          go (idx + 1) (lamVars.push vVar) (callArgs.push vVar)
    else
      Lean.Meta.mkLambdaFVars lamVars (Lean.mkAppN fnExpr callArgs)
  go 0 #[] #[]

private def buildDerivedRouteExt (decl : Lean.Name) (attrName method path : String)
    (modeName : Lean.Name) (defaultExtractClass : Lean.Name) :
    Lean.CoreM Unit := do
  let info ← Lean.getConstInfo decl
  let env ← Lean.getEnv
  let guards := (routeGuardExt.getState env).find? decl |>.getD #[]
  let paramSources := (paramSourceExt.getState env).find? decl |>.getD {}
  let defaultOpId := match decl with
    | .str _ s => s
    | _ => decl.toString
  let opId := (operationIdExt.getState env).find? decl |>.getD defaultOpId
  let isBatchable := !((notBatchableExt.getState env).contains decl)
  let isNotTransactional := (notTransactionalExt.getState env).contains decl
  let txChecks ← transactionalChecksRef.get
  let (ty, val) ← Lean.Meta.MetaM.run' do
    let fnExpr := Lean.mkConst decl (info.levelParams.map Lean.Level.param)
    Lean.Meta.withLocalDecl `S .implicit (Lean.mkSort 1) fun sFVar => do
      Lean.Meta.forallTelescope info.type fun xs retType => do
        let mut argTys : Array Lean.Expr := #[]
        let mut sources : Array (Option ParamSource) := #[]
        let mut extractClasses : Array Lean.Name := #[]
        for i in [:xs.size] do
          let argTy ← Lean.Meta.inferType xs[i]!
          for j in [:i] do
            if argTy.containsFVar xs[j]!.fvarId! then
              throwError "@[{attrName}] does not support dependent parameter types"
          if retType.containsFVar xs[i]!.fvarId! then
            throwError "@[{attrName}] does not support dependent return types"
          argTys := argTys.push argTy
          let paramName ← xs[i]!.fvarId!.getUserName
          let src := paramSources.find? paramName
          sources := sources.push src
          let cls := match src with
            | some .query => ``FromRequestQuery
            | some .body => ``FromRequestBody
            | none => defaultExtractClass
          extractClasses := extractClasses.push cls
        let wrappedFn ← wrapParamSources fnExpr xs argTys sources
        let mut isTransactional := false
        if !isNotTransactional then
          for check in txChecks do
            if ← check argTys then
              isTransactional := true
              break
        withExtractorInstances extractClasses sFVar argTys 0 #[] fun instFVars => do
          let baseRouteExt ← Lean.Meta.mkAppOptM ``RouteExt.fromFn
            #[some (Lean.mkConst modeName), some sFVar, none, none, none,
              some (Lean.mkStrLit method), some (Lean.mkStrLit path), some wrappedFn]
          let routeExtType ← Lean.instantiateMVars (← Lean.Meta.inferType baseRouteExt)
          let iMVar ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
          let expectedTy := Lean.mkApp2 (Lean.mkConst ``RouteExt) sFVar
            (Lean.mkApp2 (Lean.mkConst ``AppFrame.State.WithCtx)
              (Lean.mkApp (Lean.mkConst ``Validated) iMVar) sFVar)
          if !(← Lean.Meta.isDefEq routeExtType expectedTy) then
            throwError "@[{attrName}] internal error: unexpected `RouteExt.fromFn` type"
          let inputTy ← Lean.instantiateMVars iMVar
          Lean.Meta.withLocalDecl `input .default inputTy fun inputFVar => do
            let projExprs ← mkProjections inputFVar xs.size
            withRouteGuards decl guards sFVar inputTy inputFVar projExprs argTys 0 #[] #[] #[]
              fun guardInstFVars middlewares afterGuards => do
                let mut routeExtBody ← Lean.Meta.mkAppM ``RouteExt.withOperationId
                  #[baseRouteExt, Lean.mkStrLit opId]
                if !isBatchable then
                  routeExtBody ← Lean.Meta.mkAppM ``RouteExt.withBatchable
                    #[routeExtBody, Lean.mkConst ``Bool.false]
                if isTransactional then
                  routeExtBody ← Lean.Meta.mkAppM ``RouteExt.withTransactional
                    #[routeExtBody, Lean.mkConst ``Bool.true]
                for mw in middlewares.reverse do
                  routeExtBody ← Lean.Meta.mkAppM ``RouteExt.withMiddleware #[routeExtBody, mw]
                for g in afterGuards.reverse do
                  routeExtBody ← Lean.Meta.mkAppM ``RouteExt.withAfterValidation #[routeExtBody, g]
                let binders := #[sFVar] ++ instFVars ++ guardInstFVars
                let fullVal ← Lean.Meta.mkLambdaFVars binders routeExtBody
                let fullType ← Lean.Meta.mkForallFVars binders routeExtType
                return (← Lean.instantiateMVars fullType, ← Lean.instantiateMVars fullVal)
  Lean.addAndCompile <| .defnDecl {
    name := Lean.Name.mkStr decl "routeExt"
    levelParams := info.levelParams
    type := ty
    value := val
    hints := .regular 0
    safety := .safe
  }

end

namespace Attr
syntax (name := http_route) &"http_route" ident (ident)? str : attr
syntax (name := http_query_param) &"http_query_param" ident : attr
syntax (name := http_body_param) &"http_body_param" ident : attr
syntax (name := http_operation_id) &"http_operation_id" str : attr
syntax (name := http_not_batchable) &"http_not_batchable" : attr
syntax (name := http_not_transactional) &"http_not_transactional" : attr
end Attr

meta initialize Lean.registerBuiltinAttribute {
  name := `http_query_param
  descr := "Mark a `@[http_route ...]` handler parameter to be extracted from URL query parameters"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let paramName := stx[1].getId
    registerParamSource decl "http_query_param" paramName .query
}

meta initialize Lean.registerBuiltinAttribute {
  name := `http_body_param
  descr := "Mark a `@[http_route ...]` handler parameter to be extracted from the request body"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let paramName := stx[1].getId
    registerParamSource decl "http_body_param" paramName .body
}

meta initialize Lean.registerBuiltinAttribute {
  name := `http_operation_id
  descr := "Override the default `operationId` derived by `@[http_route ...]`"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let some opId := stx[1].isStrLit?
      | throwError "@[http_operation_id] expected a string literal"
    if opId.trimAscii.toString.isEmpty then
      throwError "@[http_operation_id] operationId must not be empty"
    Lean.modifyEnv fun env =>
      operationIdExt.modifyState env fun m => m.insert decl opId
}

meta initialize Lean.registerBuiltinAttribute {
  name := `http_not_batchable
  descr := "Opt a `@[http_route ...]` endpoint out of `POST /api/batch` execution"
  applicationTime := .afterTypeChecking
  add := fun decl _stx _kind => do
    Lean.modifyEnv fun env =>
      notBatchableExt.modifyState env fun s => s.insert decl
}

meta initialize Lean.registerBuiltinAttribute {
  name := `http_not_transactional
  descr := "Opt a `@[http_route ...]` endpoint out of execution inside batch transaction blocks"
  applicationTime := .afterTypeChecking
  add := fun decl _stx _kind => do
    Lean.modifyEnv fun env =>
      notTransactionalExt.modifyState env fun s => s.insert decl
}

meta section

private def validHttpMethods : List String :=
  ["GET", "POST", "PUT", "DELETE", "PATCH"]

private def validCodecs : List String :=
  ["json", "text"]

private structure HttpRouteConfig where
  codec : String
  method : String
  path : String

private def parseHttpRouteConfig (stx : Lean.Syntax) : Lean.CoreM HttpRouteConfig := do
  let (codec, method) :=
    match stx[2].getOptional? with
    | none => ("json", stx[1].getId.toString.toUpper)
    | some methodStx => (stx[1].getId.toString.toLower, methodStx.getId.toString.toUpper)
  if !(codec ∈ validCodecs) then
    throwError "invalid codec `{codec}` in @[http_route]; expected one of {validCodecs}"
  if !(method ∈ validHttpMethods) then
    throwError "invalid HTTP method `{method}` in @[http_route]; expected one of {validHttpMethods}"
  let path ←
    match stx[3].isStrLit? with
    | some p => pure p
    | none => throwError "invalid @[http_route] syntax; expected path string literal"
  return { codec, method, path }

private partial def withRouteExtBinders (ty : Lean.Expr) (xs : Array Lean.Expr)
    (k : Array Lean.Expr → Lean.Expr → Lean.MetaM α) : Lean.MetaM α := do
  if ty.isAppOf ``RouteExt then
    k xs ty
  else
    match ty with
    | .forallE n d b bi =>
      Lean.Meta.withLocalDecl n bi d fun x =>
        withRouteExtBinders (b.instantiate1 x) (xs.push x) k
    | _ => k xs ty

meta initialize Lean.registerBuiltinAttribute {
  name := `http_route
  descr := "Derive `<decl>.routeExt`, `<decl>.handler`, and `<decl>.route` from `@[http_route (json|text)? <method> \"/path\"]`"
  applicationTime := .afterCompilation
  add := fun decl stx _kind => do
    let cfg ← parseHttpRouteConfig stx
    if cfg.codec == "text" then
      buildDerivedRouteExt decl "http_route" cfg.method cfg.path ``TextMode ``FromRequest
    else
      buildDerivedRouteExt decl "http_route" cfg.method cfg.path ``JsonMode ``FromRequestBody

    let routeExtName := Lean.Name.mkStr decl "routeExt"
    let targetInfo ← Lean.getConstInfo routeExtName

    let ((handlerType, handlerVal), (routeType, routeVal)) ← Lean.Meta.MetaM.run' do
      withRouteExtBinders targetInfo.type #[] fun xs retType => do
        let sOutMVar ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
        let sInMVar ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
        if !(← Lean.Meta.isDefEq retType (Lean.mkApp2 (Lean.mkConst ``RouteExt) sOutMVar sInMVar)) then
          throwError "@[http_route] internal error: `{routeExtName}` does not have type `AppFrame.HTTP.RouteExt SOut SIn`"
        let targetExpr := Lean.mkConst routeExtName (targetInfo.levelParams.map Lean.Level.param)
        let appliedRouteExt := Lean.mkAppN targetExpr xs
        let handlerBody ← Lean.Meta.mkAppOptM ``RouteExt.toHandler
          #[some sOutMVar, some sInMVar, some appliedRouteExt]
        let handlerTypeBody := Lean.mkApp (Lean.mkConst ``Handler) sOutMVar
        let routeBody ← Lean.Meta.mkAppOptM ``RouteExt.toRoute
          #[some sOutMVar, some sInMVar, some appliedRouteExt]
        let routeTypeBody := Lean.mkApp (Lean.mkConst ``Route) sOutMVar
        return (
          (← Lean.instantiateMVars (← Lean.Meta.mkForallFVars xs handlerTypeBody),
           ← Lean.instantiateMVars (← Lean.Meta.mkLambdaFVars xs handlerBody)),
          (← Lean.instantiateMVars (← Lean.Meta.mkForallFVars xs routeTypeBody),
           ← Lean.instantiateMVars (← Lean.Meta.mkLambdaFVars xs routeBody))
        )

    Lean.addAndCompile <| .defnDecl {
      name := Lean.Name.mkStr decl "handler"
      levelParams := targetInfo.levelParams
      type := handlerType
      value := handlerVal
      hints := .regular 0
      safety := .safe
    }
    Lean.addAndCompile <| .defnDecl {
      name := Lean.Name.mkStr decl "route"
      levelParams := targetInfo.levelParams
      type := routeType
      value := routeVal
      hints := .regular 0
      safety := .safe
    }
}

end

end AppFrame.HTTP
