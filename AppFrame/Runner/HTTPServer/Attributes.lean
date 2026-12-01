module

public meta import Lean
public import AppFrame.Runner.HTTPServer.Core
public import AppFrame.Runner.HTTPServer.RouteExt
public import AppFrame.Runner.HTTPServer.Helpers
public import AppFrame.Runner.HTTPServer.Json
public import AppFrame.Runner.HTTPServer.Query

namespace HTTPServer

namespace Internal

public def bindExtract {S α : Type} [FromRequest S α] (state : S) (req : Request)
    (k : α → IO Response) : IO Response :=
  FromRequest.withExtracted state req k

public def bindExtractJson {S α : Type} [FromJsonRequest S α] (state : S) (req : Request)
    (k : α → IO Response) : IO Response :=
  FromJsonRequest.withExtracted state req k

public def bindExtractJsonUnvalidated {S α : Type} [FromJsonRequestUnvalidated S α] (state : S)
    (req : Request) (k : α → IO Response) : IO Response :=
  FromJsonRequestUnvalidated.withExtracted state req k

public def bindExtractQuery {S α : Type} [FromQueryRequest S α] (state : S) (req : Request)
    (k : α → IO Response) : IO Response :=
  FromQueryRequest.withExtracted state req k

public def bindExtractQueryUnvalidated {S α : Type} [FromQueryRequestUnvalidated S α] (state : S)
    (req : Request) (k : α → IO Response) : IO Response :=
  FromQueryRequestUnvalidated.withExtracted state req k

public def pureText (s : String) : IO Response :=
  pure (Response.text s)

public def ioText (action : IO String) : IO Response := do
  pure (Response.text (← action))

public def pureJson {α : Type} [Lean.ToJson α] (payload : α) : IO Response :=
  pure (Response.json payload)

public def ioJson {α : Type} [Lean.ToJson α] (action : IO α) : IO Response := do
  pure (Response.json (← action))

public def mkRouteExt {S I : Type} (method path : String)
    (beforeValidation : Array (S → Request → IO (Option Response)))
    (validate : S → Request → (I → IO Response) → IO Response)
    (afterValidation : Array (S → Request → I → IO (Option Response)))
    (handle : S → Request → I → IO Response) : RouteExt S I :=
  { method, path, beforeValidation, validate, afterValidation, handle }

public def routeExtToHandler {S I : Type} (route : RouteExt S I) : Handler S :=
  route.toHandler

public def routeExtToRoute {S I : Type} (route : RouteExt S I) : Route S :=
  route.toRoute

end Internal

meta section

/-- A compile-time route guard registered for a `@[http_route ...]` declaration.
Arguments: `declName`, `sFVar`, `inputTy`, `inputFVar`, `projExprs`, `argTys`, and continuation
`k extraInsts beforeGuards afterGuards`. -/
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
    (extraInsts beforeGuards afterGuards : Array Lean.Expr)
    (k : Array Lean.Expr → Array Lean.Expr → Array Lean.Expr → Lean.MetaM (Lean.Expr × Lean.Expr)) :
    Lean.MetaM (Lean.Expr × Lean.Expr) := do
  if h : idx < guards.size then
    guards[idx] decl sFVar inputTy inputFVar projExprs argTys fun newInsts newBefore newAfter =>
      withRouteGuards decl guards sFVar inputTy inputFVar projExprs argTys (idx + 1)
        (extraInsts ++ newInsts) (beforeGuards ++ newBefore) (afterGuards ++ newAfter) k
  else
    k extraInsts beforeGuards afterGuards

private def mkArrow (a b : Lean.Expr) : Lean.Expr :=
  Lean.mkForall `_ .default a b

private def isIOType (ty : Lean.Expr) : Lean.MetaM Bool := do
  let inner ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
  Lean.Meta.isDefEq ty (Lean.mkApp (Lean.mkConst ``IO) inner)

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

private def buildInputType (argTys : Array Lean.Expr) : Lean.MetaM Lean.Expr := do
  if argTys.isEmpty then
    return Lean.mkConst ``Unit
  else if argTys.size == 1 then
    return argTys[0]!
  else
    let mut acc := argTys.back!
    for idx in (List.range (argTys.size - 1)).reverse do
      acc ← Lean.Meta.mkAppM ``Prod #[argTys[idx]!, acc]
    return acc

private def packArgs (xs : Array Lean.Expr) : Lean.MetaM Lean.Expr := do
  if xs.isEmpty then
    return Lean.mkConst ``Unit.unit
  else if xs.size == 1 then
    return xs[0]!
  else
    let mut acc := xs.back!
    for idx in (List.range (xs.size - 1)).reverse do
      acc ← Lean.Meta.mkAppM ``Prod.mk #[xs[idx]!, acc]
    return acc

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

private def buildDerivedRouteExt (decl : Lean.Name) (attrName method path : String)
    (defaultExtractClass : Lean.Name) (defaultBindFn : Lean.Name) (shouldValidate : Bool)
    (wrapReturn : Lean.Expr → Lean.Expr → Lean.MetaM Lean.Expr) : Lean.CoreM Unit := do
  let info ← Lean.getConstInfo decl
  let env ← Lean.getEnv
  let guards := (routeGuardExt.getState env).find? decl |>.getD #[]
  let paramSources := (paramSourceExt.getState env).find? decl |>.getD {}
  let (ty, val) ← Lean.Meta.MetaM.run' do
    let fnExpr := Lean.mkConst decl (info.levelParams.map Lean.Level.param)
    Lean.Meta.withLocalDecl `S .implicit (Lean.mkSort 1) fun sFVar => do
      Lean.Meta.forallTelescope info.type fun xs retType => do
        let mut argTys : Array Lean.Expr := #[]
        let mut extractClasses : Array Lean.Name := #[]
        let mut bindFns : Array Lean.Name := #[]
        for i in [:xs.size] do
          let argTy ← Lean.Meta.inferType xs[i]!
          for j in [:i] do
            if argTy.containsFVar xs[j]!.fvarId! then
              throwError "@[{attrName}] does not support dependent parameter types"
          if retType.containsFVar xs[i]!.fvarId! then
            throwError "@[{attrName}] does not support dependent return types"
          argTys := argTys.push argTy
          let paramName ← xs[i]!.fvarId!.getUserName
          let (cls, fn) := match paramSources.find? paramName with
            | some .query =>
              if shouldValidate then (``FromQueryRequest, ``Internal.bindExtractQuery)
              else (``FromQueryRequestUnvalidated, ``Internal.bindExtractQueryUnvalidated)
            | some .body =>
              if shouldValidate then (``FromJsonRequest, ``Internal.bindExtractJson)
              else (``FromJsonRequestUnvalidated, ``Internal.bindExtractJsonUnvalidated)
            | none => (defaultExtractClass, defaultBindFn)
          extractClasses := extractClasses.push cls
          bindFns := bindFns.push fn
        let inputTy ← buildInputType argTys
        let ioRespTy ← Lean.Meta.mkAppM ``IO #[Lean.mkConst ``Response]
        let optRespTy ← Lean.Meta.mkAppM ``Option #[Lean.mkConst ``Response]
        let ioOptRespTy ← Lean.Meta.mkAppM ``IO #[optRespTy]
        let reqTy := Lean.mkConst ``Request
        let contTy := mkArrow inputTy ioRespTy
        withExtractorInstances extractClasses sFVar argTys 0 #[] fun instFVars => do
          Lean.Meta.withLocalDecl `input .default inputTy fun inputFVar => do
            let projExprs ← mkProjections inputFVar xs.size
            withRouteGuards decl guards sFVar inputTy inputFVar projExprs argTys 0 #[] #[] #[]
              fun guardInstFVars beforeGuards afterGuards => do
                let validateFn ← Lean.Meta.withLocalDecl `state .default sFVar fun stateFVar =>
                  Lean.Meta.withLocalDecl `req .default reqTy fun reqFVar =>
                    Lean.Meta.withLocalDecl `k .default contTy fun kFVar => do
                      let packed ← packArgs xs
                      let mut vBody := Lean.mkApp kFVar packed
                      for idx in (List.range xs.size).reverse do
                        let x := xs[idx]!
                        let argTy := argTys[idx]!
                        let inst := instFVars[idx]!
                        let bindFn := bindFns[idx]!
                        let cont ← Lean.Meta.mkLambdaFVars #[x] vBody
                        vBody ← Lean.Meta.mkAppOptM bindFn #[sFVar, argTy, inst, stateFVar, reqFVar, cont]
                      Lean.Meta.mkLambdaFVars #[stateFVar, reqFVar, kFVar] vBody
                let handleFn ← Lean.Meta.withLocalDecl `state .default sFVar fun stateFVar =>
                  Lean.Meta.withLocalDecl `req .default reqTy fun reqFVar => do
                    let callExpr := Lean.mkAppN fnExpr projExprs
                    let hBody ← wrapReturn callExpr retType
                    Lean.Meta.mkLambdaFVars #[stateFVar, reqFVar, inputFVar] hBody
                let beforeGuardTy := mkArrow sFVar (mkArrow reqTy ioOptRespTy)
                let afterGuardTy := mkArrow sFVar (mkArrow reqTy (mkArrow inputTy ioOptRespTy))
                let beforeArr ← Lean.Meta.mkArrayLit beforeGuardTy beforeGuards.toList
                let afterArr ← Lean.Meta.mkArrayLit afterGuardTy afterGuards.toList
                let routeExtBody ← Lean.Meta.mkAppOptM ``Internal.mkRouteExt
                  #[some sFVar, some inputTy, some (Lean.mkStrLit method), some (Lean.mkStrLit path),
                    some beforeArr, some validateFn, some afterArr, some handleFn]
                let routeExtType := Lean.mkApp2 (Lean.mkConst ``RouteExt) sFVar inputTy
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
syntax (name := http_route) &"http_route" ident (ident)? str ("(" &"validate" ":=" (&"true" <|> &"false") ")")? : attr
syntax (name := http_query_param) &"http_query_param" ident : attr
syntax (name := http_body_param) &"http_body_param" ident : attr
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
  descr := "Mark a `@[http_route ...]` handler parameter to be extracted from the JSON request body"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let paramName := stx[1].getId
    registerParamSource decl "http_body_param" paramName .body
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
  validate : Option Bool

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
  let validate ←
    if stx[4].getNumArgs == 0 then
      pure none
    else
      let valStx := stx[4][3]
      let atom := if valStx.isAtom then valStx.getAtomVal else valStx[0].getAtomVal
      match atom with
      | "true" => pure (some true)
      | "false" => pure (some false)
      | _ => throwError "invalid @[http_route] syntax; expected (validate := true|false)"
  if codec == "text" && validate.isSome then
    throwError "@[http_route] option `(validate := ...)` is only supported for `json` routes"
  return { codec, method, path, validate }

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
  descr := "Derive `<decl>.routeExt`, `<decl>.handler`, and `<decl>.route` from `@[http_route (json|text)? <method> \"/path\" (validate := true|false)?]`"
  applicationTime := .afterCompilation
  add := fun decl stx _kind => do
    let cfg ← parseHttpRouteConfig stx
    if cfg.codec == "text" then
      buildDerivedRouteExt decl "http_route" cfg.method cfg.path ``FromRequest ``Internal.bindExtract true fun callExpr retType => do
        if ← Lean.Meta.isDefEq retType (Lean.mkConst ``String) then
          Lean.Meta.mkAppM ``Internal.pureText #[callExpr]
        else if ← Lean.Meta.isDefEq retType (Lean.mkApp (Lean.mkConst ``IO) (Lean.mkConst ``String)) then
          Lean.Meta.mkAppM ``Internal.ioText #[callExpr]
        else
          throwError "@[http_route text] expected return type `String` or `IO String`, got {retType}"
    else
      let shouldValidate := cfg.validate.getD true
      let (extractClass, bindFn) :=
        if shouldValidate then
          (``FromJsonRequest, ``Internal.bindExtractJson)
        else
          (``FromJsonRequestUnvalidated, ``Internal.bindExtractJsonUnvalidated)
      buildDerivedRouteExt decl "http_route" cfg.method cfg.path extractClass bindFn shouldValidate fun callExpr retType => do
        let liftFn := if (← isIOType retType) then ``Internal.ioJson else ``Internal.pureJson
        Lean.Meta.mkAppM liftFn #[callExpr]

    let routeExtName := Lean.Name.mkStr decl "routeExt"
    let targetInfo ← Lean.getConstInfo routeExtName

    let ((handlerType, handlerVal), (routeType, routeVal)) ← Lean.Meta.MetaM.run' do
      withRouteExtBinders targetInfo.type #[] fun xs retType => do
        let sMVar ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
        let iMVar ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
        if !(← Lean.Meta.isDefEq retType (Lean.mkApp2 (Lean.mkConst ``RouteExt) sMVar iMVar)) then
          throwError "@[http_route] internal error: `{routeExtName}` does not have type `HTTPServer.RouteExt S I`"
        let targetExpr := Lean.mkConst routeExtName (targetInfo.levelParams.map Lean.Level.param)
        let appliedRouteExt := Lean.mkAppN targetExpr xs
        let handlerBody ← Lean.Meta.mkAppOptM ``Internal.routeExtToHandler
          #[some sMVar, some iMVar, some appliedRouteExt]
        let handlerTypeBody := Lean.mkApp (Lean.mkConst ``Handler) sMVar
        let routeBody ← Lean.Meta.mkAppOptM ``Internal.routeExtToRoute
          #[some sMVar, some iMVar, some appliedRouteExt]
        let routeTypeBody := Lean.mkApp (Lean.mkConst ``Route) sMVar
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

end HTTPServer
