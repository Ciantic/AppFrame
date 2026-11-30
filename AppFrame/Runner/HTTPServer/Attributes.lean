module

public meta import Lean
public import AppFrame.Runner.HTTPServer.Core
public import AppFrame.Runner.HTTPServer.Helpers
public import AppFrame.Runner.HTTPServer.Json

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

public def pureText (s : String) : IO Response :=
  pure (Response.text s)

public def ioText (action : IO String) : IO Response := do
  pure (Response.text (← action))

public def pureJson {α : Type} [Lean.ToJson α] (payload : α) : IO Response :=
  pure (Response.json payload)

public def ioJson {α : Type} [Lean.ToJson α] (action : IO α) : IO Response := do
  pure (Response.json (← action))

public def mkRoute {S : Type} (method path : String) (handler : Handler S) : Route S :=
  { method, path, handler }

end Internal

meta section

private def isIOType (ty : Lean.Expr) : Lean.MetaM Bool := do
  let inner ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
  Lean.Meta.isDefEq ty (Lean.mkApp (Lean.mkConst ``IO) inner)

private partial def withExtractorInstances
    (extractClass : Lean.Name) (sFVar : Lean.Expr) (argTys : Array Lean.Expr) (idx : Nat)
    (insts : Array Lean.Expr) (k : Array Lean.Expr → Lean.MetaM α) : Lean.MetaM α := do
  if h : idx < argTys.size then
    let argTy := argTys[idx]
    let instTy := Lean.mkApp2 (Lean.mkConst extractClass) sFVar argTy
    Lean.Meta.withLocalDecl (Lean.Name.appendIndexAfter `inst idx) .instImplicit instTy fun instFVar =>
      withExtractorInstances extractClass sFVar argTys (idx + 1) (insts.push instFVar) k
  else
    k insts

private def buildDerivedHandler (decl : Lean.Name) (attrName : String)
    (extractClass : Lean.Name) (bindFn : Lean.Name)
    (wrapReturn : Lean.Expr → Lean.Expr → Lean.MetaM Lean.Expr) : Lean.CoreM Unit := do
  let info ← Lean.getConstInfo decl
  let (ty, val) ← Lean.Meta.MetaM.run' do
    let fnExpr := Lean.mkConst decl (info.levelParams.map Lean.Level.param)
    Lean.Meta.withLocalDecl `S .implicit (Lean.mkSort 1) fun sFVar => do
      Lean.Meta.forallTelescope info.type fun xs retType => do
        let mut argTys : Array Lean.Expr := #[]
        for i in [:xs.size] do
          let argTy ← Lean.Meta.inferType xs[i]!
          for j in [:i] do
            if argTy.containsFVar xs[j]!.fvarId! then
              throwError "@[{attrName}] does not support dependent parameter types"
          if retType.containsFVar xs[i]!.fvarId! then
            throwError "@[{attrName}] does not support dependent return types"
          argTys := argTys.push argTy
        withExtractorInstances extractClass sFVar argTys 0 #[] fun instFVars => do
          Lean.Meta.withLocalDecl `state .default sFVar fun stateFVar =>
            Lean.Meta.withLocalDecl `req .default (Lean.mkConst ``Request) fun reqFVar => do
              let callExpr := Lean.mkAppN fnExpr xs
              let mut body ← wrapReturn callExpr retType
              for idx in (List.range xs.size).reverse do
                let x := xs[idx]!
                let argTy := argTys[idx]!
                let inst := instFVars[idx]!
                let k ← Lean.Meta.mkLambdaFVars #[x] body
                body ← Lean.Meta.mkAppOptM bindFn #[sFVar, argTy, inst, stateFVar, reqFVar, k]
              let handlerVal ← Lean.Meta.mkLambdaFVars #[stateFVar, reqFVar] body
              let handlerType := Lean.mkApp (Lean.mkConst ``Handler) sFVar
              let binders := #[sFVar] ++ instFVars
              let fullVal ← Lean.Meta.mkLambdaFVars binders handlerVal
              let fullType ← Lean.Meta.mkForallFVars binders handlerType
              return (← Lean.instantiateMVars fullType, ← Lean.instantiateMVars fullVal)
  Lean.addAndCompile <| .defnDecl {
    name := Lean.Name.mkStr decl "handler"
    levelParams := info.levelParams
    type := ty
    value := val
    hints := .regular 0
    safety := .safe
  }

end

namespace Attr
syntax (name := http_route) &"http_route" ident (ident)? str ("(" &"validate" ":=" (&"true" <|> &"false") ")")? : attr
end Attr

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

private partial def withHandlerBinders (ty : Lean.Expr) (xs : Array Lean.Expr)
    (k : Array Lean.Expr → Lean.Expr → Lean.MetaM α) : Lean.MetaM α := do
  if ty.isAppOf ``Handler then
    k xs ty
  else
    match ty with
    | .forallE n d b bi =>
      Lean.Meta.withLocalDecl n bi d fun x =>
        withHandlerBinders (b.instantiate1 x) (xs.push x) k
    | _ => k xs ty

meta initialize Lean.registerBuiltinAttribute {
  name := `http_route
  descr := "Derive `<decl>.handler` and `<decl>.route` from `@[http_route (json|text)? <method> \"/path\" (validate := true|false)?]`"
  applicationTime := .afterCompilation
  add := fun decl stx _kind => do
    let cfg ← parseHttpRouteConfig stx
    if cfg.codec == "text" then
      buildDerivedHandler decl "http_route" ``FromRequest ``Internal.bindExtract fun callExpr retType => do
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
      buildDerivedHandler decl "http_route" extractClass bindFn fun callExpr retType => do
        let liftFn := if (← isIOType retType) then ``Internal.ioJson else ``Internal.pureJson
        Lean.Meta.mkAppM liftFn #[callExpr]
    let handlerName := Lean.Name.mkStr decl "handler"
    let targetInfo ← Lean.getConstInfo handlerName
    let (routeType, routeVal) ← Lean.Meta.MetaM.run' do
      withHandlerBinders targetInfo.type #[] fun xs retType => do
        let sMVar ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
        if !(← Lean.Meta.isDefEq retType (Lean.mkApp (Lean.mkConst ``Handler) sMVar)) then
          throwError "@[http_route] internal error: `{handlerName}` does not have type `HTTPServer.Handler S`"
        let targetExpr := Lean.mkConst handlerName (targetInfo.levelParams.map Lean.Level.param)
        let appliedHandler := Lean.mkAppN targetExpr xs
        let routeValBody ← Lean.Meta.mkAppOptM ``Internal.mkRoute
          #[sMVar, some (Lean.mkStrLit cfg.method), some (Lean.mkStrLit cfg.path), some appliedHandler]
        let routeTypeBody := Lean.mkApp (Lean.mkConst ``Route) sMVar
        let fullVal ← Lean.Meta.mkLambdaFVars xs routeValBody
        let fullType ← Lean.Meta.mkForallFVars xs routeTypeBody
        return (← Lean.instantiateMVars fullType, ← Lean.instantiateMVars fullVal)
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
