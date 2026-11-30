import Lean
import AppFrame.Runner.HTTPServer.Core
import AppFrame.Runner.HTTPServer.Helpers

namespace HTTPServer

def bindExtract {S α : Type} [FromRequest S α] (state : S) (req : Request)
    (k : α → IO Response) : IO Response := do
  match ← FromRequest.fromRequest state req with
  | .ok a => k a
  | .error res => pure res

def pureText (s : String) : IO Response :=
  pure (Response.text s)

def ioText (action : IO String) : IO Response := do
  pure (Response.text (← action))

def pureJson {α : Type} [Lean.ToJson α] (payload : α) : IO Response :=
  pure (Response.json payload)

def ioJson {α : Type} [Lean.ToJson α] (action : IO α) : IO Response := do
  pure (Response.json (← action))

def mkRoute {S : Type} (method path : String) (handler : Handler S) : Route S :=
  { method, path, handler }

private def isIOType (ty : Lean.Expr) : Lean.MetaM Bool := do
  let inner ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
  Lean.Meta.isDefEq ty (Lean.mkApp (Lean.mkConst ``IO) inner)

private partial def withFromRequestInstances
    (sFVar : Lean.Expr) (argTys : Array Lean.Expr) (idx : Nat) (insts : Array Lean.Expr)
    (k : Array Lean.Expr → Lean.MetaM α) : Lean.MetaM α := do
  if h : idx < argTys.size then
    let argTy := argTys[idx]
    let instTy := Lean.mkApp2 (Lean.mkConst ``FromRequest) sFVar argTy
    Lean.Meta.withLocalDecl (Lean.Name.appendIndexAfter `inst idx) .instImplicit instTy fun instFVar =>
      withFromRequestInstances sFVar argTys (idx + 1) (insts.push instFVar) k
  else
    k insts

private def buildDerivedHandler (decl : Lean.Name) (attrName : String)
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
        withFromRequestInstances sFVar argTys 0 #[] fun instFVars => do
          Lean.Meta.withLocalDecl `state .default sFVar fun stateFVar =>
            Lean.Meta.withLocalDecl `req .default (Lean.mkConst ``Request) fun reqFVar => do
              let callExpr := Lean.mkAppN fnExpr xs
              let mut body ← wrapReturn callExpr retType
              for idx in (List.range xs.size).reverse do
                let x := xs[idx]!
                let argTy := argTys[idx]!
                let inst := instFVars[idx]!
                let k ← Lean.Meta.mkLambdaFVars #[x] body
                body ← Lean.Meta.mkAppOptM ``bindExtract #[sFVar, argTy, inst, stateFVar, reqFVar, k]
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

initialize Lean.registerBuiltinAttribute {
  name := `HTTPText
  descr := "Derive `<decl>.handler : ... → HTTPServer.Handler S` returning `Response.text` for `... → String` or `... → IO String`"
  applicationTime := .afterCompilation
  add := fun decl _stx _kind => do
    buildDerivedHandler decl "HTTPText" fun callExpr retType => do
      if ← Lean.Meta.isDefEq retType (Lean.mkConst ``String) then
        Lean.Meta.mkAppM ``pureText #[callExpr]
      else if ← Lean.Meta.isDefEq retType (Lean.mkApp (Lean.mkConst ``IO) (Lean.mkConst ``String)) then
        Lean.Meta.mkAppM ``ioText #[callExpr]
      else
        throwError "@[HTTPText] expected return type `String` or `IO String`, got {retType}"
}

initialize Lean.registerBuiltinAttribute {
  name := `HTTPJson
  descr := "Derive `<decl>.handler : ... → HTTPServer.Handler S` returning `Response.json` for `... → α` or `... → IO α` (with `ToJson α`)"
  applicationTime := .afterCompilation
  add := fun decl _stx _kind => do
    buildDerivedHandler decl "HTTPJson" fun callExpr retType => do
      let liftFn := if (← isIOType retType) then ``ioJson else ``pureJson
      Lean.Meta.mkAppM liftFn #[callExpr]
}

namespace Attr
syntax (name := HTTPRoute) &"HTTPRoute" (ident)? str : attr
end Attr

private def validHttpMethods : List String :=
  ["GET", "POST", "PUT", "DELETE", "PATCH"]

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

initialize Lean.registerBuiltinAttribute {
  name := `HTTPRoute
  descr := "Derive `<decl>.route : ... → HTTPServer.Route S` from `@[HTTPRoute GET \"/path\"]` or `@[HTTPRoute \"/path\"]`"
  applicationTime := .afterCompilation
  add := fun decl stx _kind => do
    let method ←
      match stx[1].getOptional? with
      | some methodStx =>
        let m := methodStx.getId.toString.toUpper
        if m ∈ validHttpMethods then
          pure m
        else
          throwError "invalid HTTP method `{m}` in @[HTTPRoute]; expected one of {validHttpMethods}"
      | none => pure "GET"
    let path ←
      match stx[2].isStrLit? with
      | some p => pure p
      | none => throwError "invalid @[HTTPRoute] syntax; expected @[HTTPRoute GET \"/path\"] or @[HTTPRoute \"/path\"]"
    let env ← Lean.getEnv
    let handlerName := Lean.Name.mkStr decl "handler"
    let targetName := if env.contains handlerName then handlerName else decl
    let targetInfo ← Lean.getConstInfo targetName
    let (routeType, routeVal) ← Lean.Meta.MetaM.run' do
      withHandlerBinders targetInfo.type #[] fun xs retType => do
        let sMVar ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
        if !(← Lean.Meta.isDefEq retType (Lean.mkApp (Lean.mkConst ``Handler) sMVar)) then
          throwError "@[HTTPRoute] requires `{decl}` to have type `HTTPServer.Handler S`, or to be preceded by `@[HTTPText]` / `@[HTTPJson]`"
        let targetExpr := Lean.mkConst targetName (targetInfo.levelParams.map Lean.Level.param)
        let appliedHandler := Lean.mkAppN targetExpr xs
        let routeValBody ← Lean.Meta.mkAppOptM ``mkRoute
          #[sMVar, some (Lean.mkStrLit method), some (Lean.mkStrLit path), some appliedHandler]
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

end HTTPServer
