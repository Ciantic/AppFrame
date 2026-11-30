import Lean
import AppFrame.Runner.HTTPServer.Core
import AppFrame.Runner.HTTPServer.Helpers

namespace HTTPServer

def liftText (s : String) : Handler :=
  fun _req => pure (Response.text s)

def liftIOText (action : IO String) : Handler :=
  fun _req => do pure (Response.text (← action))

def liftJson {α : Type} [Lean.ToJson α] (payload : α) : Handler :=
  fun _req => pure (Response.json payload)

def liftIOJson {α : Type} [Lean.ToJson α] (action : IO α) : Handler :=
  fun _req => do pure (Response.json (← action))

def liftReqJson {α : Type} [Lean.ToJson α] (fn : Request → α) : Handler :=
  fun req => pure (Response.json (fn req))

def liftReqIOJson {α : Type} [Lean.ToJson α] (fn : Request → IO α) : Handler :=
  fun req => do pure (Response.json (← fn req))

private def registerDerivedHandler (decl : Lean.Name) (val : Lean.Expr) (levelParams : List Lean.Name) :
    Lean.CoreM Unit :=
  Lean.addAndCompile <| .defnDecl {
    name := Lean.Name.mkStr decl "handler"
    levelParams := levelParams
    type := Lean.mkConst ``Handler
    value := val
    hints := .regular 0
    safety := .safe
  }

private def isIOType (ty : Lean.Expr) : Lean.MetaM Bool := do
  let inner ← Lean.Meta.mkFreshExprMVar (Lean.mkSort 1)
  Lean.Meta.isDefEq ty (Lean.mkApp (Lean.mkConst ``IO) inner)

initialize Lean.registerBuiltinAttribute {
  name := `HTTPServer.text
  descr := "Derive `<decl>.handler : HTTPServer.Handler` returning `Response.text` for a `String` or `IO String` declaration"
  applicationTime := .afterCompilation
  add := fun decl _stx _kind => do
    let info ← Lean.getConstInfo decl
    let val ← Lean.Meta.MetaM.run' do
      let fnExpr := Lean.mkConst decl (info.levelParams.map Lean.Level.param)
      let liftFn ←
        if ← Lean.Meta.isDefEq info.type (Lean.mkConst ``String) then
          pure ``liftText
        else if ← Lean.Meta.isDefEq info.type (Lean.mkApp (Lean.mkConst ``IO) (Lean.mkConst ``String)) then
          pure ``liftIOText
        else
          throwError "@[HTTPServer.text] expected `String` or `IO String`, got {info.type}"
      return Lean.mkApp (Lean.mkConst liftFn) fnExpr
    registerDerivedHandler decl val info.levelParams
}

initialize Lean.registerBuiltinAttribute {
  name := `HTTPServer.json
  descr := "Derive `<decl>.handler : HTTPServer.Handler` returning `Response.json` for `α`, `IO α`, `Request → α`, or `Request → IO α` (with `ToJson α`)"
  applicationTime := .afterCompilation
  add := fun decl _stx _kind => do
    let info ← Lean.getConstInfo decl
    let val ← Lean.Meta.MetaM.run' do
      let fnExpr := Lean.mkConst decl (info.levelParams.map Lean.Level.param)
      Lean.Meta.forallTelescopeReducing info.type fun xs retType => do
        let isIO ← isIOType retType
        let liftFn ←
          match xs.size with
          | 0 => pure (if isIO then ``liftIOJson else ``liftJson)
          | 1 =>
            let argTy ← Lean.Meta.inferType xs[0]!
            if !(← Lean.Meta.isDefEq argTy (Lean.mkConst ``Request)) then
              throwError "@[HTTPServer.json] expected parameter of type `HTTPServer.Request`, got {argTy}"
            pure (if isIO then ``liftReqIOJson else ``liftReqJson)
          | _ =>
            throwError "@[HTTPServer.json] expected 0 or 1 (`Request`) parameters, got {xs.size}"
        Lean.Meta.mkAppM liftFn #[fnExpr]
    registerDerivedHandler decl val info.levelParams
}

end HTTPServer
