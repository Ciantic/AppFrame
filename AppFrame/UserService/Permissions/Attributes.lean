module

public meta import Lean
public import AppFrame.HTTP.Core
public import AppFrame.HTTP.Attributes
public import AppFrame.UserService.Primitives.Permission
public meta import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.HTTP

namespace AppFrame.UserService.Permissions

namespace Attr
syntax (name := global_permission) &"global_permission" ((ident ":" ident) <|> str) : attr
syntax (name := tenant_permission) &"tenant_permission" ((ident ":" ident) <|> str) : attr
end Attr

meta section

private def isValidPermLiteral (s : String) : Bool :=
  !s.any Char.isWhitespace &&
  s == s.toLower &&
  match s.splitOn ":" with
  | [scope, action] => !scope.isEmpty && !action.isEmpty
  | _ => false

private def parsePermSpec (attrName : String) (stx : Lean.Syntax) : Lean.CoreM String := do
  let spec := stx[1]
  if let some s := spec.isStrLit? then
    if isValidPermLiteral s then
      return s
    else
      throwError "@[{attrName}] invalid permission `{s}`; expected `scope:action`"
  else if spec.getNumArgs == 1 then
    match spec[0].isStrLit? with
    | some s =>
      if isValidPermLiteral s then
        return s
      else
        throwError "@[{attrName}] invalid permission `{s}`; expected `scope:action`"
    | none =>
      throwError "@[{attrName}] invalid permission syntax; expected `scope:action` or `\"scope:action\"`"
  else if spec.getNumArgs == 3 then
    let scope := spec[0].getId.toString
    let action := spec[2].getId.toString
    let s := s!"{scope}:{action}"
    if isValidPermLiteral s then
      return s
    else
      throwError "@[{attrName}] invalid permission `{scope}:{action}`; expected lowercase `scope:action` with no whitespace"
  else
    throwError "@[{attrName}] invalid permission syntax; expected `scope:action` or `\"scope:action\"`"

meta initialize Lean.registerBuiltinAttribute {
  name := `global_permission
  descr := "Attach a `requirePerm` middleware (`scope:action`) to a `@[http_route ...]` typed route (requires `FromState S Principal`)"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let permStr ← parsePermSpec "global_permission" stx
    let permExpr := Lean.mkApp (Lean.mkConst ``AppFrame.UserService.Permission.mk) (Lean.mkStrLit permStr)
    AppFrame.HTTP.registerRouteGuard decl fun _declName sFVar _inputTy _inputFVar _projExprs _argTys k => do
      let fromPrincipalTy := Lean.mkApp2 (Lean.mkConst ``AppFrame.State.FromState) sFVar (Lean.mkConst ``Principal)
      Lean.Meta.withLocalDecl `instPrincipal .instImplicit fromPrincipalTy fun instPrincipal => do
        let mwExpr ← Lean.Meta.mkAppOptM ``requirePerm
          #[some sFVar, some instPrincipal, some permExpr]
        k #[instPrincipal] #[mwExpr] #[]
}

meta initialize Lean.registerBuiltinAttribute {
  name := `tenant_permission
  descr := "Attach an `afterValidation` tenant permission guard (`scope:action`) to a `@[http_route ...]` typed route (requires `FromState S Principal`)"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let permStr ← parsePermSpec "tenant_permission" stx
    let permExpr := Lean.mkApp (Lean.mkConst ``AppFrame.UserService.Permission.mk) (Lean.mkStrLit permStr)
    AppFrame.HTTP.registerRouteGuard decl fun declName sFVar inputTy inputFVar projExprs argTys k => do
      let mut tenantSets : Array Lean.Expr := #[]
      for i in [:projExprs.size] do
        let proj := projExprs[i]!
        let argTy := argTys[i]!
        let ownerTenantIdsTy := Lean.mkApp (Lean.mkConst ``OwnerTenantIds) argTy
        if let some ownerTenantIdsInst ← Lean.Meta.synthInstance? ownerTenantIdsTy then
          let tSet ← Lean.Meta.mkAppOptM ``OwnerTenantIds.ownerTenantIds #[some argTy, some ownerTenantIdsInst, some proj]
          tenantSets := tenantSets.push tSet
      if tenantSets.isEmpty then
        throwError "@[tenant_permission] on `{declName}` requires at least one parameter with a `AppFrame.UserService.Permissions.OwnerTenantIds` instance"
      let mut combinedTenants := tenantSets[0]!
      for idx in [1:tenantSets.size] do
        combinedTenants ← Lean.Meta.mkAppM ``OwnerTenantSet.union #[combinedTenants, tenantSets[idx]!]
      let extractFn ← Lean.Meta.mkLambdaFVars #[inputFVar] combinedTenants
      let fromPrincipalTy := Lean.mkApp2 (Lean.mkConst ``AppFrame.State.FromState) sFVar (Lean.mkConst ``Principal)
      let checkerTy := Lean.mkApp (Lean.mkConst ``TenantPermissionChecker) sFVar
      let validatedStateTy := Lean.mkApp2 (Lean.mkConst ``AppFrame.State.WithCtx)
        (Lean.mkApp (Lean.mkConst ``AppFrame.HTTP.Validated) inputTy) sFVar
      Lean.Meta.withLocalDecl `instPrincipal .instImplicit fromPrincipalTy fun instPrincipal =>
        Lean.Meta.withLocalDecl `instChecker .instImplicit checkerTy fun instChecker => do
          let afterMw ← Lean.Meta.mkAppOptM ``afterTenantPermWith
            #[some validatedStateTy, some inputTy, none, none, none,
              some permExpr, some extractFn]
          k #[instPrincipal, instChecker] #[] #[afterMw]
}

end

end AppFrame.UserService.Permissions
