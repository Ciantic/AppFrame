module

public meta import Lean
public import AppFrame.Runner.HTTPServer.Core
public import AppFrame.Runner.HTTPServer.Attributes
public meta import AppFrame.UserService.Primitives.Permission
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

private def parsePermSpec (attrName : String) (stx : Lean.Syntax) : Lean.CoreM AppFrame.UserService.Permission := do
  let spec := stx[1]
  if let some s := spec.isStrLit? then
    match (AppFrame.UserService.Permission.parse s).toExcept with
    | .ok perm => return perm
    | .error _ => throwError "@[{attrName}] invalid permission `{s}`; expected `scope:action`"
  else if spec.getNumArgs == 1 then
    match spec[0].isStrLit? with
    | some s =>
      match (AppFrame.UserService.Permission.parse s).toExcept with
      | .ok perm => return perm
      | .error _ => throwError "@[{attrName}] invalid permission `{s}`; expected `scope:action`"
    | none =>
      throwError "@[{attrName}] invalid permission syntax; expected `scope:action` or `\"scope:action\"`"
  else if spec.getNumArgs == 3 then
    let scope := spec[0].getId.toString
    let action := spec[2].getId.toString
    match (AppFrame.UserService.Permission.parse s!"{scope}:{action}").toExcept with
    | .ok perm => return perm
    | .error _ =>
      throwError "@[{attrName}] invalid permission `{scope}:{action}`; expected lowercase `scope:action` with no whitespace"
  else
    throwError "@[{attrName}] invalid permission syntax; expected `scope:action` or `\"scope:action\"`"

meta initialize Lean.registerBuiltinAttribute {
  name := `global_permission
  descr := "Attach a `beforeValidation` global permission guard (`scope:action`) to a `@[http_route ...]` typed route"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let perm ← parsePermSpec "global_permission" stx
    let permExpr := Lean.mkApp (Lean.mkConst ``AppFrame.UserService.Permission.mk) (Lean.mkStrLit perm.value)
    AppFrame.Runner.HTTPServer.registerRouteGuard decl fun _declName sFVar _inputTy _inputFVar _projExprs _argTys k => do
      let authTy := Lean.mkApp (Lean.mkConst ``Authenticator) sFVar
      Lean.Meta.withLocalDecl `instAuth .instImplicit authTy fun instAuth => do
        let guardExpr ← Lean.Meta.mkAppOptM ``beforeGlobalPerm
          #[some sFVar, some instAuth, some permExpr]
        k #[instAuth] #[guardExpr] #[]
}

meta initialize Lean.registerBuiltinAttribute {
  name := `tenant_permission
  descr := "Attach `beforeValidation` authentication and `afterValidation` tenant permission guards (`scope:action`) to a `@[http_route ...]` typed route"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let perm ← parsePermSpec "tenant_permission" stx
    let permExpr := Lean.mkApp (Lean.mkConst ``AppFrame.UserService.Permission.mk) (Lean.mkStrLit perm.value)
    AppFrame.Runner.HTTPServer.registerRouteGuard decl fun declName sFVar inputTy inputFVar projExprs argTys k => do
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
      let authTy := Lean.mkApp (Lean.mkConst ``Authenticator) sFVar
      let checkerTy := Lean.mkApp (Lean.mkConst ``TenantPermissionChecker) sFVar
      Lean.Meta.withLocalDecl `instAuth .instImplicit authTy fun instAuth =>
        Lean.Meta.withLocalDecl `instChecker .instImplicit checkerTy fun instChecker => do
          let beforeGuard ← Lean.Meta.mkAppOptM ``beforeAuth #[some sFVar, some instAuth]
          let afterGuard ← Lean.Meta.mkAppOptM ``afterTenantPermWith
            #[some sFVar, some inputTy, some instAuth, some instChecker,
              some permExpr, some extractFn]
          k #[instAuth, instChecker] #[beforeGuard] #[afterGuard]
}

end

end AppFrame.UserService.Permissions
