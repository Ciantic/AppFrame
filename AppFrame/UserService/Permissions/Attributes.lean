module

public meta import Lean
public import AppFrame.Runner.HTTPServer.Core
public import AppFrame.Runner.HTTPServer.Attributes
public meta import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.Core
public import AppFrame.UserService.Permissions.HTTP

namespace UserService.Permissions

namespace Attr
syntax (name := global_permission) &"global_permission" ((ident ":" ident) <|> str) : attr
syntax (name := tenant_permission) &"tenant_permission" ((ident ":" ident) <|> str) : attr
end Attr

meta section

private def parsePermSpec (attrName : String) (stx : Lean.Syntax) : Lean.CoreM String := do
  let spec := stx[1]
  if let some s := spec.isStrLit? then
    if !isPermissionName s then
      throwError "@[{attrName}] invalid permission `{s}`; expected `entity:action`"
    return normalize s
  else if spec.getNumArgs == 1 then
    match spec[0].isStrLit? with
    | some s =>
      if !isPermissionName s then
        throwError "@[{attrName}] invalid permission `{s}`; expected `entity:action`"
      return normalize s
    | none =>
      throwError "@[{attrName}] invalid permission syntax; expected `entity:action` or `\"entity:action\"`"
  else if spec.getNumArgs == 3 then
    let entity := spec[0].getId.toString
    let action := spec[2].getId.toString
    if entity.trimAscii.isEmpty || action.trimAscii.isEmpty then
      throwError "@[{attrName}] invalid permission `{entity}:{action}`; expected non-empty `entity:action`"
    return forEntity entity action
  else
    throwError "@[{attrName}] invalid permission syntax; expected `entity:action` or `\"entity:action\"`"

meta initialize Lean.registerBuiltinAttribute {
  name := `global_permission
  descr := "Attach a `beforeValidation` global permission guard (`entity:action`) to a `@[http_route ...]` typed route"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let perm ← parsePermSpec "global_permission" stx
    HTTPServer.registerRouteGuard decl fun _declName sFVar _inputTy _inputFVar _projExprs _argTys k => do
      let authTy := Lean.mkApp (Lean.mkConst ``Authenticator) sFVar
      Lean.Meta.withLocalDecl `instAuth .instImplicit authTy fun instAuth => do
        let guardExpr ← Lean.Meta.mkAppOptM ``beforeGlobalPerm
          #[some sFVar, some instAuth, some (Lean.mkStrLit perm)]
        k #[instAuth] #[guardExpr] #[]
}

meta initialize Lean.registerBuiltinAttribute {
  name := `tenant_permission
  descr := "Attach `beforeValidation` authentication and `afterValidation` tenant permission guards (`entity:action`) to a `@[http_route ...]` typed route"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let perm ← parsePermSpec "tenant_permission" stx
    HTTPServer.registerRouteGuard decl fun declName sFVar inputTy inputFVar projExprs argTys k => do
      let mut tenantLists : Array Lean.Expr := #[]
      for i in [:projExprs.size] do
        let proj := projExprs[i]!
        let argTy := argTys[i]!
        let hasTenantsTy := Lean.mkApp (Lean.mkConst ``HasTenants) argTy
        if let some hasTenantsInst ← Lean.Meta.synthInstance? hasTenantsTy then
          let tList ← Lean.Meta.mkAppOptM ``HasTenants.tenantIds #[some argTy, some hasTenantsInst, some proj]
          tenantLists := tenantLists.push tList
      if tenantLists.isEmpty then
        throwError "@[tenant_permission] on `{declName}` requires at least one parameter with a `UserService.Permissions.HasTenants` instance"
      let mut combinedTenants := tenantLists[0]!
      for idx in [1:tenantLists.size] do
        combinedTenants ← Lean.Meta.mkAppM ``List.append #[combinedTenants, tenantLists[idx]!]
      let extractFn ← Lean.Meta.mkLambdaFVars #[inputFVar] combinedTenants
      let authTy := Lean.mkApp (Lean.mkConst ``Authenticator) sFVar
      let checkerTy := Lean.mkApp (Lean.mkConst ``TenantPermissionChecker) sFVar
      Lean.Meta.withLocalDecl `instAuth .instImplicit authTy fun instAuth =>
        Lean.Meta.withLocalDecl `instChecker .instImplicit checkerTy fun instChecker => do
          let beforeGuard ← Lean.Meta.mkAppOptM ``beforeAuth #[some sFVar, some instAuth]
          let afterGuard ← Lean.Meta.mkAppOptM ``afterTenantPermList
            #[some sFVar, some inputTy, some instAuth, some instChecker,
              some (Lean.mkStrLit perm), some extractFn]
          k #[instAuth, instChecker] #[beforeGuard] #[afterGuard]
}

end

end UserService.Permissions
