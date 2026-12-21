module

import AppFrame.Postgres

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.State
import AppFrame.HTTP
import AppFrame.Planning
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness

namespace AppFrameTests.UserService.Permissions

open AppFrameTests.Harness

private structure InvoicePatchInput where
  tenantId : AppFrame.UserService.TenantId
  note : String
  deriving Lean.FromJson, AppFrame.UserService.Permissions.OwnerTenantIds

private instance : AppFrame.Validation.Validatable InvoicePatchInput where
  validate x :=
    InvoicePatchInput.mk x.tenantId
      <$> AppFrame.Validation.field "note" (AppFrame.Validation.trimmedNonEmpty x.note)

private structure OwnerTenantInput where
  ownerTenantId : AppFrame.UserService.TenantId
  label : String
  deriving Lean.FromJson, AppFrame.UserService.Permissions.OwnerTenantIds

private structure OptionalTenantInput where
  tenantId : Option AppFrame.UserService.TenantId
  label : String
  deriving AppFrame.UserService.Permissions.OwnerTenantIds

private structure PermTestState where
  auth : AppFrame.UserService.Permissions.RequestAuthenticator
  checker : AppFrame.UserService.Permissions.PermissionChecker
  label : String
  deriving AppFrame.State.FromState

private structure AuthResponse where
  userId : String
  detail : String
  deriving Lean.ToJson

@[http_route text get "/perm-public-health"]
private def publicHealth : String :=
  "ok"

@[http_route get "/perm-who-am-i"]
private def whoAmI (principal : AppFrame.UserService.Permissions.Principal) : AuthResponse :=
  { userId := principal.subjectId, detail := principal.displayName?.getD "anonymous" }

@[http_route get "/perm-optional-who"]
private def optionalWho (opt : AppFrame.UserService.Permissions.OptionalPrincipal) : AuthResponse :=
  match opt.principal? with
  | some p => { userId := p.subjectId, detail := "authenticated" }
  | none => { userId := "none", detail := "anonymous" }

@[http_route text get "/perm-global-patch"]
private def globalPatch (auth : AppFrame.UserService.Permissions.Require ⟨"invoice:patch"⟩) : String :=
  s!"global:{auth.principal.subjectId}"

@[http_route text get "/perm-global-all"]
private def globalAll
    (auth : AppFrame.UserService.Permissions.RequireAll [⟨"invoice:patch"⟩, ⟨"invoice:query"⟩]) :
    String :=
  s!"all:{auth.principal.subjectId}"

@[http_route patch "/perm-invoices"]
private def patchInvoices
    (auth : AppFrame.UserService.Permissions.TenantAuthorized ⟨"invoice:patch"⟩ (Array InvoicePatchInput))
    (label : String) : AuthResponse :=
  { userId := auth.principal.subjectId, detail := s!"{label}:{auth.value.size}" }

@[http_route post "/perm-invoices-multi"]
private def postInvoicesMulti
    (auth : AppFrame.UserService.Permissions.TenantAuthorizedAll
      [⟨"invoice:insert"⟩, ⟨"invoice:query"⟩] (Array InvoicePatchInput)) :
    AuthResponse :=
  { userId := auth.principal.subjectId, detail := s!"multi:{auth.value.size}" }

@[http_route text get "/perm-attr-global", global_permission invoice:patch]
private def attrGlobal : String :=
  "attr-global-ok"

@[global_permission "invoice:query", http_route text get "/perm-attr-global-quoted"]
private def attrGlobalQuoted : String :=
  "attr-global-quoted-ok"

@[http_route patch "/perm-attr-tenant", tenant_permission invoice:patch]
private def attrTenant (items : Array InvoicePatchInput) (label : String)
    (principal : AppFrame.UserService.Permissions.Principal) : AuthResponse :=
  { userId := principal.subjectId, detail := s!"{label}:{items.size}" }

private def mkTenantId (suffix : String) : AppFrame.UserService.TenantId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

private def mkUserId (suffix : String) : AppFrame.UserService.UserId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

private def mkApiKeyId (suffix : String) : AppFrame.UserService.ApiKeyId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

private def pPatch : AppFrame.UserService.Permission := AppFrame.UserService.Permission.of "invoice" "patch"
private def pQuery : AppFrame.UserService.Permission := AppFrame.UserService.Permission.of "invoice" "query"
private def pInsert : AppFrame.UserService.Permission := AppFrame.UserService.Permission.of "invoice" "insert"

private def t1 : AppFrame.UserService.TenantId := mkTenantId "0001"
private def t2 : AppFrame.UserService.TenantId := mkTenantId "0002"

private def alice : AppFrame.UserService.Permissions.Principal := {
  subject := .user (mkUserId "0010") (some "alice")
  permissions := #[pPatch, pQuery]
}

private def bob : AppFrame.UserService.Permissions.Principal := {
  subject := .user (mkUserId "0020") (some "bob")
  permissions := #[pQuery]
}

private def globalUser : AppFrame.UserService.Permissions.Principal := {
  subject := .user (mkUserId "0030") (some "admin")
  permissions := #[pPatch]
}

private def globalApiKey : AppFrame.UserService.Permissions.Principal := {
  subject := .apiKey (mkApiKeyId "0040") (some "global-key")
  permissions := #[pPatch]
}

private def tenantApiKey : AppFrame.UserService.Permissions.Principal := {
  subject := .apiKey (mkApiKeyId "0050") (some "tenant-key")
  permissions := #[]
  tenantPermissions := #[(t1, #[pPatch])]
}

private def lookupUser (name : String) : IO (Option AppFrame.UserService.Permissions.Principal) :=
  match name with
  | "alice" => pure (some alice)
  | "bob" => pure (some bob)
  | "admin" => pure (some globalUser)
  | "global-key" => pure (some globalApiKey)
  | "tenant-key" => pure (some tenantApiKey)
  | _ => pure none

private def mkMockState : IO (PermTestState × IO.Ref Nat × IO.Ref Nat) := do
  let authCalls ← IO.mkRef (0 : Nat)
  let checkerCalls ← IO.mkRef (0 : Nat)
  let baseAuth := AppFrame.UserService.Permissions.devHeaderAuthenticator lookupUser
  let state : PermTestState := {
    auth := {
      authenticate := fun req => do
        authCalls.modify (· + 1)
        baseAuth.authenticate req
    }
    checker := AppFrame.UserService.Permissions.PermissionChecker.ofTenant fun principal tid perm => do
      checkerCalls.modify (· + 1)
      if principal.userId? == bob.userId? && tid == t1 && (perm == pPatch || perm == pInsert) then
        return true
      return false
    label := "perm-test"
  }
  pure (state, authCalls, checkerCalls)

@[test "Permission and principal."]
public def testPermissionAndPrincipal : IO Unit := do
  assertEq "Permission.of" pPatch.value "invoice:patch"
  assertEq "Permission.toString" (toString pPatch) "invoice:patch"
  assertEq "Permission.parse ok"
    ((AppFrame.UserService.Permission.parse "invoice:patch").toExcept.toOption) (some pPatch)
  assertEq "Permission.parse uppercase"
    ((AppFrame.UserService.Permission.parse "Invoice:Patch").toExcept.toOption) none
  assertEq "Permission.parse whitespace"
    ((AppFrame.UserService.Permission.parse " invoice:patch ").toExcept.toOption) none
  assertEq "Permission.parse blank scope"
    ((AppFrame.UserService.Permission.parse ":patch").toExcept.toOption) none
  assertEq "Permission.parse blank action"
    ((AppFrame.UserService.Permission.parse "invoice:").toExcept.toOption) none
  assertEq "Permission.parse no colon"
    ((AppFrame.UserService.Permission.parse "invoice").toExcept.toOption) none
  assertEq "Permission.parse multi colon"
    ((AppFrame.UserService.Permission.parse "a:b:c").toExcept.toOption) none
  assertEq "Permission transparent JSON" (Lean.toJson pPatch).compress "\"invoice:patch\""
  assertEq "Permission fromJson"
    ((Lean.fromJson? (α := AppFrame.UserService.Permission) (Lean.Json.str "invoice:patch")).toOption) (some pPatch)

  assertEq "Principal.hasPermission exact" (alice.hasPermission (.global pPatch)) true
  assertEq "Principal.hasPermission case mismatch" (alice.hasPermission (.global ⟨"Invoice:Patch"⟩)) false
  assertEq "Principal.hasPermission whitespace mismatch" (alice.hasPermission (.global ⟨" invoice:patch "⟩)) false
  assertEq "Principal.hasPermission missing" (alice.hasPermission (.global pInsert)) false
  assertEq "Principal.hasPermission empty" (alice.hasPermission (.global ⟨"   "⟩)) false
  assertEq "Principal.hasAllPermissions ok" (alice.hasAllPermissions [.global pPatch, .global pQuery]) true
  assertEq "Principal.hasAllPermissions missing" (alice.hasAllPermissions [.global pPatch, .global pInsert]) false
  assertEq "Principal.userId? user" alice.userId? (some (mkUserId "0010"))
  assertEq "Principal.apiKeyId? user" alice.apiKeyId? none
  assertEq "Principal.subjectId user" alice.subjectId "01950000-0000-7000-8000-000000000010"
  assertEq "Principal.displayName? user" alice.displayName? (some "alice")
  assertEq "Principal.userId? apiKey" globalApiKey.userId? none
  assertEq "Principal.apiKeyId? apiKey" globalApiKey.apiKeyId? (some (mkApiKeyId "0040"))
  assertEq "Principal.subjectId apiKey" globalApiKey.subjectId "01950000-0000-7000-8000-000000000040"
  assertEq "Principal.displayName? apiKey" globalApiKey.displayName? (some "global-key")
  assertEq "Principal.hasPermission tenant hit" (tenantApiKey.hasPermission (.tenant t1 pPatch)) true
  assertEq "Principal.hasPermission tenant wrong tenant" (tenantApiKey.hasPermission (.tenant t2 pPatch)) false
  assertEq "Principal.hasPermission tenant wrong perm" (tenantApiKey.hasPermission (.tenant t1 pInsert)) false
  if let (some bobUid, some aliceUid) := (bob.userId?, alice.userId?) then
    assertEq "identity alone grants no action" (bob.hasPermission (.user bobUid pPatch)) false
    assertEq "Principal.hasPermission user other" (bob.hasPermission (.user aliceUid pPatch)) false
  else
    throw <| IO.userError "expected user ids on bob and alice"

@[test "`OwnerTenantIds` extraction and set operations."]
public def testOwnerTenantIds : IO Unit := do
  let p1 : InvoicePatchInput := { tenantId := t1, note := "ok" }
  let p2 : OwnerTenantInput := { ownerTenantId := t2, label := "owner" }
  let p3Some : OptionalTenantInput := { tenantId := some t1, label := "some" }
  let p3None : OptionalTenantInput := { tenantId := none, label := "none" }
  let owners (ids : List AppFrame.UserService.TenantId) : AppFrame.UserService.Permissions.OwnerTenantSet :=
    AppFrame.UserService.Permissions.OwnerTenantSet.ofList ids
  assertEq "OwnerTenantIds TenantId" (AppFrame.UserService.Permissions.OwnerTenantIds.ownerTenantIds t1) (owners [t1])
  assertEq "OwnerTenantIds tenantId" (AppFrame.UserService.Permissions.OwnerTenantIds.ownerTenantIds p1) (owners [t1])
  assertEq "OwnerTenantIds ownerTenantId" (AppFrame.UserService.Permissions.OwnerTenantIds.ownerTenantIds p2) (owners [t2])
  assertEq "OwnerTenantIds Option some" (AppFrame.UserService.Permissions.OwnerTenantIds.ownerTenantIds p3Some) (owners [t1])
  assertEq "OwnerTenantIds Option none" (AppFrame.UserService.Permissions.OwnerTenantIds.ownerTenantIds p3None) (owners [])
  assertEq "OwnerTenantIds Array dedups" (AppFrame.UserService.Permissions.OwnerTenantIds.ownerTenantIds #[p1, p1]) (owners [t1])
  assertEq "OwnerTenantIds List" (AppFrame.UserService.Permissions.OwnerTenantIds.ownerTenantIds [p1]) (owners [t1])
  assertEq "OwnerTenantIds Option wrapper" (AppFrame.UserService.Permissions.OwnerTenantIds.ownerTenantIds (some p1)) (owners [t1])
  assertEq "OwnerTenantIds Option none wrapper" (AppFrame.UserService.Permissions.OwnerTenantIds.ownerTenantIds (none : Option InvoicePatchInput)) (owners [])
  assertEq "OwnerTenantSet.ofList dedups" (owners [t1, t2, t1]) (owners [t1, t2])
  assertEq "OwnerTenantSet equality is order-independent" (owners [t1, t2]) (owners [t2, t1])
  assertEq "OwnerTenantSet.append dedups" (owners [t1] ++ owners [t2, t1]) (owners [t1, t2])
  assertEq "OwnerTenantSet.empty isEmpty" (AppFrame.UserService.Permissions.OwnerTenantSet.isEmpty AppFrame.UserService.Permissions.OwnerTenantSet.empty) true

@[test "Permission extractors and request combinators."]
public def testExtractorsAndCombinators : IO Unit := do
  let publicEndpoint : AppFrame.HTTP.Endpoint Unit :=
    (publicHealth.route (S := Unit)).toHttpEndpoint?.get!
  let publicRes ← publicEndpoint.handler () { method := "GET", path := "/perm-public-health" }
  assertEq "public route status" publicRes.status 200
  assertEq "public route body" publicRes.body "ok"

  let (state, authCalls, checkerCalls) ← mkMockState
  let withAuth {S SIn : Type} [AppFrame.UserService.Permissions.Authenticator S]
      (r : AppFrame.Api.Route (AppFrame.State.WithCtx AppFrame.UserService.Permissions.Principal S) SIn) :
      AppFrame.HTTP.Endpoint S :=
    (r |>.withMiddleware AppFrame.UserService.Permissions.authenticate |>.toHttpEndpoint?).get!

  let whoRoute : AppFrame.HTTP.Endpoint PermTestState := withAuth whoAmI.route
  assertEq "Principal 401" (← whoRoute.handler state { method := "GET", path := "/perm-who-am-i" }).status 401
  authCalls.set 0
  assertEq "Principal 200" (← whoRoute.handler state { method := "GET", path := "/perm-who-am-i", headers := #[("X-User", "bob")] }).status 200
  assertEq "Principal authenticates once" (← authCalls.get) 1

  let optRoute : AppFrame.HTTP.Endpoint PermTestState :=
    (optionalWho.route |>.withMiddleware AppFrame.UserService.Permissions.authenticateOptional |>.toHttpEndpoint?).get!
  assertEq "OptionalPrincipal anon status" (← optRoute.handler state { method := "GET", path := "/perm-optional-who" }).status 200
  assertEq "OptionalPrincipal auth status" (← optRoute.handler state { method := "GET", path := "/perm-optional-who", headers := #[("x-user", "alice")] }).status 200

  let reqRoute : AppFrame.HTTP.Endpoint PermTestState := withAuth globalPatch.route
  assertEq "Require 401" (← reqRoute.handler state { method := "GET", path := "/perm-global-patch" }).status 401
  assertEq "Require 403" (← reqRoute.handler state { method := "GET", path := "/perm-global-patch", headers := #[("x-user", "bob")] }).status 403
  assertEq "Require 200" (← reqRoute.handler state { method := "GET", path := "/perm-global-patch", headers := #[("x-user", "alice")] }).status 200

  let reqAllRoute : AppFrame.HTTP.Endpoint PermTestState := withAuth globalAll.route
  assertEq "RequireAll 403 partial" (← reqAllRoute.handler state { method := "GET", path := "/perm-global-all", headers := #[("x-user", "admin")] }).status 403
  assertEq "RequireAll 200" (← reqAllRoute.handler state { method := "GET", path := "/perm-global-all", headers := #[("x-user", "alice")] }).status 200

  let patchRoute : AppFrame.HTTP.Endpoint PermTestState := withAuth patchInvoices.route
  let t1Body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"a\"},\{\"tenantId\":\"{t1.value.value}\",\"note\":\"b\"}]"
  let mixedBody := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"a\"},\{\"tenantId\":\"{t2.value.value}\",\"note\":\"b\"}]"

  assertEq "TenantAuthorized 401"
    (← patchRoute.handler state { method := "PATCH", path := "/perm-invoices", body := "{bad" }).status 401
  assertEq "TenantAuthorized 400"
    (← patchRoute.handler state { method := "PATCH", path := "/perm-invoices", headers := #[("x-user", "bob")], body := "{bad" }).status 400
  assertEq "TenantAuthorized 422"
    (← patchRoute.handler state {
      method := "PATCH", path := "/perm-invoices",
      headers := #[("x-user", "bob")],
      body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"   \"}]"
    }).status 422

  checkerCalls.set 0
  let globalRes ← patchRoute.handler state {
    method := "PATCH", path := "/perm-invoices",
    headers := #[("x-user", "admin")],
    body := mixedBody
  }
  assertEq "TenantAuthorized global 200" globalRes.status 200
  assertEq "TenantAuthorized global skips checker" (← checkerCalls.get) 0

  checkerCalls.set 0
  let tenantRes ← patchRoute.handler state {
    method := "PATCH", path := "/perm-invoices",
    headers := #[("x-user", "bob")],
    body := t1Body
  }
  assertEq "TenantAuthorized tenant 200" tenantRes.status 200
  assertEq "TenantAuthorized deduplicates tenantIds" (← checkerCalls.get) 1

  let deniedMixed ← patchRoute.handler state {
    method := "PATCH", path := "/perm-invoices",
    headers := #[("x-user", "bob")],
    body := mixedBody
  }
  assertEq "TenantAuthorized mixed 403" deniedMixed.status 403
  assertEq "TenantAuthorized empty array 403"
    (← patchRoute.handler state { method := "PATCH", path := "/perm-invoices", headers := #[("x-user", "bob")], body := "[]" }).status 403
  assertEq "TenantAuthorized empty array global 200"
    (← patchRoute.handler state { method := "PATCH", path := "/perm-invoices", headers := #[("x-user", "admin")], body := "[]" }).status 200

  let multiRoute : AppFrame.HTTP.Endpoint PermTestState := withAuth postInvoicesMulti.route
  checkerCalls.set 0
  let multiOk ← multiRoute.handler state {
    method := "POST", path := "/perm-invoices-multi",
    headers := #[("x-user", "bob")],
    body := t1Body
  }
  assertEq "TenantAuthorizedAll 200" multiOk.status 200
  assertEq "TenantAuthorizedAll only checks missing perm" (← checkerCalls.get) 1

  let authRoute := publicHealth.route |>.withMiddleware AppFrame.UserService.Permissions.authenticate
  assertEq "authenticate sets requireAuth" authRoute.metadata.requireAuth true
  assertEq "authenticate leaves permissions empty" authRoute.metadata.permissions []
  assertEq "authenticate records unauthorized error"
    (authRoute.metadata.errors.flatMap (fun s => s.variants.map (·.code))) #["unauthorized"]
  let wrappedAuth : AppFrame.HTTP.Endpoint PermTestState := authRoute.toHttpEndpoint?.get!
  assertEq "authenticate 401" (← wrappedAuth.handler state { method := "GET", path := "/perm-public-health" }).status 401
  assertEq "authenticate 200" (← wrappedAuth.handler state { method := "GET", path := "/perm-public-health", headers := #[("x-user", "bob")] }).status 200

  let authAndPerm :=
    AppFrame.UserService.Permissions.authenticate (S := PermTestState)
      |>.andThen (AppFrame.UserService.Permissions.requirePerm pPatch)
  let permRoute := publicHealth.route |>.withMiddleware authAndPerm
  assertEq "requirePerm sets requireAuth" permRoute.metadata.requireAuth true
  assertEq "requirePerm sets permissions" permRoute.metadata.permissions [pPatch.value]
  assertEq "authenticate + requirePerm records forbidden and unauthorized errors"
    (permRoute.metadata.errors.flatMap (fun s => s.variants.map (·.code))) #["forbidden", "unauthorized"]
  let wrappedPerm := permRoute.toHttpEndpoint?.get!
  assertEq "requirePerm 401" (← wrappedPerm.handler state { method := "GET", path := "/perm-public-health" }).status 401
  assertEq "requirePerm 403" (← wrappedPerm.handler state { method := "GET", path := "/perm-public-health", headers := #[("x-user", "bob")] }).status 403
  authCalls.set 0
  assertEq "requirePerm 200" (← wrappedPerm.handler state { method := "GET", path := "/perm-public-health", headers := #[("x-user", "alice")] }).status 200
  assertEq "authenticate + requirePerm authenticates once" (← authCalls.get) 1

  let authAndPerms :=
    AppFrame.UserService.Permissions.authenticate (S := PermTestState)
      |>.andThen (AppFrame.UserService.Permissions.requirePerms [pPatch, pQuery])
  let permsRoute := publicHealth.route |>.withMiddleware authAndPerms
  assertEq "requirePerms sets requireAuth" permsRoute.metadata.requireAuth true
  assertEq "requirePerms sets permissions" permsRoute.metadata.permissions [pPatch.value, pQuery.value]
  let wrappedPerms := permsRoute.toHttpEndpoint?.get!
  assertEq "requirePerms 403" (← wrappedPerms.handler state { method := "GET", path := "/perm-public-health", headers := #[("x-user", "admin")] }).status 403
  assertEq "requirePerms 200" (← wrappedPerms.handler state { method := "GET", path := "/perm-public-health", headers := #[("x-user", "alice")] }).status 200

@[test "Permission attributes."]
public def testPermissionAttributes : IO Unit := do
  let (state, authCalls, checkerCalls) ← mkMockState
  let t1Body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"a\"},\{\"tenantId\":\"{t1.value.value}\",\"note\":\"b\"}]"
  let mixedBody := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"a\"},\{\"tenantId\":\"{t2.value.value}\",\"note\":\"b\"}]"

  let authedRouter := AppFrame.Api.Router.empty
    |>.addRoute attrGlobal.route
    |>.addRoute attrGlobalQuoted.route
    |>.addRoute attrTenant.route
  let router := AppFrame.Api.Router.empty
    |>.scope AppFrame.UserService.Permissions.authenticate authedRouter
  let some scopedTenantRoute := router.routes[2]?
    | throw <| IO.userError "FAIL [Permissions]: expected scopedTenantRoute"
  assertEq "scoped attrTenant sets requireAuth" scopedTenantRoute.metadata.requireAuth true
  assertEq "scoped attrTenant leaves global permissions empty" scopedTenantRoute.metadata.permissions []
  assertEq "scoped attrTenant sets scopedPermissions" scopedTenantRoute.metadata.scopedPermissions [pPatch.value]
  let server := AppFrame.HTTP.Server.withState state
    |>.addEndpoints router.toHttpEndpoints
  let some attrGlobalRoute := server.endpoints[0]?
    | throw <| IO.userError "FAIL [Permissions]: expected attrGlobalRoute"
  let some attrGlobalQuotedRoute := server.endpoints[1]?
    | throw <| IO.userError "FAIL [Permissions]: expected attrGlobalQuotedRoute"
  let some attrTenantRoute := server.endpoints[2]?
    | throw <| IO.userError "FAIL [Permissions]: expected attrTenantRoute"

  let _attrGlobalRoute : AppFrame.Api.Route
      (AppFrame.State.WithCtx AppFrame.UserService.Permissions.Principal PermTestState)
      (AppFrame.State.WithCtx (AppFrame.Api.Validated Unit)
        (AppFrame.State.WithCtx AppFrame.UserService.Permissions.Principal PermTestState)) :=
    attrGlobal.route
  assertEq "attr global 401" (← attrGlobalRoute.handler state { method := "GET", path := "/perm-attr-global" }).status 401
  assertEq "attr global 403" (← attrGlobalRoute.handler state { method := "GET", path := "/perm-attr-global", headers := #[("x-user", "bob")] }).status 403
  authCalls.set 0
  assertEq "attr global 200" (← attrGlobalRoute.handler state { method := "GET", path := "/perm-attr-global", headers := #[("x-user", "alice")] }).status 200
  assertEq "attr global authenticates once" (← authCalls.get) 1

  assertEq "attr global quoted 200" (← attrGlobalQuotedRoute.handler state { method := "GET", path := "/perm-attr-global-quoted", headers := #[("x-user", "bob")] }).status 200
  assertEq "attr global quoted 403" (← attrGlobalQuotedRoute.handler state { method := "GET", path := "/perm-attr-global-quoted", headers := #[("x-user", "admin")] }).status 403

  let _attrTenantRoute : AppFrame.Api.Route
      (AppFrame.State.WithCtx AppFrame.UserService.Permissions.Principal PermTestState)
      (AppFrame.State.WithCtx (AppFrame.Api.Validated (Array InvoicePatchInput × String × AppFrame.UserService.Permissions.Principal))
        (AppFrame.State.WithCtx AppFrame.UserService.Permissions.Principal PermTestState)) :=
    attrTenant.route
  assertEq "attr tenant 401 before body" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", body := "{bad" }).status 401
  assertEq "attr tenant 400 bad json" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", headers := #[("x-user", "bob")], body := "{bad" }).status 400
  assertEq "attr tenant 422 validation" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", headers := #[("x-user", "bob")], body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"  \"}]" }).status 422

  checkerCalls.set 0
  assertEq "attr tenant global 200" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", headers := #[("x-user", "admin")], body := mixedBody }).status 200
  assertEq "attr tenant global skips checker" (← checkerCalls.get) 0

  authCalls.set 0
  checkerCalls.set 0
  assertEq "attr tenant scoped 200" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", headers := #[("x-user", "bob")], body := t1Body }).status 200
  assertEq "attr tenant authenticates once (middleware + afterValidation + Principal param)" (← authCalls.get) 1
  assertEq "attr tenant deduplicates" (← checkerCalls.get) 1
  assertEq "attr tenant mixed 403" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", headers := #[("x-user", "bob")], body := mixedBody }).status 403
  assertEq "attr tenant empty 403" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", headers := #[("x-user", "bob")], body := "[]" }).status 403

@[test "API key permissions."]
public def testApiKeyPermissions : IO Unit := do
  let (state, _, checkerCalls) ← mkMockState
  let t1Body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"a\"},\{\"tenantId\":\"{t1.value.value}\",\"note\":\"b\"}]"
  let mixedBody := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"a\"},\{\"tenantId\":\"{t2.value.value}\",\"note\":\"b\"}]"

  let authedRouter := AppFrame.Api.Router.empty
    |>.addRoute attrGlobal.route
    |>.addRoute attrTenant.route
  let router := AppFrame.Api.Router.empty
    |>.scope AppFrame.UserService.Permissions.authenticate authedRouter
  let server := AppFrame.HTTP.Server.withState state
    |>.addEndpoints router.toHttpEndpoints
  let some attrGlobalRoute := server.endpoints[0]?
    | throw <| IO.userError "FAIL [Permissions]: expected attrGlobalRoute"
  let some attrTenantRoute := server.endpoints[1]?
    | throw <| IO.userError "FAIL [Permissions]: expected attrTenantRoute"

  assertEq "apiKey global 200" (← attrGlobalRoute.handler state { method := "GET", path := "/perm-attr-global", headers := #[("x-user", "global-key")] }).status 200
  assertEq "apiKey tenant-key global 403" (← attrGlobalRoute.handler state { method := "GET", path := "/perm-attr-global", headers := #[("x-user", "tenant-key")] }).status 403

  checkerCalls.set 0
  assertEq "apiKey pre-resolved tenant 200" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", headers := #[("x-user", "tenant-key")], body := t1Body }).status 200
  assertEq "apiKey pre-resolved tenant skips checker" (← checkerCalls.get) 0
  assertEq "apiKey pre-resolved wrong tenant 403" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", headers := #[("x-user", "tenant-key")], body := mixedBody }).status 403
  assertEq "apiKey pre-resolved empty tenants 403" (← attrTenantRoute.handler state { method := "PATCH", path := "/perm-attr-tenant", headers := #[("x-user", "tenant-key")], body := "[]" }).status 403

section CompositeWriteGuards
open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

@[db_write_guard (userId),
  db_query_ops { id, userId : (eq, any) }]
private structure UserPref where
  id : AppFrame.Primitives.UuidV7
  userId : AppFrame.UserService.UserId
  theme : String
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbMergeable, DbDeleteable, BEq, Repr

@[db_write_guard (tenantId, userId),
  db_query_ops { id, tenantId, userId : (eq, any) }]
private structure PersonalNote where
  id : AppFrame.Primitives.UuidV7
  tenantId : AppFrame.UserService.TenantId
  userId : AppFrame.UserService.UserId
  body : String
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbMergeable, DbDeleteable, BEq, Repr

private def wgBobId : AppFrame.UserService.UserId := ⟨⟨"01950000-0000-7000-8000-000000000511"⟩⟩
private def wgAliceId : AppFrame.UserService.UserId := ⟨⟨"01950000-0000-7000-8000-000000000512"⟩⟩
private def wgNoteId1 : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000501"⟩
private def wgNoteId2 : AppFrame.Primitives.UuidV7 := ⟨"01950000-0000-7000-8000-000000000502"⟩

private structure UserOnlyState where
  principal : AppFrame.UserService.Permissions.Principal
  checker : AppFrame.UserService.Permissions.PermissionChecker
  deriving AppFrame.State.FromState

private structure TenantUserState where
  principal : AppFrame.UserService.Permissions.Principal
  checker : AppFrame.UserService.Permissions.PermissionChecker
  deriving AppFrame.State.FromState

@[test "User-only and composite tenant+user write guards enforce scoped query and row authorization."]
public def testUserAndCompositeWriteGuardAuth : IO Unit := do
  -- Verify WriteGuards instances
  let _wgPref : AppFrame.Sql.WriteGuards UserPref ["userId"] := inferInstance
  let _wgNote : AppFrame.Sql.WriteGuards PersonalNote ["tenantId", "userId"] := inferInstance

  let selfUserChecker := AppFrame.UserService.Permissions.PermissionChecker.ofSingle fun principal sp =>
    match sp with
    | .user uid perm => pure (principal.userId? == some uid &&
        (perm.value == "userpref:query" || perm.value == "userpref:patch"))
    | _ => pure false
  let bobState : UserOnlyState := {
    principal := { subject := .user wgBobId (some "bob") }
    checker := selfUserChecker
  }
  let adminState : UserOnlyState := {
    principal := {
      subject := .user wgAliceId (some "admin")
      permissions := #[
        AppFrame.UserService.Permission.of "userpref" "query",
        AppFrame.UserService.Permission.of "userpref" "patch",
        AppFrame.UserService.Permission.of "personalnote" "query",
        AppFrame.UserService.Permission.of "personalnote" "patch",
        AppFrame.UserService.Permission.of "personalnote" "delete"
      ]
    }
    checker := selfUserChecker
  }

  -- UserPref (userId write guard): bob can query/patch his own rows, not alice's or unguarded
  let prefQOwn := UserPref.query |>.filter (UserPref.cols.userId.eq wgBobId)
  let prefQOther := UserPref.query |>.filter (UserPref.cols.userId.eq wgAliceId)
  let prefQAll := UserPref.query
  assertTrue "user guard allows own query"
    ((← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) UserPref .user QueryGraph.empty [AppFrame.UserService.Permission.of "userpref" "query"] bobState prefQOwn).isOk)
  assertTrue "user guard rejects other user's query"
    (!(← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) UserPref .user QueryGraph.empty [AppFrame.UserService.Permission.of "userpref" "query"] bobState prefQOther).isOk)
  assertTrue "user guard rejects unfiltered query without global perm"
    (!(← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) UserPref .user QueryGraph.empty [AppFrame.UserService.Permission.of "userpref" "query"] bobState prefQAll).isOk)
  assertTrue "user guard allows unfiltered query with global perm"
    ((← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) UserPref .user QueryGraph.empty [AppFrame.UserService.Permission.of "userpref" "query"] adminState prefQAll).isOk)

  let ownPrefPatch : UserPref.Patch := { id := wgNoteId1, userId := some wgBobId, theme := .present "dark" }
  let otherPrefPatch : UserPref.Patch := { id := wgNoteId1, userId := some wgAliceId, theme := .present "dark" }
  let unguardedPrefPatch : UserPref.Patch := { id := wgNoteId1, theme := .present "dark" }
  assertTrue "user guard allows own patch"
    ((← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := UserPref) bobState #[ownPrefPatch]).isOk)
  assertTrue "user guard rejects other user's patch"
    (!(← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := UserPref) bobState #[otherPrefPatch]).isOk)
  assertTrue "user guard rejects unguarded patch without global perm"
    (!(← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := UserPref) bobState #[unguardedPrefPatch]).isOk)
  assertTrue "user guard allows unguarded patch with global perm"
    ((← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := UserPref) adminState #[unguardedPrefPatch]).isOk)

  -- PersonalNote (tenantId + userId composite write guard)
  let bobTenantState : TenantUserState := {
    principal := { subject := .user wgBobId (some "bob") }
    checker := AppFrame.UserService.Permissions.PermissionChecker.ofTenant fun p tid perm =>
      pure (p.userId? == some wgBobId && tid == t1 &&
        (perm == AppFrame.UserService.Permission.of "personalnote" "query" ||
         perm == AppFrame.UserService.Permission.of "personalnote" "patch" ||
         perm == AppFrame.UserService.Permission.of "personalnote" "delete"))
  }
  let adminTenantState : TenantUserState := {
    principal := adminState.principal
    checker := { checkAll := fun _ _ => pure false }
  }

  let noteQOwn := PersonalNote.query
    |>.filter (PersonalNote.cols.tenantId.eq t1)
    |>.filter (PersonalNote.cols.userId.eq wgBobId)
  let noteQWrongTenant := PersonalNote.query
    |>.filter (PersonalNote.cols.tenantId.eq t2)
    |>.filter (PersonalNote.cols.userId.eq wgBobId)
  let noteQWrongUser := PersonalNote.query
    |>.filter (PersonalNote.cols.tenantId.eq t1)
    |>.filter (PersonalNote.cols.userId.eq wgAliceId)
  let noteQAll := PersonalNote.query

  for partialQuery in [PersonalNote.query |>.filter (PersonalNote.cols.tenantId.eq t1),
      PersonalNote.query |>.filter (PersonalNote.cols.userId.eq wgBobId)] do
    assertTrue "partial query requires global permission" (!(← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) PersonalNote .tenantUser QueryGraph.empty [AppFrame.UserService.Permission.of "personalnote" "query"] bobTenantState partialQuery).isOk)
    assertTrue "global grant covers partial query" (← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) PersonalNote .tenantUser QueryGraph.empty [AppFrame.UserService.Permission.of "personalnote" "query"] adminTenantState partialQuery).isOk
  assertTrue "composite guard allows matching tenant+user query"
    ((← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) PersonalNote .tenantUser QueryGraph.empty [AppFrame.UserService.Permission.of "personalnote" "query"] bobTenantState noteQOwn).isOk)
  assertTrue "composite guard rejects wrong tenant query"
    (!(← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) PersonalNote .tenantUser QueryGraph.empty [AppFrame.UserService.Permission.of "personalnote" "query"] bobTenantState noteQWrongTenant).isOk)
  assertTrue "composite guard rejects wrong user query"
    (!(← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) PersonalNote .tenantUser QueryGraph.empty [AppFrame.UserService.Permission.of "personalnote" "query"] bobTenantState noteQWrongUser).isOk)
  assertTrue "composite guard rejects unfiltered query without global perm"
    (!(← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) PersonalNote .tenantUser QueryGraph.empty [AppFrame.UserService.Permission.of "personalnote" "query"] bobTenantState noteQAll).isOk)
  assertTrue "composite guard allows unfiltered query with global perm"
    ((← AppFrame.UserService.Permissions.authorizeScopedQuery (b := .postgres) PersonalNote .tenantUser QueryGraph.empty [AppFrame.UserService.Permission.of "personalnote" "query"] adminTenantState noteQAll).isOk)

  let ownNotePatch : PersonalNote.Patch := {
    id := wgNoteId1, tenantId := some t1, userId := some wgBobId, body := .present "hi"
  }
  let wrongUserNotePatch : PersonalNote.Patch := {
    id := wgNoteId1, tenantId := some t1, userId := some wgAliceId, body := .present "hi"
  }
  let unguardedNotePatch : PersonalNote.Patch := {
    id := wgNoteId1, body := .present "hi"
  }
  assertTrue "composite guard allows own patch"
    ((← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) bobTenantState #[ownNotePatch]).isOk)
  assertTrue "composite guard rejects wrong user patch"
    (!(← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) bobTenantState #[wrongUserNotePatch]).isOk)
  assertTrue "composite guard rejects unguarded patch without global perm"
    (!(← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) bobTenantState #[unguardedNotePatch]).isOk)
  assertTrue "composite guard allows unguarded patch with global perm"
    ((← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) adminTenantState #[unguardedNotePatch]).isOk)

  -- Composite Delete SQL includes both write guards when present, or only the provided subset
  let delBoth : PersonalNote.Delete := { id := wgNoteId1, tenantId := some t1, userId := some wgBobId }
  let delTenantOnly : PersonalNote.Delete := { id := wgNoteId2, tenantId := some t1 }
  let delPlan ← IO.ofExcept <| (AppFrame.Planning.planDelete (M := PersonalNote) (target := .postgres) #[delBoth, delTenantOnly]).mapError (IO.userError ∘ toString)
  assertTrue "composite delete binds wg_0 (all present)" (delPlan.sql.contains "_t.\"tenantId\" = _v.\"wg_0\"")
  assertTrue "composite delete binds wg_1 (mixed IS NULL OR)"
    (delPlan.sql.contains "(_v.\"wg_1\" IS NULL OR _t.\"userId\" = _v.\"wg_1\")")

private structure ScopedCheckerState where
  principal : AppFrame.UserService.Permissions.Principal
  checker : AppFrame.UserService.Permissions.PermissionChecker
  deriving AppFrame.State.FromState

@[test "Composite guards require complete ownership even with a tenant-wide policy."]
public def testScopedPermissionCheckerMatrix : IO Unit := do
  let _wgfPref : WriteGuardsFilterable UserPref := inferInstance
  let _wgfNote : WriteGuardsFilterable PersonalNote := inferInstance

  let memberState : ScopedCheckerState := {
    principal := { subject := .user wgBobId (some "bob") }
    checker := AppFrame.UserService.Permissions.PermissionChecker.ofSingle fun _ sp =>
      match sp with
      | .tenantUser tid uid _ => pure (tid == t1 && uid == wgBobId)
      | _ => pure false
  }
  let tenantAdminState : ScopedCheckerState := {
    principal := { subject := .user wgAliceId (some "alice") }
    checker := AppFrame.UserService.Permissions.PermissionChecker.ofSingle fun _ sp =>
      match sp with
      | .tenant tid _ => pure (tid == t1)
      | .tenantUser tid _ _ => pure (tid == t1)
      | _ => pure false
  }

  let ownRow : PersonalNote.Patch := { id := wgNoteId1, tenantId := some t1, userId := some wgBobId, body := .present "x" }
  let tenantWideRow : PersonalNote.Patch := { id := wgNoteId1, tenantId := some t1, body := .present "x" }
  let userWideRow : PersonalNote.Patch := { id := wgNoteId1, userId := some wgBobId, body := .present "x" }
  let globalRow : PersonalNote.Patch := { id := wgNoteId1, body := .present "x" }

  let calls ← IO.mkRef (#[] : Array Nat)
  let counting := { memberState with checker := { checkAll := fun _ checks => do
    calls.modify (·.push checks.size)
    return true } }
  let rows := (Array.replicate 100 ownRow).push { ownRow with tenantId := some t2 }
  assertTrue "authorize repeated rows" (← PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) counting rows).isOk
  assertEq "one batch of two distinct requirements" (← calls.get) #[2]
  for row in [userWideRow, tenantWideRow, globalRow] do
    assertTrue "incomplete guards require explicit global grant"
      (!(← PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) counting #[ownRow, row]).isOk)
  assertEq "missing global grants cannot be delegated" (← calls.get) #[2]

  -- Member with tenantUser-only grant: only (some t1, some bobId) is allowed; omitting userId is rejected
  assertTrue "member allows ownRow"
    ((← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) memberState #[ownRow]).isOk)
  assertTrue "member rejects tenantWideRow (omitted userId)"
    (!(← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) memberState #[tenantWideRow]).isOk)
  assertTrue "member rejects userWideRow (omitted tenantId)"
    (!(← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) memberState #[userWideRow]).isOk)
  assertTrue "member rejects globalRow"
    (!(← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) memberState #[globalRow]).isOk)

  -- Even a tenant-wide grant cannot implicitly relax a composite guard.
  assertTrue "tenantAdmin allows ownRow"
    ((← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) tenantAdminState #[ownRow]).isOk)
  assertTrue "tenantAdmin needs global permission for partial guards"
    (!(← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) tenantAdminState #[tenantWideRow]).isOk)
  assertTrue "tenantAdmin rejects globalRow"
    (!(← AppFrame.Repository.PatchAuthorizer.authorize (b := .postgres) (M := PersonalNote) tenantAdminState #[globalRow]).isOk)

end CompositeWriteGuards

end AppFrameTests.UserService.Permissions
