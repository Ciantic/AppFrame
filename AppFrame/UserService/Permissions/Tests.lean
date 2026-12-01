module

import Lean.Data.Json
import AppFrame.Common.Validation
import AppFrame.Runner.State
import AppFrame.Runner.HTTPServer
import AppFrame.Runner.SQLx
import AppFrame.Runner.PgtestServer
import AppFrame.UserService
import AppFrame.UserService.Permissions

private structure InvoicePatchInput where
  tenantId : AppFrame.UserService.TenantId
  note : String
  deriving Lean.FromJson, AppFrame.UserService.Permissions.OwnerTenantIds

private instance : AppFrame.Common.Validation.Validatable InvoicePatchInput where
  validate x :=
    InvoicePatchInput.mk x.tenantId
      <$> AppFrame.Common.Validation.field "note" (AppFrame.Common.Validation.trimmedNonEmpty x.note)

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
  checker : AppFrame.UserService.Permissions.TenantChecker
  label : String
  deriving AppFrame.Runner.State.FromState

private structure DbPermTestState where
  auth : AppFrame.UserService.Permissions.RequestAuthenticator
  checker : AppFrame.UserService.Permissions.TenantChecker
  pool : AppFrame.Runner.SQLx.Pool
  deriving AppFrame.Runner.State.FromState

private structure AuthResponse where
  userId : String
  detail : String
  deriving Lean.ToJson

@[http_route text get "/public-health"]
private def publicHealth : String :=
  "ok"

@[http_route get "/who-am-i"]
private def whoAmI (principal : AppFrame.UserService.Permissions.Principal) : AuthResponse :=
  { userId := principal.userId.value.value, detail := principal.userName.getD "anonymous" }

@[http_route get "/optional-who"]
private def optionalWho (opt : AppFrame.UserService.Permissions.OptionalPrincipal) : AuthResponse :=
  match opt.principal? with
  | some p => { userId := p.userId.value.value, detail := "authenticated" }
  | none => { userId := "none", detail := "anonymous" }

@[http_route text get "/global-patch"]
private def globalPatch (auth : AppFrame.UserService.Permissions.Require { value := "invoice:patch" }) : String :=
  s!"global:{auth.principal.userId.value.value}"

@[http_route text get "/global-all"]
private def globalAll
    (auth : AppFrame.UserService.Permissions.RequireAll [{ value := "invoice:patch" }, { value := "invoice:query" }]) :
    String :=
  s!"all:{auth.principal.userId.value.value}"

@[http_route patch "/invoices"]
private def patchInvoices
    (auth : AppFrame.UserService.Permissions.TenantAuthorized { value := "invoice:patch" } (Array InvoicePatchInput))
    (label : String) : AuthResponse :=
  { userId := auth.principal.userId.value.value, detail := s!"{label}:{auth.value.size}" }

@[http_route post "/invoices-multi"]
private def postInvoicesMulti
    (auth : AppFrame.UserService.Permissions.TenantAuthorizedAll
      [{ value := "invoice:insert" }, { value := "invoice:query" }] (Array InvoicePatchInput)) :
    AuthResponse :=
  { userId := auth.principal.userId.value.value, detail := s!"multi:{auth.value.size}" }

@[http_route patch "/db-invoices"]
private def patchDbInvoices
    (auth : AppFrame.UserService.Permissions.TenantAuthorized { value := "invoice:patch" } (Array InvoicePatchInput)) :
    AuthResponse :=
  { userId := auth.principal.userId.value.value, detail := s!"db:{auth.value.size}" }

@[http_route text get "/attr-global", global_permission invoice:patch]
private def attrGlobal : String :=
  "attr-global-ok"

@[global_permission "invoice:query", http_route text get "/attr-global-quoted"]
private def attrGlobalQuoted : String :=
  "attr-global-quoted-ok"

@[http_route patch "/attr-tenant", tenant_permission invoice:patch]
private def attrTenant (items : Array InvoicePatchInput) (label : String) : AuthResponse :=
  { userId := "attr", detail := s!"{label}:{items.size}" }

@[tenant_permission "invoice:patch", http_route patch "/attr-tenant-quoted"]
private def attrTenantQuoted (items : Array InvoicePatchInput) : AuthResponse :=
  { userId := "attr", detail := s!"quoted:{items.size}" }

private def assertEq [BEq α] [Repr α] (label : String) (actual expected : α) : IO Unit := do
  if actual != expected then
    throw <| IO.userError s!"FAIL [{label}]: expected {repr expected}, got {repr actual}"

private def mkTenantId (suffix : String) : AppFrame.UserService.TenantId :=
  { value := { value := s!"01950000-0000-7000-8000-00000000{suffix}" } }

private def mkUserId (suffix : String) : AppFrame.UserService.UserId :=
  { value := { value := s!"01950000-0000-7000-8000-00000000{suffix}" } }

public def main : IO Unit := do
  -- 1. AppFrame.UserService.Permission primitive helpers
  let pPatch := AppFrame.UserService.Permission.of "invoice" "patch"
  let pQuery := AppFrame.UserService.Permission.of "invoice" "query"
  let pInsert := AppFrame.UserService.Permission.of "invoice" "insert"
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

  -- 2. Principal permission helpers
  let alice : AppFrame.UserService.Permissions.Principal := {
    userId := mkUserId "0010"
    userName := some "alice"
    permissions := #[pPatch, pQuery]
  }
  assertEq "Principal.hasPermission exact" (alice.hasPermission pPatch) true
  assertEq "Principal.hasPermission case mismatch" (alice.hasPermission { value := "Invoice:Patch" }) false
  assertEq "Principal.hasPermission whitespace mismatch" (alice.hasPermission { value := " invoice:patch " }) false
  assertEq "Principal.hasPermission missing" (alice.hasPermission pInsert) false
  assertEq "Principal.hasPermission empty" (alice.hasPermission { value := "   " }) false
  assertEq "Principal.hasAllPermissions ok" (alice.hasAllPermissions [pPatch, pQuery]) true
  assertEq "Principal.hasAllPermissions missing" (alice.hasAllPermissions [pPatch, pInsert]) false

  -- 3. deriving AppFrame.UserService.Permissions.OwnerTenantIds
  let t1 := mkTenantId "0001"
  let t2 := mkTenantId "0002"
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

  -- 4. Optionality: unprotected route works with Unit state (no auth state required)
  let publicRoute : AppFrame.Runner.HTTPServer.Route Unit := publicHealth.route
  let publicRes ← publicRoute.handler () { method := "GET", path := "/public-health" }
  assertEq "public route status" publicRes.status 200
  assertEq "public route body" publicRes.body "ok"

  -- 5. Setup mock state with call counter for TenantChecker
  let bob : AppFrame.UserService.Permissions.Principal := {
    userId := mkUserId "0020"
    userName := some "bob"
    permissions := #[pQuery]
  }
  let globalUser : AppFrame.UserService.Permissions.Principal := {
    userId := mkUserId "0030"
    userName := some "admin"
    permissions := #[pPatch]
  }
  let lookupUser : String → IO (Option AppFrame.UserService.Permissions.Principal) := fun name =>
    match name with
    | "alice" => pure (some alice)
    | "bob" => pure (some bob)
    | "admin" => pure (some globalUser)
    | _ => pure none

  let checkerCalls ← IO.mkRef (0 : Nat)
  let state : PermTestState := {
    auth := AppFrame.UserService.Permissions.devHeaderAuthenticator lookupUser
    checker := {
      hasPermission := fun principal tid perm => do
        checkerCalls.modify (· + 1)
        if principal.userId == bob.userId && tid == t1 && (perm == pPatch || perm == pInsert) then
          return true
        return false
    }
    label := "perm-test"
  }

  -- 6. Principal extractor (401 vs 200)
  let whoRoute : AppFrame.Runner.HTTPServer.Route PermTestState := whoAmI.route
  let whoUnauth ← whoRoute.handler state { method := "GET", path := "/who-am-i" }
  assertEq "Principal 401" whoUnauth.status 401
  let whoAuth ← whoRoute.handler state { method := "GET", path := "/who-am-i", headers := #[("X-User", "bob")] }
  assertEq "Principal 200" whoAuth.status 200

  -- 7. OptionalPrincipal extractor (200 anonymous and authenticated)
  let optRoute : AppFrame.Runner.HTTPServer.Route PermTestState := optionalWho.route
  let optAnon ← optRoute.handler state { method := "GET", path := "/optional-who" }
  assertEq "OptionalPrincipal anon status" optAnon.status 200
  let optAuth ← optRoute.handler state { method := "GET", path := "/optional-who", headers := #[("x-user", "alice")] }
  assertEq "OptionalPrincipal auth status" optAuth.status 200

  -- 8. Require and RequireAll extractors
  let reqRoute : AppFrame.Runner.HTTPServer.Route PermTestState := globalPatch.route
  assertEq "Require 401" (← reqRoute.handler state { method := "GET", path := "/global-patch" }).status 401
  assertEq "Require 403" (← reqRoute.handler state { method := "GET", path := "/global-patch", headers := #[("x-user", "bob")] }).status 403
  assertEq "Require 200" (← reqRoute.handler state { method := "GET", path := "/global-patch", headers := #[("x-user", "alice")] }).status 200

  let reqAllRoute : AppFrame.Runner.HTTPServer.Route PermTestState := globalAll.route
  assertEq "RequireAll 403 partial" (← reqAllRoute.handler state { method := "GET", path := "/global-all", headers := #[("x-user", "admin")] }).status 403
  assertEq "RequireAll 200" (← reqAllRoute.handler state { method := "GET", path := "/global-all", headers := #[("x-user", "alice")] }).status 200

  -- 9. TenantAuthorized on validated JSON route
  let patchRoute : AppFrame.Runner.HTTPServer.Route PermTestState := patchInvoices.route
  let t1Body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"a\"},\{\"tenantId\":\"{t1.value.value}\",\"note\":\"b\"}]"
  let mixedBody := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"a\"},\{\"tenantId\":\"{t2.value.value}\",\"note\":\"b\"}]"

  -- 401 before body parse
  assertEq "TenantAuthorized 401"
    (← patchRoute.handler state { method := "PATCH", path := "/invoices", body := "{bad" }).status 401

  -- 400 on malformed JSON
  assertEq "TenantAuthorized 400"
    (← patchRoute.handler state { method := "PATCH", path := "/invoices", headers := #[("x-user", "bob")], body := "{bad" }).status 400

  -- 422 on validation failure
  assertEq "TenantAuthorized 422"
    (← patchRoute.handler state {
      method := "PATCH", path := "/invoices",
      headers := #[("x-user", "bob")],
      body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"   \"}]"
    }).status 422

  -- 200 via global permission without invoking TenantChecker
  checkerCalls.set 0
  let globalRes ← patchRoute.handler state {
    method := "PATCH", path := "/invoices",
    headers := #[("x-user", "admin")],
    body := mixedBody
  }
  assertEq "TenantAuthorized global 200" globalRes.status 200
  assertEq "TenantAuthorized global skips checker" (← checkerCalls.get) 0

  -- 200 via tenant permission with deduplicated tenant check (2 items in t1 -> 1 call)
  checkerCalls.set 0
  let tenantRes ← patchRoute.handler state {
    method := "PATCH", path := "/invoices",
    headers := #[("x-user", "bob")],
    body := t1Body
  }
  assertEq "TenantAuthorized tenant 200" tenantRes.status 200
  assertEq "TenantAuthorized deduplicates tenantIds" (← checkerCalls.get) 1

  -- 403 when one of two tenants is denied
  let deniedMixed ← patchRoute.handler state {
    method := "PATCH", path := "/invoices",
    headers := #[("x-user", "bob")],
    body := mixedBody
  }
  assertEq "TenantAuthorized mixed 403" deniedMixed.status 403

  -- 403 fail-closed on empty array without global permission; 200 with global permission
  assertEq "TenantAuthorized empty array 403"
    (← patchRoute.handler state { method := "PATCH", path := "/invoices", headers := #[("x-user", "bob")], body := "[]" }).status 403
  assertEq "TenantAuthorized empty array global 200"
    (← patchRoute.handler state { method := "PATCH", path := "/invoices", headers := #[("x-user", "admin")], body := "[]" }).status 200

  -- 10. TenantAuthorizedAll (one global perm + one tenant-scoped perm)
  let multiRoute : AppFrame.Runner.HTTPServer.Route PermTestState := postInvoicesMulti.route
  checkerCalls.set 0
  let multiOk ← multiRoute.handler state {
    method := "POST", path := "/invoices-multi",
    headers := #[("x-user", "bob")],
    body := t1Body
  }
  assertEq "TenantAuthorizedAll 200" multiOk.status 200
  assertEq "TenantAuthorizedAll only checks missing perm" (← checkerCalls.get) 1

  -- 12. Route combinators
  let wrappedAuth := AppFrame.UserService.Permissions.requireAuthRoute (S := PermTestState) publicHealth.route
  assertEq "requireAuthRoute 401" (← wrappedAuth.handler state { method := "GET", path := "/public-health" }).status 401
  assertEq "requireAuthRoute 200" (← wrappedAuth.handler state { method := "GET", path := "/public-health", headers := #[("x-user", "bob")] }).status 200

  let wrappedPerm := AppFrame.UserService.Permissions.requirePermRoute (S := PermTestState) pPatch publicHealth.route
  assertEq "requirePermRoute 403" (← wrappedPerm.handler state { method := "GET", path := "/public-health", headers := #[("x-user", "bob")] }).status 403
  assertEq "requirePermRoute 200" (← wrappedPerm.handler state { method := "GET", path := "/public-health", headers := #[("x-user", "alice")] }).status 200

  let wrappedPerms := AppFrame.UserService.Permissions.requirePermsRoute (S := PermTestState) [pPatch, pQuery] publicHealth.route
  assertEq "requirePermsRoute 403" (← wrappedPerms.handler state { method := "GET", path := "/public-health", headers := #[("x-user", "admin")] }).status 403
  assertEq "requirePermsRoute 200" (← wrappedPerms.handler state { method := "GET", path := "/public-health", headers := #[("x-user", "alice")] }).status 200

  -- 13. End-to-end PostgreSQL test with PgtestServer + AppFrame.UserService.Permissions.membershipTenantChecker
  let url ← AppFrame.Runner.PgtestServer.start
  AppFrame.Runner.SQLx.withPool url fun pool => do
    let _ ← pool.execute
      "CREATE TABLE \"memberships\" (
        \"userId\" uuid NOT NULL,
        \"tenantId\" uuid NOT NULL,
        \"permissions\" jsonb NOT NULL DEFAULT '[]'::jsonb,
        PRIMARY KEY (\"userId\", \"tenantId\")
      )"
    let _ ← pool.execute
      "INSERT INTO \"memberships\" (\"userId\", \"tenantId\", \"permissions\") VALUES ($1, $2, $3)"
      #[.uuid bob.userId.value.value, .uuid t1.value.value, .jsonb (Lean.toJson #[pPatch])]

    let dbState : DbPermTestState := {
      auth := AppFrame.UserService.Permissions.devHeaderAuthenticator lookupUser
      checker := AppFrame.UserService.Permissions.membershipTenantChecker pool
      pool
    }
    let dbRoute : AppFrame.Runner.HTTPServer.Route DbPermTestState := patchDbInvoices.route
    let dbOk ← dbRoute.handler dbState {
      method := "PATCH", path := "/db-invoices",
      headers := #[("x-user", "bob")],
      body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"db-ok\"}]"
    }
    assertEq "DB membership 200" dbOk.status 200

    let dbDeniedTenant ← dbRoute.handler dbState {
      method := "PATCH", path := "/db-invoices",
      headers := #[("x-user", "bob")],
      body := s!"[\{\"tenantId\":\"{t2.value.value}\",\"note\":\"db-denied\"}]"
    }
    assertEq "DB membership 403 other tenant" dbDeniedTenant.status 403

    let dbDeniedUnknownUser ← dbRoute.handler dbState {
      method := "PATCH", path := "/db-invoices",
      headers := #[("x-user", "unknown")],
      body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"db-unauth\"}]"
    }
    assertEq "DB membership 401 unknown user" dbDeniedUnknownUser.status 401

    -- 14. @[global_permission ...] and @[tenant_permission ...] attribute decorators
    let attrGlobalExt : AppFrame.Runner.HTTPServer.RouteExt PermTestState Unit := attrGlobal.routeExt
    assertEq "attrGlobal beforeValidation count" attrGlobalExt.beforeValidation.size 1
    assertEq "attrGlobal afterValidation count" attrGlobalExt.afterValidation.size 0
    let attrGlobalRoute : AppFrame.Runner.HTTPServer.Route PermTestState := attrGlobal.route
    assertEq "attr global 401" (← attrGlobalRoute.handler state { method := "GET", path := "/attr-global" }).status 401
    assertEq "attr global 403" (← attrGlobalRoute.handler state { method := "GET", path := "/attr-global", headers := #[("x-user", "bob")] }).status 403
    assertEq "attr global 200" (← attrGlobalRoute.handler state { method := "GET", path := "/attr-global", headers := #[("x-user", "alice")] }).status 200

    let attrGlobalQuotedRoute : AppFrame.Runner.HTTPServer.Route PermTestState := attrGlobalQuoted.route
    assertEq "attr global quoted 200" (← attrGlobalQuotedRoute.handler state { method := "GET", path := "/attr-global-quoted", headers := #[("x-user", "bob")] }).status 200
    assertEq "attr global quoted 403" (← attrGlobalQuotedRoute.handler state { method := "GET", path := "/attr-global-quoted", headers := #[("x-user", "admin")] }).status 403

    let attrTenantExt : AppFrame.Runner.HTTPServer.RouteExt PermTestState (Array InvoicePatchInput × String) := attrTenant.routeExt
    assertEq "attrTenant beforeValidation count" attrTenantExt.beforeValidation.size 1
    assertEq "attrTenant afterValidation count" attrTenantExt.afterValidation.size 1
    let attrTenantRoute : AppFrame.Runner.HTTPServer.Route PermTestState := attrTenant.route
    assertEq "attr tenant 401 before body" (← attrTenantRoute.handler state { method := "PATCH", path := "/attr-tenant", body := "{bad" }).status 401
    assertEq "attr tenant 400 bad json" (← attrTenantRoute.handler state { method := "PATCH", path := "/attr-tenant", headers := #[("x-user", "bob")], body := "{bad" }).status 400
    assertEq "attr tenant 422 validation" (← attrTenantRoute.handler state { method := "PATCH", path := "/attr-tenant", headers := #[("x-user", "bob")], body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"  \"}]" }).status 422

    checkerCalls.set 0
    assertEq "attr tenant global 200" (← attrTenantRoute.handler state { method := "PATCH", path := "/attr-tenant", headers := #[("x-user", "admin")], body := mixedBody }).status 200
    assertEq "attr tenant global skips checker" (← checkerCalls.get) 0

    checkerCalls.set 0
    assertEq "attr tenant scoped 200" (← attrTenantRoute.handler state { method := "PATCH", path := "/attr-tenant", headers := #[("x-user", "bob")], body := t1Body }).status 200
    assertEq "attr tenant deduplicates" (← checkerCalls.get) 1
    assertEq "attr tenant mixed 403" (← attrTenantRoute.handler state { method := "PATCH", path := "/attr-tenant", headers := #[("x-user", "bob")], body := mixedBody }).status 403
    assertEq "attr tenant empty 403" (← attrTenantRoute.handler state { method := "PATCH", path := "/attr-tenant", headers := #[("x-user", "bob")], body := "[]" }).status 403

    -- End-to-end DB check with @[tenant_permission ...]
    let attrDbRoute : AppFrame.Runner.HTTPServer.Route DbPermTestState := attrTenantQuoted.route
    assertEq "attr DB 200" (← attrDbRoute.handler dbState { method := "PATCH", path := "/attr-tenant", headers := #[("x-user", "bob")], body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"ok\"}]" }).status 200
    assertEq "attr DB 403" (← attrDbRoute.handler dbState { method := "PATCH", path := "/attr-tenant", headers := #[("x-user", "bob")], body := s!"[\{\"tenantId\":\"{t2.value.value}\",\"note\":\"no\"}]" }).status 403

  IO.println "Permissions tests passed."
