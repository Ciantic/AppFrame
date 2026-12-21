module

import Lean.Data.Json
import AppFrame
import AppFrame.Validation
import AppFrame.State
import AppFrame.HTTP
import AppFrame
import AppFrame.UserService
public import AppFrame.Db
public import AppFrame.Postgres
public import AppFrame.Sqlite
import AppFrame.Repository.Queryable.Db
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Patchable.Db
import AppFrame.Repository.Deleteable.Db
import AppFrame.Postgres
import AppFrame.UserService
import AppFrame.UserService.Permissions
import AppFrame.Repository.Api
import AppFrame.Repository.Insertable.Db
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.UserService.Permissions.SQLx

open AppFrameTests.Harness

private structure InvoicePatchInput where
  tenantId : AppFrame.UserService.TenantId
  note : String
  deriving Lean.FromJson, AppFrame.UserService.Permissions.OwnerTenantIds

private instance : AppFrame.Validation.Validatable InvoicePatchInput where
  validate x :=
    InvoicePatchInput.mk x.tenantId
      <$> AppFrame.Validation.field "note" (AppFrame.Validation.trimmedNonEmpty x.note)

private structure DbPermTestState (b : AppFrame.Sql.Backend) where
  auth : AppFrame.UserService.Permissions.RequestAuthenticator
  checker : AppFrame.UserService.Permissions.PermissionChecker
  db : AppFrame.Db b
  deriving AppFrame.State.FromState

private structure AuthResponse where
  userId : String
  detail : String
  deriving Lean.ToJson

@[http_route patch "/db-perm-invoices"]
private def patchDbInvoices
    (auth : AppFrame.UserService.Permissions.TenantAuthorized ⟨"invoice:patch"⟩ (Array InvoicePatchInput)) :
    AuthResponse :=
  { userId := auth.principal.subjectId, detail := s!"db:{auth.value.size}" }

@[tenant_permission "invoice:patch", http_route patch "/db-perm-attr-tenant"]
private def attrTenantQuoted (items : Array InvoicePatchInput) : AuthResponse :=
  { userId := "attr", detail := s!"quoted:{items.size}" }

private def mkTenantId (suffix : String) : AppFrame.UserService.TenantId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

private def mkUserId (suffix : String) : AppFrame.UserService.UserId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

private def mkApiKeyId (suffix : String) : AppFrame.UserService.ApiKeyId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

section
variable {b : AppFrame.Sql.Backend}
  [AppFrame.Sql.SqlColumn b AppFrame.Primitives.UuidV7]
  [AppFrame.Sql.SqlColumn b String]
  [AppFrame.Sql.SqlColumn b Int64]
  [AppFrame.Sql.SqlColumn b Bool]
  [AppFrame.Sql.SqlColumn b Std.Time.Timestamp]
  [AppFrame.Sql.SqlColumn b (List AppFrame.UserService.Permission)]

private def runMembershipTenantChecker (db : AppFrame.Db b) : IO Unit := do
  let pPatch := AppFrame.UserService.Permission.of "invoice" "patch"
  let pQuery := AppFrame.UserService.Permission.of "invoice" "query"
  let t1 := mkTenantId "0001"
  let t2 := mkTenantId "0002"
  let bobId := mkUserId "0020"
  let bob : AppFrame.UserService.Permissions.Principal := {
    subject := .user bobId (some "bob")
    permissions := #[pQuery]
  }
  let plainKey : AppFrame.UserService.Permissions.Principal := {
    subject := .apiKey (mkApiKeyId "0040") (some "plain-key")
  }
  let scopedKey : AppFrame.UserService.Permissions.Principal := {
    subject := .apiKey (mkApiKeyId "0050") (some "scoped-key")
    tenantPermissions := #[(t1, #[pPatch])]
  }
  let lookupUser : String → IO (Option AppFrame.UserService.Permissions.Principal) := fun name =>
    match name with
    | "bob" => pure (some bob)
    | "plain-key" => pure (some plainKey)
    | "scoped-key" => pure (some scopedKey)
    | _ => pure none

  AppFrameTests.DbHarness.resetTables db [
    AppFrame.Sql.Table.schema (b := b) AppFrame.UserService.Tenant,
    AppFrame.Sql.Table.schema (b := b) AppFrame.UserService.User,
    AppFrame.Sql.Table.schema (b := b) AppFrame.UserService.Membership
  ]
  let _ ← db.insert (M := AppFrame.UserService.Tenant)
    #[{ id := .present t1, name := "T1" }, { id := .present t2, name := "T2" }]
  let _ ← db.insert (M := AppFrame.UserService.User)
    #[{ id := .present bobId, userName := "bob" }]
  let _ ← db.insert (M := AppFrame.UserService.Membership)
    #[{ userId := bobId, tenantId := t1, permissions := [pPatch] }]

  let dbState : DbPermTestState b := {
    auth := AppFrame.UserService.Permissions.devHeaderAuthenticator lookupUser
    checker := AppFrame.UserService.Permissions.membershipPermissionChecker db
    db
  }

  let dbRoute : AppFrame.HTTP.Endpoint (DbPermTestState b) :=
    (patchDbInvoices.route |>.withMiddleware AppFrame.UserService.Permissions.authenticate |>.toHttpEndpoint?).get!
  let dbOk ← dbRoute.handler dbState {
    method := "PATCH", path := "/db-perm-invoices",
    headers := #[("x-user", "bob")],
    body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"db-ok\"}]"
  }
  assertEq "DB membership 200" dbOk.status 200

  let dbDeniedTenant ← dbRoute.handler dbState {
    method := "PATCH", path := "/db-perm-invoices",
    headers := #[("x-user", "bob")],
    body := s!"[\{\"tenantId\":\"{t2.value.value}\",\"note\":\"db-denied\"}]"
  }
  assertEq "DB membership 403 other tenant" dbDeniedTenant.status 403

  let dbDeniedUnknownUser ← dbRoute.handler dbState {
    method := "PATCH", path := "/db-perm-invoices",
    headers := #[("x-user", "unknown")],
    body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"db-unauth\"}]"
  }
  assertEq "DB membership 401 unknown user" dbDeniedUnknownUser.status 401

  let attrDbRoute : AppFrame.HTTP.Endpoint (DbPermTestState b) :=
    (attrTenantQuoted.route |>.withMiddleware AppFrame.UserService.Permissions.authenticate |>.toHttpEndpoint?).get!
  assertEq "attr DB 200" (← attrDbRoute.handler dbState { method := "PATCH", path := "/db-perm-attr-tenant", headers := #[("x-user", "bob")], body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"ok\"}]" }).status 200
  assertEq "attr DB 403" (← attrDbRoute.handler dbState { method := "PATCH", path := "/db-perm-attr-tenant", headers := #[("x-user", "bob")], body := s!"[\{\"tenantId\":\"{t2.value.value}\",\"note\":\"no\"}]" }).status 403

  assertEq "DB apiKey empty tenantPermissions 403"
    (← dbRoute.handler dbState { method := "PATCH", path := "/db-perm-invoices", headers := #[("x-user", "plain-key")], body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"no\"}]" }).status 403
  assertEq "DB apiKey scoped t1 200"
    (← dbRoute.handler dbState { method := "PATCH", path := "/db-perm-invoices", headers := #[("x-user", "scoped-key")], body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"ok\"}]" }).status 200
  assertEq "DB apiKey scoped t2 403"
    (← dbRoute.handler dbState { method := "PATCH", path := "/db-perm-invoices", headers := #[("x-user", "scoped-key")], body := s!"[\{\"tenantId\":\"{t2.value.value}\",\"note\":\"no\"}]" }).status 403

  let pInsert := AppFrame.UserService.Permission.of "invoice" "insert"
  let _ ← db.insert (M := AppFrame.UserService.Membership)
    #[{ userId := bobId, tenantId := t2, permissions := [pPatch, pInsert] }]
  let check := AppFrame.UserService.Permissions.checkScopedPermissions (state := dbState) (principal := bob)
  assertTrue "membership grants are matched by tenant and action"
    (← check #[.tenant t1 pPatch, .tenant t2 pPatch, .tenant t2 pInsert, .tenantUser t2 bobId pPatch])
  assertTrue "one missing action denies the batch"
    (!(← check #[.tenant t1 pInsert, .tenant t2 pInsert]))
  assertTrue "identity alone grants no permission" (!(← check #[.user bobId pPatch]))
  assertTrue "tenant membership does not cover another user's row"
    (!(← check #[.tenantUser t1 (mkUserId "0021") pPatch]))

private def runOptionalTenantApiKeyCrud (db : AppFrame.Db b) : IO Unit := do
  AppFrameTests.DbHarness.resetTables db [
    AppFrame.Sql.Table.schema (b := b) AppFrame.UserService.Tenant,
    AppFrame.Sql.Table.schema (b := b) AppFrame.UserService.ApiKey
  ]

  let t1 := mkTenantId "0001"
  let _ ← db.insert (M := AppFrame.UserService.Tenant)
    #[{ id := .present t1, name := "Acme" }]

  let kGlobalId := "01950000-0000-7000-8000-000000000101"
  let kTenantId := "01950000-0000-7000-8000-000000000102"
  let kMergeGlobalId := "01950000-0000-7000-8000-000000000103"

  let globalCaller : AppFrame.UserService.Permissions.Principal := {
    subject := .user (mkUserId "0090") (some "global-admin")
    permissions := #[
      AppFrame.UserService.Permission.of "apikey" "insert",
      AppFrame.UserService.Permission.of "apikey" "patch",
      AppFrame.UserService.Permission.of "apikey" "merge",
      AppFrame.UserService.Permission.of "apikey" "delete",
      AppFrame.UserService.Permission.of "apikey" "query"
    ]
  }
  let t1Caller : AppFrame.UserService.Permissions.Principal := {
    subject := .user (mkUserId "0091") (some "t1-admin")
    tenantPermissions := #[(t1, #[
      AppFrame.UserService.Permission.of "apikey" "insert",
      AppFrame.UserService.Permission.of "apikey" "patch",
      AppFrame.UserService.Permission.of "apikey" "merge",
      AppFrame.UserService.Permission.of "apikey" "delete",
      AppFrame.UserService.Permission.of "apikey" "query"
    ])]
  }
  let lookup : String → IO (Option AppFrame.UserService.Permissions.Principal)
    | "global" => pure (some globalCaller)
    | "t1" => pure (some t1Caller)
    | _ => pure none

  let state : DbPermTestState b := {
    auth := AppFrame.UserService.Permissions.devHeaderAuthenticator lookup
    checker := AppFrame.UserService.Permissions.membershipPermissionChecker db
    db
  }

  let withAuth {SIn : Type}
      (r : AppFrame.Api.Route
        (AppFrame.State.WithCtx AppFrame.UserService.Permissions.Principal (DbPermTestState b)) SIn) :=
    (r |>.withMiddleware AppFrame.UserService.Permissions.authenticate |>.toHttpEndpoint?).get!

  let unwrapRoute {SIn : Type}
      (r : Except AppFrame.Sql.PlanError (AppFrame.Api.Route
        (AppFrame.State.WithCtx AppFrame.UserService.Permissions.Principal (DbPermTestState b)) SIn)) :
      IO (AppFrame.HTTP.Endpoint (DbPermTestState b)) := do
    match r with
    | .ok route => pure (withAuth route)
    | .error err => throw <| IO.userError s!"route build failed: {err}"

  let insEp ← unwrapRoute (AppFrame.Repository.Api.insertRoute AppFrame.UserService.ApiKey "/api/api-keys" (database := .single db.target))
  let patEp ← unwrapRoute (AppFrame.Repository.Api.patchRoute AppFrame.UserService.ApiKey "/api/api-keys" (database := .single db.target))
  let mrgEp ← unwrapRoute (AppFrame.Repository.Api.mergeRoute AppFrame.UserService.ApiKey "/api/api-keys" (database := .single db.target))
  let delEp ← unwrapRoute (AppFrame.Repository.Api.deleteRoute AppFrame.UserService.ApiKey "/api/api-keys" (database := .single db.target))
  let qryEp ← unwrapRoute (AppFrame.Repository.Api.queryRoute AppFrame.UserService.ApiKey "/api/api-keys" (database := .single db.target))

  let globalKeyBody := s!"[\{\"id\":\"{kGlobalId}\",\"name\":\"global-k\",\"keyHash\":\"h1\"}]"
  let tenantKeyBody := s!"[\{\"id\":\"{kTenantId}\",\"tenantId\":\"{t1.value.value}\",\"name\":\"tenant-k\",\"keyHash\":\"h2\"}]"
  let globalPatchBody := s!"[\{\"id\":\"{kGlobalId}\",\"name\":\"global-k-v2\"}]"
  let tenantPatchBody := s!"[\{\"id\":\"{kTenantId}\",\"tenantId\":\"{t1.value.value}\",\"name\":\"tenant-k-v2\"}]"
  let globalMergeBody := s!"[\{\"id\":\"{kMergeGlobalId}\",\"name\":\"global-m\",\"keyHash\":\"h3\"}]"
  let globalMergeUpdateBody := s!"[\{\"id\":\"{kMergeGlobalId}\",\"name\":\"global-m-v2\",\"keyHash\":\"h3\"}]"
  let tenantMergeBody := s!"[\{\"id\":\"{kTenantId}\",\"tenantId\":\"{t1.value.value}\",\"name\":\"tenant-k-v3\",\"keyHash\":\"h2\"}]"
  let globalDeleteBody := s!"[\{\"id\":\"{kGlobalId}\"}]"
  let tenantDeleteBody := s!"[\{\"id\":\"{kTenantId}\",\"tenantId\":\"{t1.value.value}\"}]"

  -- Tenant-only caller is denied global key operations (403)
  assertEq "t1 insert global 403" (← insEp.handler state { method := "POST", path := "/api/api-keys", headers := #[("x-user", "t1")], body := globalKeyBody }).status 403
  assertEq "t1 patch global 403" (← patEp.handler state { method := "PATCH", path := "/api/api-keys", headers := #[("x-user", "t1")], body := globalPatchBody }).status 403
  assertEq "t1 merge global 403" (← mrgEp.handler state { method := "PUT", path := "/api/api-keys", headers := #[("x-user", "t1")], body := globalMergeBody }).status 403
  assertEq "t1 delete global 403" (← delEp.handler state { method := "DELETE", path := "/api/api-keys", headers := #[("x-user", "t1")], body := globalDeleteBody }).status 403
  assertEq "t1 unfiltered query 403" (← qryEp.handler state { method := "GET", path := "/api/api-keys", headers := #[("x-user", "t1")] }).status 403

  -- Global caller succeeds on global keys (IS NULL / IS NOT DISTINCT FROM)
  assertEq "global insert 201" (← insEp.handler state { method := "POST", path := "/api/api-keys", headers := #[("x-user", "global")], body := globalKeyBody }).status 201
  assertEq "global patch IS NULL 200" (← patEp.handler state { method := "PATCH", path := "/api/api-keys", headers := #[("x-user", "global")], body := globalPatchBody }).status 200
  assertEq "global merge insert 200" (← mrgEp.handler state { method := "PUT", path := "/api/api-keys", headers := #[("x-user", "global")], body := globalMergeBody }).status 200
  assertEq "global merge update IS NOT DISTINCT FROM 200" (← mrgEp.handler state { method := "PUT", path := "/api/api-keys", headers := #[("x-user", "global")], body := globalMergeUpdateBody }).status 200
  assertEq "global query 200" (← qryEp.handler state { method := "GET", path := "/api/api-keys", headers := #[("x-user", "global")] }).status 200

  -- Tenant caller cannot target a global key by supplying tenantId := t1 (404 not found)
  let spoofPatch := s!"[\{\"id\":\"{kGlobalId}\",\"tenantId\":\"{t1.value.value}\",\"name\":\"hijack\"}]"
  let spoofMerge := s!"[\{\"id\":\"{kGlobalId}\",\"tenantId\":\"{t1.value.value}\",\"name\":\"hijack\",\"keyHash\":\"h1\"}]"
  let spoofDelete := s!"[\{\"id\":\"{kGlobalId}\",\"tenantId\":\"{t1.value.value}\"}]"
  assertEq "t1 spoof patch global key 404" (← patEp.handler state { method := "PATCH", path := "/api/api-keys", headers := #[("x-user", "t1")], body := spoofPatch }).status 404
  assertEq "t1 spoof merge global key 404" (← mrgEp.handler state { method := "PUT", path := "/api/api-keys", headers := #[("x-user", "t1")], body := spoofMerge }).status 404
  assertEq "t1 spoof delete global key 404" (← delEp.handler state { method := "DELETE", path := "/api/api-keys", headers := #[("x-user", "t1")], body := spoofDelete }).status 404

  assertEq "global delete IS NULL 200" (← delEp.handler state { method := "DELETE", path := "/api/api-keys", headers := #[("x-user", "global")], body := globalDeleteBody }).status 200

  -- Explicit "tenantId": null works across insert, patch, merge, and delete
  let kNullId := "01950000-0000-7000-8000-000000000105"
  let nullInsert := s!"[\{\"id\":\"{kNullId}\",\"tenantId\":null,\"name\":\"null-k\",\"keyHash\":\"h5\"}]"
  let nullPatch := s!"[\{\"id\":\"{kNullId}\",\"tenantId\":null,\"name\":\"null-k-v2\"}]"
  let nullMerge := s!"[\{\"id\":\"{kNullId}\",\"tenantId\":null,\"name\":\"null-k-v3\",\"keyHash\":\"h5\"}]"
  let nullDelete := s!"[\{\"id\":\"{kNullId}\",\"tenantId\":null}]"
  assertEq "global insert explicit null 201" (← insEp.handler state { method := "POST", path := "/api/api-keys", headers := #[("x-user", "global")], body := nullInsert }).status 201
  assertEq "global patch explicit null 200" (← patEp.handler state { method := "PATCH", path := "/api/api-keys", headers := #[("x-user", "global")], body := nullPatch }).status 200
  assertEq "global merge explicit null 200" (← mrgEp.handler state { method := "PUT", path := "/api/api-keys", headers := #[("x-user", "global")], body := nullMerge }).status 200
  assertEq "global delete explicit null 200" (← delEp.handler state { method := "DELETE", path := "/api/api-keys", headers := #[("x-user", "global")], body := nullDelete }).status 200

  -- Tenant caller succeeds on t1-scoped keys
  assertEq "t1 insert 201" (← insEp.handler state { method := "POST", path := "/api/api-keys", headers := #[("x-user", "t1")], body := tenantKeyBody }).status 201
  assertEq "t1 patch 200" (← patEp.handler state { method := "PATCH", path := "/api/api-keys", headers := #[("x-user", "t1")], body := tenantPatchBody }).status 200
  assertEq "t1 merge 200" (← mrgEp.handler state { method := "PUT", path := "/api/api-keys", headers := #[("x-user", "t1")], body := tenantMergeBody }).status 200
  assertEq "t1 filtered query 200" (← qryEp.handler state { method := "GET", path := "/api/api-keys", headers := #[("x-user", "t1")], query := s!"q=\{\"filters\":\{\"tenantId\":\"{t1.value.value}\"}}" }).status 200

  -- Global caller cannot overwrite a tenant-scoped key with tenantId := null (404 not found)
  let spoofGlobalMerge := s!"[\{\"id\":\"{kTenantId}\",\"tenantId\":null,\"name\":\"hijack\",\"keyHash\":\"h2\"}]"
  assertEq "global spoof merge tenant key 404" (← mrgEp.handler state { method := "PUT", path := "/api/api-keys", headers := #[("x-user", "global")], body := spoofGlobalMerge }).status 404

  -- Mixed batch (one t1 item + one global item) is rejected with 403 for tenant-only caller
  let mixedInsert := s!"[\{\"id\":\"{kGlobalId}\",\"name\":\"g\",\"keyHash\":\"h1\"},\{\"id\":\"01950000-0000-7000-8000-000000000104\",\"tenantId\":\"{t1.value.value}\",\"name\":\"t\",\"keyHash\":\"h2\"}]"
  let mixedPatch := s!"[\{\"id\":\"{kMergeGlobalId}\",\"name\":\"g-batch\"},\{\"id\":\"{kTenantId}\",\"tenantId\":\"{t1.value.value}\",\"name\":\"t-batch\"}]"
  let mixedMerge := s!"[\{\"id\":\"{kMergeGlobalId}\",\"name\":\"g-batch\",\"keyHash\":\"h3\"},\{\"id\":\"{kTenantId}\",\"tenantId\":\"{t1.value.value}\",\"name\":\"t-batch\",\"keyHash\":\"h2\"}]"
  let mixedDelete := s!"[\{\"id\":\"{kMergeGlobalId}\"},\{\"id\":\"{kTenantId}\",\"tenantId\":\"{t1.value.value}\"}]"
  assertEq "t1 mixed insert 403" (← insEp.handler state { method := "POST", path := "/api/api-keys", headers := #[("x-user", "t1")], body := mixedInsert }).status 403
  assertEq "t1 mixed patch 403" (← patEp.handler state { method := "PATCH", path := "/api/api-keys", headers := #[("x-user", "t1")], body := mixedPatch }).status 403
  assertEq "t1 mixed merge 403" (← mrgEp.handler state { method := "PUT", path := "/api/api-keys", headers := #[("x-user", "t1")], body := mixedMerge }).status 403
  assertEq "t1 mixed delete 403" (← delEp.handler state { method := "DELETE", path := "/api/api-keys", headers := #[("x-user", "t1")], body := mixedDelete }).status 403

  -- Global caller succeeds on multi-row mixed batches (unnest + IS NOT DISTINCT FROM)
  assertEq "global mixed patch 200" (← patEp.handler state { method := "PATCH", path := "/api/api-keys", headers := #[("x-user", "global")], body := mixedPatch }).status 200
  assertEq "global mixed delete 200" (← delEp.handler state { method := "DELETE", path := "/api/api-keys", headers := #[("x-user", "global")], body := mixedDelete }).status 200

  -- Tenant caller can still delete its own scoped key
  assertEq "t1 re-insert 201" (← insEp.handler state { method := "POST", path := "/api/api-keys", headers := #[("x-user", "t1")], body := tenantKeyBody }).status 201
  assertEq "t1 delete 200" (← delEp.handler state { method := "DELETE", path := "/api/api-keys", headers := #[("x-user", "t1")], body := tenantDeleteBody }).status 200

  -- Verify ApiKey.Delete schema renders optional tenantId as nullable (not double exactOptional)
  let delSchema := AppFrame.Schema.Schema.schema AppFrame.UserService.ApiKey.Delete
  match delSchema with
  | .named _ (.object fields _) _ =>
    let tenantField? := fields.find? (fun (n, _, _) => n == "tenantId")
    match tenantField? with
    | some (_, .nullable _, true) => pure ()
    | other => throw <| IO.userError s!"expected optional nullable tenantId in ApiKey.Delete schema, got {reprStr other}"
  | other => throw <| IO.userError s!"expected named object schema for ApiKey.Delete, got {reprStr other}"

section HybridOverride
open AppFrame
open AppFrame.Sql
open AppFrame.Repository
open AppFrame.Repository.Queryable

private structure HybridOverrideItem where
  id : AppFrame.Primitives.UuidV7
  label : String
  deriving DbTable, DbKeys, DbQueryable, BEq, Repr

private instance : AppFrame.Repository.QueryAuthorizer
    (AppFrame.State.WithCtx AppFrame.UserService.Permissions.Principal (DbPermTestState .postgres))
    HybridOverrideItem where
  authorize _ ctx := return .ok ctx.query

@[test "Custom QueryAuthorizer overrides UserService low-priority default."]
public def testHybridOverride : IO Unit := do
  let route : AppFrame.Api.Route
      (AppFrame.State.WithCtx AppFrame.UserService.Permissions.Principal (DbPermTestState .postgres)) _ ←
    match AppFrame.Repository.Api.queryRoute HybridOverrideItem "/api/hybrid-items" (database := .single .postgres) with
    | .ok r => pure r
    | .error err => throw <| IO.userError s!"route build failed: {err}"
  -- Custom instance leaves `permissions` empty (instead of UserService's `hybridoverrideitem:query`)
  assertEq "custom override clears default permissions" route.metadata.permissions []

end HybridOverride

@[test db postgres "Membership tenant checker."]
public def testMembershipTenantCheckerPg (db : AppFrame.Db .postgres) : IO Unit := runMembershipTenantChecker db

@[test db sqlite "Membership tenant checker."]
public def testMembershipTenantCheckerSq (db : AppFrame.Db .sqlite) : IO Unit := runMembershipTenantChecker db

@[test db postgres "Optional tenant ApiKey CRUD permissions and SQL."]
public def testOptionalTenantApiKeyCrudPg (db : AppFrame.Db .postgres) : IO Unit := runOptionalTenantApiKeyCrud db

@[test db sqlite "Optional tenant ApiKey CRUD permissions and SQL."]
public def testOptionalTenantApiKeyCrudSq (db : AppFrame.Db .sqlite) : IO Unit := runOptionalTenantApiKeyCrud db

end

end AppFrameTests.UserService.Permissions.SQLx
