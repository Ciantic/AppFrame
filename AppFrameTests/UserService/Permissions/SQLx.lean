module

import Lean.Data.Json
import AppFrame.Validation
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.SQLx
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness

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

private structure DbPermTestState where
  auth : AppFrame.UserService.Permissions.RequestAuthenticator
  checker : AppFrame.UserService.Permissions.TenantChecker
  db : AppFrame.SQLx.Db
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

@[test db "Membership tenant checker."]
public def testMembershipTenantChecker (db : AppFrame.SQLx.Db) : IO Unit := do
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

  let _ ← db.execute
    "CREATE TABLE IF NOT EXISTS \"memberships\" (
      \"userId\" uuid NOT NULL,
      \"tenantId\" uuid NOT NULL,
      \"permissions\" text[] NOT NULL DEFAULT '{}'::text[],
      PRIMARY KEY (\"userId\", \"tenantId\")
    )"
  let _ ← db.execute "DELETE FROM \"memberships\""
  let _ ← db.execute
    "INSERT INTO \"memberships\" (\"userId\", \"tenantId\", \"permissions\") VALUES ($1, $2, $3)"
    #[bobId, t1, #[pPatch]]

  let dbState : DbPermTestState := {
    auth := AppFrame.UserService.Permissions.devHeaderAuthenticator lookupUser
    checker := AppFrame.UserService.Permissions.membershipTenantChecker db
    db
  }

  let dbRoute : AppFrame.HTTP.Endpoint DbPermTestState :=
    patchDbInvoices.route |>.withMiddleware AppFrame.UserService.Permissions.authenticate |>.toEndpoint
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

  let attrDbRoute : AppFrame.HTTP.Endpoint DbPermTestState :=
    attrTenantQuoted.route |>.withMiddleware AppFrame.UserService.Permissions.authenticate |>.toEndpoint
  assertEq "attr DB 200" (← attrDbRoute.handler dbState { method := "PATCH", path := "/db-perm-attr-tenant", headers := #[("x-user", "bob")], body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"ok\"}]" }).status 200
  assertEq "attr DB 403" (← attrDbRoute.handler dbState { method := "PATCH", path := "/db-perm-attr-tenant", headers := #[("x-user", "bob")], body := s!"[\{\"tenantId\":\"{t2.value.value}\",\"note\":\"no\"}]" }).status 403

  assertEq "DB apiKey empty tenantPermissions 403"
    (← dbRoute.handler dbState { method := "PATCH", path := "/db-perm-invoices", headers := #[("x-user", "plain-key")], body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"no\"}]" }).status 403
  assertEq "DB apiKey scoped t1 200"
    (← dbRoute.handler dbState { method := "PATCH", path := "/db-perm-invoices", headers := #[("x-user", "scoped-key")], body := s!"[\{\"tenantId\":\"{t1.value.value}\",\"note\":\"ok\"}]" }).status 200
  assertEq "DB apiKey scoped t2 403"
    (← dbRoute.handler dbState { method := "PATCH", path := "/db-perm-invoices", headers := #[("x-user", "scoped-key")], body := s!"[\{\"tenantId\":\"{t2.value.value}\",\"note\":\"no\"}]" }).status 403

end AppFrameTests.UserService.Permissions.SQLx
