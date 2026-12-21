module

import AppFrame.UserService
import AppFrame.Postgres
import AppFrame.SDK.Zod
public import AppFrameTests.Harness

namespace AppFrameTests.UserService.Models

open AppFrameTests.Harness

@[test "Core models and relations."]
public def testCoreModelsAndRelations : IO Unit := do
  let tenantId : AppFrame.UserService.TenantId := ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  let tenant : AppFrame.UserService.Tenant := { id := tenantId, name := "Acme Corp" }
  assertTrue "Tenant" (tenant.name == "Acme Corp" && tenant == { id := tenantId, name := "Acme Corp" })
  let userId : AppFrame.UserService.UserId := ⟨⟨"01950000-0000-7000-8000-000000000010"⟩⟩
  let user : AppFrame.UserService.User := {
    id := userId
    userName := "alice"
    email := some ⟨"alice@example.com"⟩
    displayName := some "Alice"
  }
  let role : AppFrame.UserService.Role := {
    id := ⟨⟨"01950000-0000-7000-8000-000000000011"⟩⟩
    name := "Admin"
  }
  let membership : AppFrame.UserService.Membership := {
    userId := userId
    tenantId := tenantId
    permissions := [AppFrame.UserService.Permission.of "invoice" "patch", AppFrame.UserService.Permission.of "invoice" "query"]
  }
  assertTrue "Permission transparent JSON"
    ((AppFrame.UserService.Permission.of "invoice" "patch" |> Lean.toJson) == Lean.Json.str "invoice:patch")
  assertTrue "User/Role/Membership"
    (user.userName == "alice" && role.name == "Admin" && membership.permissions.length == 2)

  let userWithMemberships : AppFrame.Relations.WithIncludes AppFrame.UserService.User [⟨AppFrame.UserService.User.membershipsRel⟩] := {
    entity := user
    included := [membership]
  }
  let membershipWithRefs : AppFrame.Relations.WithIncludes AppFrame.UserService.Membership
      [⟨AppFrame.UserService.Membership.userRel⟩, ⟨AppFrame.UserService.Membership.tenantRel⟩] := {
    entity := membership
    included := (user, tenant)
  }
  assertTrue "UserService relations"
    (userWithMemberships.included.length == 1 && membershipWithRefs.included.2.name == "Acme Corp")
  assertTrue "UserService transparent Id JSON"
    (Lean.toJson tenantId == Lean.Json.str "01950000-0000-7000-8000-000000000001")

  assertJsonRoundtrip "AppFrame.UserService.Tenant" tenant
  assertJsonRoundtrip "AppFrame.UserService.User" user
  assertJsonRoundtrip "AppFrame.UserService.Role" role
  assertJsonRoundtrip "AppFrame.UserService.Membership" membership

  let tenantSchema := AppFrame.Sql.Table.schema (b := .postgres) AppFrame.UserService.Tenant
  assertTrue "Tenant Table"
    (tenantSchema.name == "tenants" && tenantSchema.primaryKey == ["id"] && tenantSchema.writeGuards.isEmpty)
  let membershipSchema := AppFrame.Sql.Table.schema (b := .postgres) AppFrame.UserService.Membership
  assertTrue "Membership Table"
    (membershipSchema.name == "memberships" && membershipSchema.primaryKey == ["userId", "tenantId"] && membershipSchema.foreignKeys.length == 2)
  let permCol? := membershipSchema.columns.find? (·.name == "permissions")
  assertTrue "Membership permissions column is text[]"
    (permCol?.map (fun c => (c.storage.toOption.map (·.ddlType), c.nullable, c.implicitEmptyCollectionDefault)) == some (some "text[]", false, true))

@[test "UserSession model and its validation."]
public def testUserSession : IO Unit := do
  let userId : AppFrame.UserService.UserId := ⟨⟨"01950000-0000-7000-8000-000000000010"⟩⟩
  let user : AppFrame.UserService.User := {
    id := userId
    userName := "alice"
    email := some ⟨"alice@example.com"⟩
    displayName := some "Alice"
  }
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let expires := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 3600
  let sessionId : AppFrame.UserService.UserSessionId := ⟨⟨"01950000-0000-7000-8000-000000000020"⟩⟩
  let sessionToken : AppFrame.UserService.SessionToken := ⟨"sha256-session-token-hash"⟩
  assertTrue "SessionToken transparent JSON"
    (Lean.toJson sessionToken == Lean.Json.str "sha256-session-token-hash")
  let session : AppFrame.UserService.UserSession := {
    id := sessionId
    userId := userId
    tokenHash := sessionToken
    expiresAt := expires
    createdAt := ⟨ts⟩
    updatedAt := ⟨ts⟩
  }
  assertJsonRoundtrip "AppFrame.UserService.UserSession" session
  let userWithSessions : AppFrame.Relations.WithIncludes AppFrame.UserService.User [⟨AppFrame.UserService.User.sessionsRel⟩] := {
    entity := user
    included := [session]
  }
  let sessionWithUser : AppFrame.Relations.WithIncludes AppFrame.UserService.UserSession
      [⟨AppFrame.UserService.UserSession.userRel⟩] := {
    entity := session
    included := user
  }
  assertTrue "UserSession relations"
    (userWithSessions.included.length == 1 && sessionWithUser.included.userName == "alice")
  let sessionSchema := AppFrame.Sql.Table.schema (b := .postgres) AppFrame.UserService.UserSession
  assertTrue "UserSession Table"
    (sessionSchema.name == "user_sessions" &&
     sessionSchema.primaryKey == ["id"] &&
     sessionSchema.writeGuards == ["userId"] &&
     sessionSchema.foreignKeys.length == 1)

@[test "Zod and validation."]
public def testZodAndValidation : IO Unit := do
  let userId : AppFrame.UserService.UserId := ⟨⟨"01950000-0000-7000-8000-000000000010"⟩⟩
  let sessionToken : AppFrame.UserService.SessionToken := { value := "sha256-session-token-hash" }
  assertEq "TenantId Zod" (AppFrame.SDK.Zod.toZodString AppFrame.UserService.TenantId) "z.uuidv7().brand<\"TenantId\">()"
  assertEq "UserId Zod" (AppFrame.SDK.Zod.toZodString AppFrame.UserService.UserId) "z.uuidv7().brand<\"UserId\">()"
  assertEq "Permission Zod" (AppFrame.SDK.Zod.toZodString AppFrame.UserService.Permission)
    "z.string().regex(new RegExp(\"^[^\\\\sA-Z:]+:[^\\\\sA-Z:]+$\")).brand<\"Permission\">()"
  assertEq "SessionToken Zod" (AppFrame.SDK.Zod.toZodString AppFrame.UserService.SessionToken)
    "z.string().min(1).brand<\"SessionToken\">()"
  let userRef := AppFrame.SDK.Zod.toZodRefString AppFrame.UserService.User
  assertEq "User Zod ref" userRef
    "z.object({\n  id: UserIdSchema,\n  userName: z.string(),\n  email: z.exactOptional(EmailAddressSchema),\n  displayName: z.exactOptional(z.string()),\n})"
  assertTrue "UserId valid" ((AppFrame.Validation.validate userId).isOk)
  assertTrue "UserId invalid" (!(AppFrame.Validation.validate (⟨⟨"bad-uuid"⟩⟩ : AppFrame.UserService.UserId)).isOk)
  assertTrue "SessionToken valid" ((AppFrame.Validation.validate sessionToken).isOk)
  assertTrue "SessionToken empty invalid" (!(AppFrame.Validation.validate (⟨""⟩ : AppFrame.UserService.SessionToken)).isOk)

@[test "ApiKey model and schema."]
public def testApiKeyModel : IO Unit := do
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let tenantId : AppFrame.UserService.TenantId := ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  let apiKeyId : AppFrame.UserService.ApiKeyId := ⟨⟨"01950000-0000-7000-8000-000000000030"⟩⟩
  let globalApiKey : AppFrame.UserService.ApiKey := {
    id := apiKeyId
    name := "CI deploy key"
    keyHash := "sha256-api-key-hash"
    permissions := [AppFrame.UserService.Permission.of "invoice" "query"]
    createdAt := ⟨ts⟩
    updatedAt := ⟨ts⟩
  }
  let tenantApiKey : AppFrame.UserService.ApiKey := {
    id := apiKeyId
    tenantId := some tenantId
    name := "Tenant key"
    keyHash := "sha256-tenant-key-hash"
    permissions := [AppFrame.UserService.Permission.of "invoice" "patch"]
    createdAt := ⟨ts⟩
    updatedAt := ⟨ts⟩
  }
  assertJsonRoundtrip "AppFrame.UserService.ApiKey global" globalApiKey
  assertJsonRoundtrip "AppFrame.UserService.ApiKey tenant" tenantApiKey
  let apiKeySchema := AppFrame.Sql.Table.schema (b := .postgres) AppFrame.UserService.ApiKey
  assertTrue "ApiKey Table"
    (apiKeySchema.name == "api_keys" &&
     apiKeySchema.primaryKey == ["id"] &&
     apiKeySchema.writeGuards == ["tenantId"] &&
     apiKeySchema.foreignKeys.length == 1)
  let tenantCol? := apiKeySchema.columns.find? (·.name == "tenantId")
  assertTrue "ApiKey tenantId column is nullable write guard"
    (tenantCol?.map (fun c => (c.nullable, c.isWriteGuard)) == some (true, true))
  let permCol? := apiKeySchema.columns.find? (·.name == "permissions")
  assertTrue "ApiKey permissions column is text[]"
    (permCol?.map (fun c => (c.storage.toOption.map (·.ddlType), c.nullable, c.implicitEmptyCollectionDefault)) == some (some "text[]", false, true))
  assertEq "ApiKeyId Zod" (AppFrame.SDK.Zod.toZodString AppFrame.UserService.ApiKeyId) "z.uuidv7().brand<\"ApiKeyId\">()"
  assertTrue "ApiKeyId valid" ((AppFrame.Validation.validate apiKeyId).isOk)
  assertTrue "ApiKeyId invalid" (!(AppFrame.Validation.validate (⟨⟨"bad-uuid"⟩⟩ : AppFrame.UserService.ApiKeyId)).isOk)

end AppFrameTests.UserService.Models
