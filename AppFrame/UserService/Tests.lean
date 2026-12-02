module

import AppFrame.UserService

private def assertJsonRoundtrip [Lean.ToJson α] [Lean.FromJson α] [BEq α]
    (label : String) (x : α) : IO Unit := do
  match x |> Lean.toJson |> Lean.fromJson? with
  | .ok y =>
    if y != x then
      throw <| IO.userError s!"FAIL [{label}]: JSON roundtrip mismatch"
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: JSON decode error: {err}"

public def main : IO Unit := do
  let tenantId : AppFrame.UserService.TenantId := { value := { value := "01950000-0000-7000-8000-000000000001" } }
  let tenant : AppFrame.UserService.Tenant := { id := tenantId, name := "Acme Corp" }
  if tenant.name != "Acme Corp" || tenant != { id := tenantId, name := "Acme Corp" } then
    throw <| IO.userError "FAIL [AppFrame.UserService.Tenant]"
  let userId : AppFrame.UserService.UserId := { value := { value := "01950000-0000-7000-8000-000000000010" } }
  let user : AppFrame.UserService.User := {
    id := userId
    userName := "alice"
    email := some { value := "alice@example.com" }
    displayName := some "Alice"
  }
  let role : AppFrame.UserService.Role := {
    id := { value := { value := "01950000-0000-7000-8000-000000000011" } }
    name := "Admin"
  }
  let membership : AppFrame.UserService.Membership := {
    userId := userId
    tenantId := tenantId
    permissions := [AppFrame.UserService.Permission.of "invoice" "patch", AppFrame.UserService.Permission.of "invoice" "query"]
  }
  if (AppFrame.UserService.Permission.of "invoice" "patch" |> Lean.toJson)
      != Lean.Json.str "invoice:patch" then
    throw <| IO.userError "FAIL [AppFrame.UserService.Permission transparent JSON]"
  if user.userName != "alice" || role.name != "Admin" || membership.permissions.length != 2 then
    throw <| IO.userError "FAIL [UserService User/Role/Membership]"
  let userWithMemberships : AppFrame.Relations.WithIncludes AppFrame.UserService.User [⟨AppFrame.UserService.User.membershipsRel⟩] := {
    entity := user
    included := [membership]
  }
  let membershipWithRefs : AppFrame.Relations.WithIncludes AppFrame.UserService.Membership
      [⟨AppFrame.UserService.Membership.userRel⟩, ⟨AppFrame.UserService.Membership.tenantRel⟩] := {
    entity := membership
    included := (user, tenant)
  }
  if userWithMemberships.included.length != 1 || membershipWithRefs.included.2.name != "Acme Corp" then
    throw <| IO.userError "FAIL [UserService relations]"
  if Lean.toJson tenantId != Lean.Json.str "01950000-0000-7000-8000-000000000001" then
    throw <| IO.userError "FAIL [UserService transparent Id JSON]"
  assertJsonRoundtrip "AppFrame.UserService.Tenant" tenant
  assertJsonRoundtrip "AppFrame.UserService.User" user
  assertJsonRoundtrip "AppFrame.UserService.Role" role
  assertJsonRoundtrip "AppFrame.UserService.Membership" membership
  let tenantSchema := AppFrame.Postgres.Table.schema AppFrame.UserService.Tenant
  if tenantSchema.name != "tenants" || tenantSchema.primaryKey != ["id"] ||
     tenantSchema.ownerTenantColumn != none then
    throw <| IO.userError "FAIL [AppFrame.UserService.Tenant AppFrame.Postgres.Table]"
  let membershipSchema := AppFrame.Postgres.Table.schema AppFrame.UserService.Membership
  if membershipSchema.name != "memberships" ||
     membershipSchema.primaryKey != ["userId", "tenantId"] ||
     membershipSchema.foreignKeys.length != 2 then
    throw <| IO.userError "FAIL [AppFrame.UserService.Membership AppFrame.Postgres.Table]"
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let expires := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 3600
  let sessionId : AppFrame.UserService.UserSessionId := { value := { value := "01950000-0000-7000-8000-000000000020" } }
  let sessionToken : AppFrame.UserService.SessionToken := { value := "sha256-session-token-hash" }
  if Lean.toJson sessionToken != Lean.Json.str "sha256-session-token-hash" then
    throw <| IO.userError "FAIL [AppFrame.UserService.SessionToken transparent JSON]"
  let session : AppFrame.UserService.UserSession := {
    id := sessionId
    userId := userId
    tokenHash := sessionToken
    expiresAt := expires
    createdAt := { value := ts }
    updatedAt := { value := ts }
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
  if userWithSessions.included.length != 1 || sessionWithUser.included.userName != "alice" then
    throw <| IO.userError "FAIL [AppFrame.UserService.UserSession relations]"
  let sessionSchema := AppFrame.Postgres.Table.schema AppFrame.UserService.UserSession
  if sessionSchema.name != "user_sessions" ||
     sessionSchema.primaryKey != ["id"] ||
     sessionSchema.ownerTenantColumn != none ||
     sessionSchema.foreignKeys.length != 1 then
    throw <| IO.userError "FAIL [AppFrame.UserService.UserSession AppFrame.Postgres.Table]"
  if AppFrame.Zod.toZodString AppFrame.UserService.TenantId != "z.uuid().brand<\"TenantId\">()" ||
     AppFrame.Zod.toZodString AppFrame.UserService.UserId != "z.uuid().brand<\"UserId\">()" ||
     AppFrame.Zod.toZodString AppFrame.UserService.Permission != "z.string().regex(new RegExp(\"^[^\\\\sA-Z:]+:[^\\\\sA-Z:]+$\")).brand<\"Permission\">()" ||
     AppFrame.Zod.toZodString AppFrame.UserService.SessionToken != "z.string().min(1).brand<\"SessionToken\">()" then
    throw <| IO.userError "FAIL [AppFrame.UserService ZodSchema primitives]"
  let userRef := AppFrame.Zod.toZodRefString AppFrame.UserService.User
  if userRef != "z.object({\n  id: UserIdSchema,\n  userName: z.string(),\n  email: z.exactOptional(EmailAddressSchema),\n  displayName: z.exactOptional(z.string()),\n})" then
    throw <| IO.userError s!"FAIL [AppFrame.UserService.User ZodSchema]:\n{userRef}"
  if !(AppFrame.Validation.validate userId).isOk ||
     (AppFrame.Validation.validate ({ value := { value := "bad-uuid" } } : AppFrame.UserService.UserId)).isOk ||
     !(AppFrame.Validation.validate sessionToken).isOk ||
     (AppFrame.Validation.validate ({ value := "" } : AppFrame.UserService.SessionToken)).isOk then
    throw <| IO.userError "FAIL [AppFrame.UserService Validatable primitives]"
  IO.println "UserService tests passed."
