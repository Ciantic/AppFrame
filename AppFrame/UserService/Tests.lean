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
  let tenantId : UserService.TenantId := { value := { value := "01950000-0000-7000-8000-000000000001" } }
  let tenant : UserService.Tenant := { id := tenantId, name := "Acme Corp" }
  if tenant.name != "Acme Corp" || tenant != { id := tenantId, name := "Acme Corp" } then
    throw <| IO.userError "FAIL [UserService.Tenant]"
  let userId : UserService.UserId := { value := { value := "01950000-0000-7000-8000-000000000010" } }
  let user : UserService.User := {
    id := userId
    userName := "alice"
    email := some { value := "alice@example.com" }
    displayName := some "Alice"
  }
  let role : UserService.Role := {
    id := { value := { value := "01950000-0000-7000-8000-000000000011" } }
    name := "Admin"
  }
  let membership : UserService.Membership := {
    userId := userId
    tenantId := tenantId
    permissions := [UserService.Permission.of "invoice" "patch", UserService.Permission.of "invoice" "query"]
  }
  if (UserService.Permission.of "invoice" "patch" |> Lean.toJson)
      != Lean.Json.str "invoice:patch" then
    throw <| IO.userError "FAIL [UserService.Permission transparent JSON]"
  if user.userName != "alice" || role.name != "Admin" || membership.permissions.length != 2 then
    throw <| IO.userError "FAIL [UserService User/Role/Membership]"
  let userWithMemberships : Common.WithIncludes UserService.User [⟨UserService.User.membershipsRel⟩] := {
    entity := user
    included := [membership]
  }
  let membershipWithRefs : Common.WithIncludes UserService.Membership
      [⟨UserService.Membership.userRel⟩, ⟨UserService.Membership.tenantRel⟩] := {
    entity := membership
    included := (user, tenant)
  }
  if userWithMemberships.included.length != 1 || membershipWithRefs.included.2.name != "Acme Corp" then
    throw <| IO.userError "FAIL [UserService relations]"
  if Lean.toJson tenantId != Lean.Json.str "01950000-0000-7000-8000-000000000001" then
    throw <| IO.userError "FAIL [UserService transparent Id JSON]"
  assertJsonRoundtrip "UserService.Tenant" tenant
  assertJsonRoundtrip "UserService.User" user
  assertJsonRoundtrip "UserService.Role" role
  assertJsonRoundtrip "UserService.Membership" membership
  let tenantSchema := Postgres.Table.schema UserService.Tenant
  if tenantSchema.name != "tenants" || tenantSchema.primaryKey != ["id"] ||
     tenantSchema.ownerTenantColumn != none then
    throw <| IO.userError "FAIL [UserService.Tenant Postgres.Table]"
  let membershipSchema := Postgres.Table.schema UserService.Membership
  if membershipSchema.name != "memberships" ||
     membershipSchema.primaryKey != ["userId", "tenantId"] ||
     membershipSchema.foreignKeys.length != 2 then
    throw <| IO.userError "FAIL [UserService.Membership Postgres.Table]"
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let expires := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 3600
  let sessionId : UserService.UserSessionId := { value := { value := "01950000-0000-7000-8000-000000000020" } }
  let sessionToken : UserService.SessionToken := { value := "sha256-session-token-hash" }
  if Lean.toJson sessionToken != Lean.Json.str "sha256-session-token-hash" then
    throw <| IO.userError "FAIL [UserService.SessionToken transparent JSON]"
  let session : UserService.UserSession := {
    id := sessionId
    userId := userId
    tokenHash := sessionToken
    expiresAt := expires
    createdAt := { value := ts }
    updatedAt := { value := ts }
  }
  assertJsonRoundtrip "UserService.UserSession" session
  let userWithSessions : Common.WithIncludes UserService.User [⟨UserService.User.sessionsRel⟩] := {
    entity := user
    included := [session]
  }
  let sessionWithUser : Common.WithIncludes UserService.UserSession
      [⟨UserService.UserSession.userRel⟩] := {
    entity := session
    included := user
  }
  if userWithSessions.included.length != 1 || sessionWithUser.included.userName != "alice" then
    throw <| IO.userError "FAIL [UserService.UserSession relations]"
  let sessionSchema := Postgres.Table.schema UserService.UserSession
  if sessionSchema.name != "user_sessions" ||
     sessionSchema.primaryKey != ["id"] ||
     sessionSchema.ownerTenantColumn != none ||
     sessionSchema.foreignKeys.length != 1 then
    throw <| IO.userError "FAIL [UserService.UserSession Postgres.Table]"
  IO.println "UserService tests passed."
