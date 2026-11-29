import UserService

private def assertJsonRoundtrip [Lean.ToJson α] [Lean.FromJson α] [BEq α]
    (label : String) (x : α) : IO Unit := do
  match Lean.fromJson? (Lean.toJson x) with
  | .ok y =>
    if y != x then
      throw <| IO.userError s!"FAIL [{label}]: JSON roundtrip mismatch"
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: JSON decode error: {err}"

def main : IO Unit := do
  let expected := "UserService ready (AppFrame)"
  if UserService.status != expected then
    throw <| IO.userError s!"FAIL [UserService.status]: expected '{expected}', got '{UserService.status}'"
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
    permissions := ["invoice:patch", "invoice:query"]
  }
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
  IO.println "UserService tests passed."
