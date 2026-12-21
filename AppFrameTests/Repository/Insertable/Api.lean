module

import Lean.Data.Json
import AppFrame
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.Db
public import AppFrame.Postgres
public import AppFrame.Sqlite
import AppFrame.Postgres
import AppFrame.SDK
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Insertable.Api
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Repository.Insertable.Api

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Insertable.Api
open AppFrame.UserService.Permissions
open AppFrameTests.Harness

private structure IHCustomerId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure IHOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure IHUserId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure IHGlobalItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure IHPublicItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_write_guard (tenantId)]
private structure IHCustomer where
  id : IHCustomerId
  tenantId : AppFrame.UserService.TenantId
  name : String
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

@[db_write_guard (tenantId)]
private structure IHOrder where
  id : IHOrderId
  tenantId : AppFrame.UserService.TenantId
  customerId : Option IHCustomerId := none
  number : Option String := none
  total : Int64 := 0
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving BEq, Repr

@[db_relation]
private def ihOrderCustomerRel : AppFrame.Relations.Relation IHOrder IHCustomer :=
  { name := "customer"
    cardinality := .optionalOne
    joinColumns := [("customerId", "id")]
    foreignKey := some { guardScoped := false } }

deriving instance DbTable, DbKeys, DbInsertable for IHOrder

@[db_write_guard (tenantId)]
private structure IHMembership where
  userId : IHUserId
  tenantId : AppFrame.UserService.TenantId
  role : String := "member"
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

private structure IHGlobalItem where
  id : IHGlobalItemId
  code : String
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

private structure IHPublicItem where
  id : IHPublicItemId
  label : String
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

private structure TestState (b : Sql.Backend) where
  db : AppFrame.Db b
  principal : Principal
  checker : PermissionChecker
  deriving AppFrame.State.FromState

private structure NoAuthInsertState (b : Sql.Backend) where
  db : AppFrame.Db b
  deriving AppFrame.State.FromState

private structure GlobalOnlyInsertState (b : Sql.Backend) where
  db : AppFrame.Db b
  principal : Principal
  deriving AppFrame.State.FromState

private def _checkPublicInsertCompiles :
    Except Sql.PlanError (Api.Route (NoAuthInsertState .postgres) (State.WithCtx (Api.Validated (Array (Insertable.Insert .postgres IHPublicItem))) (NoAuthInsertState .postgres))) :=
  publicInsertRoute IHPublicItem "/api/ih-public-items" (database := .single .postgres)

private def _checkGlobalInsertCompiles :
    Except Sql.PlanError (Api.Route (GlobalOnlyInsertState .postgres) (State.WithCtx (Api.Validated (Array (Insertable.Insert .postgres IHGlobalItem))) (GlobalOnlyInsertState .postgres))) :=
  insertRoute IHGlobalItem "/api/ih-global-items" (database := .single .postgres)

private def _checkExplicitGlobalInsertOnTenantCompiles :
    Except Sql.PlanError (Api.Route (GlobalOnlyInsertState .postgres) (State.WithCtx (Api.Validated (Array (Insertable.Insert .postgres IHOrder))) (GlobalOnlyInsertState .postgres))) :=
  globalInsertRoute IHOrder "/api/ih-orders-global" (database := .single .postgres)

private def _checkExplicitTenantInsertCompiles :
    Except Sql.PlanError (Api.Route (TestState .postgres) (State.WithCtx (Api.Validated (Array (Insertable.Insert .postgres IHOrder))) (TestState .postgres))) :=
  tenantInsertRoute IHOrder "/api/ih-orders-tenant" (database := .single .postgres)

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩

private def tenant2 : AppFrame.UserService.TenantId :=
  ⟨⟨"01950000-0000-7000-8000-000000000002"⟩⟩

private def user1 : AppFrame.UserService.UserId :=
  ⟨⟨"01950000-0000-7000-8000-000000000010"⟩⟩

private def mkPrincipal (perms : List String) : Principal :=
  { subject := .user user1 none
    permissions := perms.toArray.map fun p => ⟨p⟩ }

private def mkTestState {b : Sql.Backend} (db : AppFrame.Db b) (principal : Principal)
    (tenantPerms : List (AppFrame.UserService.TenantId × List String)) : TestState b :=
  { db := db
    principal
    checker := PermissionChecker.ofTenant fun _ tid perm =>
      pure <| tenantPerms.any fun (t, ps) => t == tid && ps.contains perm.value }

private def postJson {b : Sql.Backend} (router : Api.Router (TestState b)) (state : TestState b)
    (path : String) (body : String) : IO HTTP.Response :=
  match router.toHttpEndpoints.find? (fun e => e.method == "POST" && e.path == path) with
  | some ep => ep.handler state { method := "POST", path, body }
  | none => throw <| IO.userError s!"no POST route for {path}"

private def unwrapRoute {SOut SIn : Type} (r : Except Sql.PlanError (Api.Route SOut SIn)) :
    IO (Api.Route SOut SIn) :=
  match r with
  | .ok x => pure x
  | .error e => throw <| IO.userError s!"route error: {e}"

@[test "Insert routes expose metadata and emit Zod schemas from the API spec."]
public def testRouteMetaAndSdk : IO Unit := do
  let rOrder : Api.Route (TestState .postgres) _ ← unwrapRoute (insertRoute IHOrder "/api/ih-orders" (database := .single .postgres) (maxBatchSize := 2))
  assertEq "operationId" rOrder.operationId "insertIHOrder"
  assertTrue "batchable" rOrder.metadata.batchable
  assertTrue "transactional" rOrder.metadata.transactional
  assertTrue "scopedPermissions includes ihorder:insert"
    (rOrder.metadata.scopedPermissions.contains "ihorder:insert")
  assertTrue "bodySchema is set" rOrder.metadata.bodySchema.isSome
  assertTrue "outputSchema is set" rOrder.metadata.outputSchema.isSome

  let rGlobal : Api.Route (TestState .postgres) _ ← unwrapRoute (insertRoute IHGlobalItem "/api/ih-global-items" (database := .single .postgres))
  assertTrue "permissions includes ihglobalitem:insert"
    (rGlobal.metadata.permissions.contains "ihglobalitem:insert")

  let rPublic : Api.Route (TestState .postgres) _ ← unwrapRoute (publicInsertRoute IHPublicItem "/api/ih-public-items" (database := .single .postgres))
  assertTrue "public route has no permissions"
    (rPublic.metadata.permissions.isEmpty && rPublic.metadata.scopedPermissions.isEmpty)

  let router : Api.Router (TestState .postgres) :=
    Api.Router.empty
      |>.addRoute rOrder
      |>.addRoute (← unwrapRoute (insertRoute IHMembership "/api/ih-memberships" (database := .single .postgres)))
      |>.addRoute rGlobal
      |>.addRoute rPublic
  let spec ← match AppFrame.SDK.ApiSpec.fromRouter router with
    | .ok s => pure s
    | .error e => throw <| IO.userError s!"ApiSpec failed: {e}"
  let zod := AppFrame.SDK.Zod.emitSchemasModule (reg := spec.registry)
  assertTrue "Zod emits IHOrderInsert" (zod.contains "IHOrderInsertSchema")
  assertTrue "Zod emits IHMembershipPK" (zod.contains "IHMembershipPKSchema")

private def setupTables {b : Sql.Backend} [Sql.Table b IHCustomer] [Sql.Table b IHOrder] [Sql.Table b IHMembership] [Sql.Table b IHGlobalItem] [Sql.Table b IHPublicItem] (db : AppFrame.Db b) : IO Unit := do
  AppFrameTests.DbHarness.resetTables db [
    Sql.Table.schema (b := b) IHCustomer,
    Sql.Table.schema (b := b) IHOrder,
    Sql.Table.schema (b := b) IHMembership,
    Sql.Table.schema (b := b) IHGlobalItem,
    Sql.Table.schema (b := b) IHPublicItem
  ]
  discard <| db.execute "CREATE UNIQUE INDEX IF NOT EXISTS \"uq_ih_global_items_code\" ON \"ih_global_items\" (\"code\")"

private def buildRouter {b : Sql.Backend} [Sql.Table b IHCustomer] [Sql.Table b IHOrder] [Sql.Table b IHMembership] [Sql.Table b IHGlobalItem] [Sql.Table b IHPublicItem] [Insertable b IHCustomer] [Insertable b IHOrder] [Insertable b IHMembership] [Insertable b IHGlobalItem] [Insertable b IHPublicItem] (target : Sql.Dialect b) : IO (Api.Router (TestState b)) := do
  let mut r : Api.Router (TestState b) := Api.Router.empty
  r := r |>.addRoute (← unwrapRoute (insertRoute IHCustomer "/api/ih-customers" (database := .single target)))
  r := r |>.addRoute (← unwrapRoute (insertRoute IHOrder "/api/ih-orders" (database := .single target) (maxBatchSize := 2)))
  r := r |>.addRoute (← unwrapRoute (insertRoute IHMembership "/api/ih-memberships" (database := .single target)))
  r := r |>.addRoute (← unwrapRoute (insertRoute IHGlobalItem "/api/ih-global-items" (database := .single target)))
  r := r |>.addRoute (← unwrapRoute (publicInsertRoute IHPublicItem "/api/ih-public-items" (database := .single target)))
  pure r

private def runHttpInsertAndErrors {b : Sql.Backend} [Sql.Table b IHCustomer] [Sql.Table b IHOrder] [Sql.Table b IHMembership] [Sql.Table b IHGlobalItem] [Sql.Table b IHPublicItem] [Insertable b IHCustomer] [Insertable b IHOrder] [Insertable b IHMembership] [Insertable b IHGlobalItem] [Insertable b IHPublicItem] (db : AppFrame.Db b) : IO Unit := do
  setupTables db
  let router ← buildRouter db.target
  let st := mkTestState db (mkPrincipal []) [(tenant1, ["ihcustomer:insert", "ihorder:insert", "ihmembership:insert"])]

  -- 1. 201 Created for IHCustomer
  let custBody := Lean.Json.arr #[Lean.Json.mkObj [("tenantId", Lean.toJson tenant1), ("name", "Alice")]] |>.compress
  let r1 ← postJson router st "/api/ih-customers" custBody
  assertEq "customer insert status" r1.status 201
  let custKeys ← match Lean.Json.parse r1.body >>= (Lean.fromJson? · : Lean.Json → Except String (Array IHCustomer.PK)) with
    | .ok ks => pure ks
    | .error e => throw <| IO.userError s!"decode customer keys failed: {e}"
  assertEq "1 customer key returned" custKeys.size 1
  let some firstCustKey := custKeys[0]? | throw <| IO.userError "missing customer key"

  -- 2. 201 Created for IHOrder with optional fields omitted
  let ordBody := Lean.Json.arr #[Lean.Json.mkObj [
    ("tenantId", Lean.toJson tenant1),
    ("customerId", Lean.toJson firstCustKey.id),
    ("number", "ORD-1")
  ]] |>.compress
  let r2 ← postJson router st "/api/ih-orders" ordBody
  assertEq "order insert status" r2.status 201

  -- 3. 409 foreignKeyViolation on missing customerId
  let badCust : IHCustomerId := ⟨⟨"01950000-0000-7000-8000-000000009999"⟩⟩
  let fkBody := Lean.Json.arr #[Lean.Json.mkObj [
    ("tenantId", Lean.toJson tenant1),
    ("customerId", Lean.toJson badCust)
  ]] |>.compress
  let rFk ← postJson router st "/api/ih-orders" fkBody
  assertEq "FK violation status" rFk.status 409
  assertTrue "FK error code is foreignKeyViolation" (rFk.body.contains "foreignKeyViolation")

  -- 4. 400 emptyBatch
  let rEmpty ← postJson router st "/api/ih-orders" "[]"
  assertEq "emptyBatch status" rEmpty.status 400
  assertTrue "emptyBatch code" (rEmpty.body.contains "emptyBatch")

  -- 5. 400 batchTooLarge (maxBatchSize := 2)
  let item := Lean.Json.mkObj [("tenantId", Lean.toJson tenant1)]
  let rTooLarge ← postJson router st "/api/ih-orders" (Lean.Json.arr #[item, item, item] |>.compress)
  assertEq "batchTooLarge status" rTooLarge.status 400
  assertTrue "batchTooLarge code" (rTooLarge.body.contains "batchTooLarge")

  -- 6. 400 duplicateKey
  let dupId := "01950000-0000-7000-8000-000000000555"
  let dupItem := Lean.Json.mkObj [("id", dupId), ("tenantId", Lean.toJson tenant1)]
  let rDup ← postJson router st "/api/ih-orders" (Lean.Json.arr #[dupItem, dupItem] |>.compress)
  assertEq "duplicateKey status" rDup.status 400
  assertTrue "duplicateKey code" (rDup.body.contains "duplicateKey")

  -- 7. 422 validationFailed
  let badUuidItem := Lean.Json.mkObj [("tenantId", "not-a-uuid")]
  let rVal ← postJson router st "/api/ih-orders" (Lean.Json.arr #[badUuidItem] |>.compress)
  assertEq "validationFailed status" rVal.status 422

  -- 8. Composite PK 201 & 409 conflict
  let u1 := "01950000-0000-7000-8000-000000000777"
  let memBody := Lean.Json.arr #[Lean.Json.mkObj [("userId", u1), ("tenantId", Lean.toJson tenant1)]] |>.compress
  let rMem1 ← postJson router st "/api/ih-memberships" memBody
  assertEq "composite PK insert status" rMem1.status 201
  let rMem2 ← postJson router st "/api/ih-memberships" memBody
  assertEq "composite PK conflict status" rMem2.status 409
  assertTrue "conflict error code" (rMem2.body.contains "conflict")

private def runHttpPermissions {b : Sql.Backend} [Sql.Table b IHCustomer] [Sql.Table b IHOrder] [Sql.Table b IHMembership] [Sql.Table b IHGlobalItem] [Sql.Table b IHPublicItem] [Insertable b IHCustomer] [Insertable b IHOrder] [Insertable b IHMembership] [Insertable b IHGlobalItem] [Insertable b IHPublicItem] (db : AppFrame.Db b) : IO Unit := do
  setupTables db
  let router ← buildRouter db.target

  -- Tenant-scoped: allowed for tenant1, forbidden for batch containing tenant2
  let stTenant1 := mkTestState db (mkPrincipal []) [(tenant1, ["ihorder:insert"])]
  let mixedTenants := Lean.Json.arr #[
    Lean.Json.mkObj [("tenantId", Lean.toJson tenant1)],
    Lean.Json.mkObj [("tenantId", Lean.toJson tenant2)]
  ] |>.compress
  let rForbidden ← postJson router stTenant1 "/api/ih-orders" mixedTenants
  assertEq "cross-tenant batch forbidden" rForbidden.status 403

  -- Global permission passes cross-tenant batch
  let stGlobal := mkTestState db (mkPrincipal ["ihorder:insert", "ihglobalitem:insert"]) []
  let rAllowed ← postJson router stGlobal "/api/ih-orders" mixedTenants
  assertEq "global perm allows cross-tenant" rAllowed.status 201

  -- Non-tenant global route: 403 without perm, 201 with perm
  let globalBody := Lean.Json.arr #[Lean.Json.mkObj [("code", "G-1")]] |>.compress
  let rGlobalDeny ← postJson router stTenant1 "/api/ih-global-items" globalBody
  assertEq "non-tenant without perm is 403" rGlobalDeny.status 403
  let rGlobalOk ← postJson router stGlobal "/api/ih-global-items" globalBody
  assertEq "non-tenant with perm is 201" rGlobalOk.status 201

  -- Auth none route: 201 even with empty principal
  let pubBody := Lean.Json.arr #[Lean.Json.mkObj [("label", "public")]] |>.compress
  let rPub ← postJson router stTenant1 "/api/ih-public-items" pubBody
  assertEq "auth := none route is 201" rPub.status 201

@[test db postgres "HTTP inserts return 201 and map empty/oversized/duplicate/FK/validation failures to typed statuses."]
public def testHttpInsertAndErrorsPg (db : AppFrame.Db .postgres) : IO Unit := runHttpInsertAndErrors db

@[test db sqlite "HTTP inserts return 201 and map empty/oversized/duplicate/FK/validation failures to typed statuses."]
public def testHttpInsertAndErrorsSq (db : AppFrame.Db .sqlite) : IO Unit := runHttpInsertAndErrors db

@[test db postgres "Tenant, global, and auth-none routes enforce their insert permissions."]
public def testHttpPermissionsPg (db : AppFrame.Db .postgres) : IO Unit := runHttpPermissions db

@[test db sqlite "Tenant, global, and auth-none routes enforce their insert permissions."]
public def testHttpPermissionsSq (db : AppFrame.Db .sqlite) : IO Unit := runHttpPermissions db

end AppFrameTests.Repository.Insertable.Api
