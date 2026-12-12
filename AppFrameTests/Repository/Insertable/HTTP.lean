module

import Lean.Data.Json
import AppFrame
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.SQLx
import AppFrame.SDK
import AppFrame.Repository.Insertable.SQLx
import AppFrame.Repository.Insertable.HTTP
import AppFrame.Repository.Insertable.Permissions
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Insertable.HTTP

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Insertable.HTTP
open AppFrame.Repository.Insertable.Permissions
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

private structure IHCustomer where
  id : IHCustomerId
  tenantId : AppFrame.UserService.TenantId
  name : String
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

private structure IHOrder where
  id : IHOrderId
  tenantId : AppFrame.UserService.TenantId
  customerId : Option IHCustomerId := none
  number : Option String := none
  total : Int64 := 0
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbInsertable, BEq, Repr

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

private structure TestState where
  db : AppFrame.SQLx.Db
  principal : Principal
  checker : TenantChecker
  deriving AppFrame.State.FromState

private structure NoAuthInsertState where
  db : AppFrame.SQLx.Db
  deriving AppFrame.State.FromState

private structure GlobalOnlyInsertState where
  db : AppFrame.SQLx.Db
  principal : Principal
  deriving AppFrame.State.FromState

private def _checkPublicInsertCompiles :
    HTTP.Route NoAuthInsertState (State.WithCtx (HTTP.Validated (Array (Insertable.Insert IHPublicItem))) NoAuthInsertState) :=
  publicInsertRoute IHPublicItem "/api/ih-public-items"

private def _checkGlobalInsertCompiles :
    HTTP.Route GlobalOnlyInsertState (State.WithCtx (HTTP.Validated (Array (Insertable.Insert IHGlobalItem))) GlobalOnlyInsertState) :=
  insertRoute IHGlobalItem "/api/ih-global-items"

private def _checkExplicitGlobalInsertOnTenantCompiles :
    HTTP.Route GlobalOnlyInsertState (State.WithCtx (HTTP.Validated (Array (Insertable.Insert IHOrder))) GlobalOnlyInsertState) :=
  globalInsertRoute IHOrder "/api/ih-orders-global"

private def _checkExplicitTenantInsertCompiles :
    HTTP.Route TestState (State.WithCtx (HTTP.Validated (Array (Insertable.Insert IHOrder))) TestState) :=
  tenantInsertRoute IHOrder "/api/ih-orders-tenant"

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩

private def tenant2 : AppFrame.UserService.TenantId :=
  ⟨⟨"01950000-0000-7000-8000-000000000002"⟩⟩

private def user1 : AppFrame.UserService.UserId :=
  ⟨⟨"01950000-0000-7000-8000-000000000010"⟩⟩

private def mkPrincipal (perms : List String) : Principal :=
  { subject := .user user1 none
    permissions := perms.toArray.map fun p => ⟨p⟩ }

private def mkTestState (db : AppFrame.SQLx.Db) (principal : Principal)
    (tenantPerms : List (AppFrame.UserService.TenantId × List String)) : TestState :=
  { db := db
    principal
    checker := {
      hasPermission := fun _ tid perm =>
        pure <| tenantPerms.any fun (t, ps) => t == tid && ps.contains perm.value
    } }

private def postJson (router : HTTP.Router TestState) (state : TestState)
    (path : String) (body : String) : IO HTTP.Response :=
  match router.routes.find? (fun r => r.method == "POST" && r.path == path) with
  | some r => r.handle state { method := "POST", path, body }
  | none => throw <| IO.userError s!"no POST route for {path}"

@[test "Insert routes expose metadata and emit Zod schemas from the API spec."]
public def testRouteMetaAndSdk : IO Unit := do
  let rOrder : HTTP.Route TestState _ := insertRoute IHOrder "/api/ih-orders" (maxBatchSize := 2)
  assertEq "operationId" rOrder.metadata.operationId (some "insertIHOrder")
  assertTrue "batchable" rOrder.metadata.batchable
  assertTrue "transactional" rOrder.metadata.transactional
  assertTrue "tenantPermissions includes ihorder:insert"
    (rOrder.metadata.tenantPermissions.contains "ihorder:insert")
  assertTrue "bodySchema is set" rOrder.metadata.bodySchema.isSome
  assertTrue "outputSchema is set" rOrder.metadata.outputSchema.isSome

  let rGlobal : HTTP.Route TestState _ := insertRoute IHGlobalItem "/api/ih-global-items"
  assertTrue "permissions includes ihglobalitem:insert"
    (rGlobal.metadata.permissions.contains "ihglobalitem:insert")

  let rPublic : HTTP.Route TestState _ := publicInsertRoute IHPublicItem "/api/ih-public-items"
  assertTrue "public route has no permissions"
    (rPublic.metadata.permissions.isEmpty && rPublic.metadata.tenantPermissions.isEmpty)

  let router : HTTP.Router TestState :=
    HTTP.Router.empty
      |>.addRoute rOrder
      |>.addRoute (insertRoute IHMembership "/api/ih-memberships")
      |>.addRoute rGlobal
      |>.addRoute rPublic
  let spec ← match AppFrame.SDK.ApiSpec.fromRouter router with
    | .ok s => pure s
    | .error e => throw <| IO.userError s!"ApiSpec failed: {e}"
  let zod := AppFrame.SDK.Zod.emitSchemasModule (reg := spec.registry)
  assertTrue "Zod emits IHOrderInsert" (zod.contains "IHOrderInsertSchema")
  assertTrue "Zod emits IHMembershipPK" (zod.contains "IHMembershipPKSchema")

private def setupTables (db : AppFrame.SQLx.Db) : IO Unit := do
  discard <| db.execute "DROP TABLE IF EXISTS \"ih_orders\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"ih_customers\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"ih_memberships\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"ih_global_items\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"ih_public_items\" CASCADE"
  discard <| db.execute
    "CREATE TABLE \"ih_customers\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"tenantId\" uuid NOT NULL, \"name\" text NOT NULL)"
  discard <| db.execute
    "CREATE TABLE \"ih_orders\" (
      \"id\" uuid PRIMARY KEY DEFAULT uuidv7(),
      \"tenantId\" uuid NOT NULL,
      \"customerId\" uuid NULL REFERENCES \"ih_customers\"(\"id\"),
      \"number\" text NULL,
      \"total\" int8 NOT NULL DEFAULT 0,
      \"createdAt\" timestamptz NOT NULL DEFAULT now(),
      \"updatedAt\" timestamptz NOT NULL DEFAULT now(),
      \"version\" int8 NOT NULL DEFAULT 0
    )"
  discard <| db.execute
    "CREATE TABLE \"ih_memberships\" (
      \"userId\" uuid NOT NULL,
      \"tenantId\" uuid NOT NULL,
      \"role\" text NOT NULL DEFAULT 'member',
      PRIMARY KEY (\"userId\", \"tenantId\")
    )"
  discard <| db.execute
    "CREATE TABLE \"ih_global_items\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"code\" text NOT NULL UNIQUE)"
  discard <| db.execute
    "CREATE TABLE \"ih_public_items\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"label\" text NOT NULL)"

private def buildRouter : HTTP.Router TestState :=
  HTTP.Router.empty
    |>.addRoute (insertRoute IHCustomer "/api/ih-customers")
    |>.addRoute (insertRoute IHOrder "/api/ih-orders" (maxBatchSize := 2))
    |>.addRoute (insertRoute IHMembership "/api/ih-memberships")
    |>.addRoute (insertRoute IHGlobalItem "/api/ih-global-items")
    |>.addRoute (publicInsertRoute IHPublicItem "/api/ih-public-items")

@[test db "HTTP inserts return 201 and map empty/oversized/duplicate/FK/validation failures to typed statuses."]
public def testHttpInsertAndErrors (db : AppFrame.SQLx.Db) : IO Unit := do
  setupTables db
  let router := buildRouter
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

@[test db "Tenant, global, and auth-none routes enforce their insert permissions."]
public def testHttpPermissions (db : AppFrame.SQLx.Db) : IO Unit := do
  setupTables db
  let router := buildRouter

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

end AppFrameTests.Repository.Insertable.HTTP
