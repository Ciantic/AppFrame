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

namespace AppFrameTests.InsertHttp

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Insertable.HTTP
open AppFrame.Repository.Insertable.Permissions
open AppFrame.UserService.Permissions
open AppFrameTests.Harness

private structure IHCustomerId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure IHOrderId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure IHUserId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure IHGlobalItemId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure IHPublicItemId where
  value : Primitives.Uuid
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

insert_route IHCustomer "/api/ih-customers"
insert_route IHOrder "/api/ih-orders" (maxBatchSize := 2)
insert_route IHMembership "/api/ih-memberships"
insert_route IHGlobalItem "/api/ih-global-items"
insert_route IHPublicItem "/api/ih-public-items" (auth := none)

private structure TestState where
  tx : AppFrame.SQLx.TxNestable
  principal : Principal
  checker : TenantChecker
  deriving AppFrame.State.FromState

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩

private def tenant2 : AppFrame.UserService.TenantId :=
  ⟨⟨"01950000-0000-7000-8000-000000000002"⟩⟩

private def user1 : AppFrame.UserService.UserId :=
  ⟨⟨"01950000-0000-7000-8000-000000000010"⟩⟩

private def mkPrincipal (perms : List String) : Principal :=
  { userId := user1
    permissions := perms.toArray.map fun p => ⟨p⟩ }

private def mkTestState (pool : AppFrame.SQLx.Pool) (principal : Principal)
    (tenantPerms : List (AppFrame.UserService.TenantId × List String)) : TestState :=
  { tx := AppFrame.SQLx.TxNestable.fromPool pool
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

private def testRouteMetaAndSdk : IO Unit := do
  let rOrder : HTTP.Route TestState _ := IHOrder.insertRoute
  assertEq "operationId" rOrder.metadata.operationId (some "iHOrderInsert")
  assertTrue "batchable" rOrder.metadata.batchable
  assertTrue "transactional" rOrder.metadata.transactional
  assertTrue "tenantPermissions includes ihorder:insert"
    (rOrder.metadata.tenantPermissions.contains "ihorder:insert")
  assertTrue "bodySchema is set" rOrder.metadata.bodySchema.isSome
  assertTrue "outputSchema is set" rOrder.metadata.outputSchema.isSome

  let rGlobal : HTTP.Route TestState _ := IHGlobalItem.insertRoute
  assertTrue "permissions includes ihglobalitem:insert"
    (rGlobal.metadata.permissions.contains "ihglobalitem:insert")

  let rPublic : HTTP.Route TestState _ := IHPublicItem.insertRoute
  assertTrue "public route has no permissions"
    (rPublic.metadata.permissions.isEmpty && rPublic.metadata.tenantPermissions.isEmpty)

  let router : HTTP.Router TestState :=
    HTTP.Router.empty
      |>.addRoute IHOrder.insertRoute
      |>.addRoute IHMembership.insertRoute
      |>.addRoute IHGlobalItem.insertRoute
      |>.addRoute IHPublicItem.insertRoute
  let spec ← match AppFrame.SDK.ApiSpec.fromRouter router with
    | .ok s => pure s
    | .error e => throw <| IO.userError s!"ApiSpec failed: {e}"
  let zod := AppFrame.SDK.Zod.emitModule {} spec.registry
  assertTrue "Zod emits IHOrderInsert" (zod.contains "IHOrderInsert")
  assertTrue "Zod emits IHMembershipPK" (zod.contains "IHMembershipPK")

private def setupTables (pool : AppFrame.SQLx.Pool) : IO Unit := do
  discard <| pool.execute "DROP TABLE IF EXISTS \"ih_orders\" CASCADE"
  discard <| pool.execute "DROP TABLE IF EXISTS \"ih_customers\" CASCADE"
  discard <| pool.execute "DROP TABLE IF EXISTS \"ih_memberships\" CASCADE"
  discard <| pool.execute "DROP TABLE IF EXISTS \"ih_global_items\" CASCADE"
  discard <| pool.execute "DROP TABLE IF EXISTS \"ih_public_items\" CASCADE"
  discard <| pool.execute
    "CREATE TABLE \"ih_customers\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"tenantId\" uuid NOT NULL, \"name\" text NOT NULL)"
  discard <| pool.execute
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
  discard <| pool.execute
    "CREATE TABLE \"ih_memberships\" (
      \"userId\" uuid NOT NULL,
      \"tenantId\" uuid NOT NULL,
      \"role\" text NOT NULL DEFAULT 'member',
      PRIMARY KEY (\"userId\", \"tenantId\")
    )"
  discard <| pool.execute
    "CREATE TABLE \"ih_global_items\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"code\" text NOT NULL UNIQUE)"
  discard <| pool.execute
    "CREATE TABLE \"ih_public_items\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"label\" text NOT NULL)"

private def buildRouter : HTTP.Router TestState :=
  HTTP.Router.empty
    |>.addRoute IHCustomer.insertRoute
    |>.addRoute IHOrder.insertRoute
    |>.addRoute IHMembership.insertRoute
    |>.addRoute IHGlobalItem.insertRoute
    |>.addRoute IHPublicItem.insertRoute

private def testHttpInsertAndErrors (pool : AppFrame.SQLx.Pool) : IO Unit := do
  setupTables pool
  let router := buildRouter
  let st := mkTestState pool (mkPrincipal []) [(tenant1, ["ihcustomer:insert", "ihorder:insert", "ihmembership:insert"])]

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

private def testHttpPermissions (pool : AppFrame.SQLx.Pool) : IO Unit := do
  setupTables pool
  let router := buildRouter

  -- Tenant-scoped: allowed for tenant1, forbidden for batch containing tenant2
  let stTenant1 := mkTestState pool (mkPrincipal []) [(tenant1, ["ihorder:insert"])]
  let mixedTenants := Lean.Json.arr #[
    Lean.Json.mkObj [("tenantId", Lean.toJson tenant1)],
    Lean.Json.mkObj [("tenantId", Lean.toJson tenant2)]
  ] |>.compress
  let rForbidden ← postJson router stTenant1 "/api/ih-orders" mixedTenants
  assertEq "cross-tenant batch forbidden" rForbidden.status 403

  -- Global permission passes cross-tenant batch
  let stGlobal := mkTestState pool (mkPrincipal ["ihorder:insert", "ihglobalitem:insert"]) []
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

public def suite : TestSuite :=
  { name := "AppFrame.Repository.Insertable.HTTP"
    cases := [
      { name := "routeMetadataAndSdkZodEmission", run := testRouteMetaAndSdk }
    ] }

public def dbSuite (pool : AppFrame.SQLx.Pool) : TestSuite :=
  { name := "AppFrame.Repository.Insertable.HTTP"
    isDb := true
    cases := [
      { name := "httpInsertAndTypedErrors", run := testHttpInsertAndErrors pool },
      { name := "httpInsertPermissions", run := testHttpPermissions pool }
    ] }

end AppFrameTests.InsertHttp
