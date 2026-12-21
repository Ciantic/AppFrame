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
import AppFrame.Batching
import AppFrame.Repository.Mergeable.Db
import AppFrame.Repository.Mergeable.Api
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Repository.Mergeable.Api

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Mergeable.Api
open AppFrame.UserService.Permissions
open AppFrameTests.Harness

private structure MHCustomerId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure MHOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure MHGlobalItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure MHPublicItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_write_guard (tenantId)]
private structure MHCustomer where
  id : MHCustomerId
  tenantId : AppFrame.UserService.TenantId
  name : String
  deriving DbTable, DbKeys, DbMergeable, BEq, Repr

@[db_write_guard (tenantId)]
private structure MHOrder where
  id : MHOrderId
  tenantId : AppFrame.UserService.TenantId
  customerId : Option MHCustomerId := none
  number : Option String := none
  total : Int64 := 0
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving BEq, Repr

@[db_relation]
private def mhOrderCustomerRel : AppFrame.Relations.Relation MHOrder MHCustomer :=
  { name := "customer"
    cardinality := .optionalOne
    joinColumns := [("customerId", "id")]
    foreignKey := some { guardScoped := false } }

deriving instance DbTable, DbKeys, DbMergeable for MHOrder

private structure MHGlobalItem where
  id : MHGlobalItemId
  code : String
  deriving DbTable, DbKeys, DbMergeable, BEq, Repr

private structure MHPublicItem where
  id : MHPublicItemId
  label : String
  deriving DbTable, DbKeys, DbMergeable, BEq, Repr

private structure TestState (b : Sql.Backend) where
  db : AppFrame.Db b
  principal : Principal
  checker : PermissionChecker
  deriving AppFrame.State.FromState

private structure NoAuthMergeState (b : Sql.Backend) where
  db : AppFrame.Db b
  deriving AppFrame.State.FromState

private structure GlobalOnlyMergeState (b : Sql.Backend) where
  db : AppFrame.Db b
  principal : Principal
  deriving AppFrame.State.FromState

private def _checkPublicMergeCompiles :
    Except Sql.PlanError (Api.Route (NoAuthMergeState .postgres) (State.WithCtx (Api.Validated (Array (Mergeable.Merge .postgres MHPublicItem))) (NoAuthMergeState .postgres))) :=
  publicMergeRoute MHPublicItem "/api/mh-public-items" (database := .single .postgres)

private def _checkGlobalMergeCompiles :
    Except Sql.PlanError (Api.Route (GlobalOnlyMergeState .postgres) (State.WithCtx (Api.Validated (Array (Mergeable.Merge .postgres MHGlobalItem))) (GlobalOnlyMergeState .postgres))) :=
  mergeRoute MHGlobalItem "/api/mh-global-items" (database := .single .postgres)

private def _checkExplicitGlobalMergeOnTenantCompiles :
    Except Sql.PlanError (Api.Route (GlobalOnlyMergeState .postgres) (State.WithCtx (Api.Validated (Array (Mergeable.Merge .postgres MHOrder))) (GlobalOnlyMergeState .postgres))) :=
  globalMergeRoute MHOrder "/api/mh-orders-global" (database := .single .postgres)

private def _checkExplicitTenantMergeCompiles :
    Except Sql.PlanError (Api.Route (TestState .postgres) (State.WithCtx (Api.Validated (Array (Mergeable.Merge .postgres MHOrder))) (TestState .postgres))) :=
  tenantMergeRoute MHOrder "/api/mh-orders-tenant" (database := .single .postgres)

private def tenant1 : AppFrame.UserService.TenantId :=
  ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩

private def tenant2 : AppFrame.UserService.TenantId :=
  ⟨⟨"01950000-0000-7000-8000-000000000002"⟩⟩

private def user1 : AppFrame.UserService.UserId :=
  ⟨⟨"01950000-0000-7000-8000-000000000010"⟩⟩

private def orderId1 : MHOrderId :=
  ⟨⟨"01950000-0000-7000-8000-000000000101"⟩⟩

private def orderId2 : MHOrderId :=
  ⟨⟨"01950000-0000-7000-8000-000000000102"⟩⟩

private def missingOrderId : MHOrderId :=
  ⟨⟨"01950000-0000-7000-8000-000000000199"⟩⟩

private def missingCustomerId : MHCustomerId :=
  ⟨⟨"01950000-0000-7000-8000-000000000299"⟩⟩

private def mkPrincipal (perms : List String) : Principal :=
  { subject := .user user1 none
    permissions := perms.toArray.map fun p => ⟨p⟩ }

private def mkTestState {b : Sql.Backend} (db : AppFrame.Db b) (principal : Principal)
    (tenantPerms : List (AppFrame.UserService.TenantId × List String)) : TestState b :=
  { db := db
    principal
    checker := PermissionChecker.ofTenant fun _ tid perm =>
      pure <| tenantPerms.any fun (t, ps) => t == tid && ps.contains perm.value }

private def putJson {b : Sql.Backend} (router : Api.Router (TestState b)) (state : TestState b)
    (path : String) (body : String) : IO HTTP.Response :=
  match router.toHttpEndpoints.find? (fun e => e.method == "PUT" && e.path == path) with
  | some ep => ep.handler state { method := "PUT", path, body }
  | none => throw <| IO.userError s!"no PUT route for {path}"

private def setupTables {b : Sql.Backend} [Sql.Table b MHCustomer] [Sql.Table b MHOrder] (db : AppFrame.Db b) : IO Unit := do
  AppFrameTests.DbHarness.resetTables db [
    Sql.Table.schema (b := b) MHCustomer,
    Sql.Table.schema (b := b) MHOrder
  ]
  discard <| db.execute "CREATE UNIQUE INDEX IF NOT EXISTS \"uq_mh_orders_number\" ON \"mh_orders\" (\"number\")"

private def unwrapRoute {SOut SIn : Type} (r : Except Sql.PlanError (Api.Route SOut SIn)) :
    IO (Api.Route SOut SIn) :=
  match r with
  | .ok x => pure x
  | .error e => throw <| IO.userError s!"route error: {e}"

@[test "Merge routes expose metadata and emit Zod schemas from the API spec."]
public def testMergeRouteMetaAndSdk : IO Unit := do
  let rOrder : Api.Route (TestState .postgres) _ ← unwrapRoute (mergeRoute MHOrder "/api/mh-orders" (database := .single .postgres) (maxBatchSize := 2))
  assertEq "method" (rOrder.http?.map (·.method)) (some "PUT")
  assertEq "operationId" rOrder.operationId "mergeMHOrder"
  assertTrue "batchable" rOrder.metadata.batchable
  assertTrue "transactional" rOrder.metadata.transactional
  assertTrue "scopedPermissions includes mhorder:merge"
    (rOrder.metadata.scopedPermissions.contains "mhorder:merge")
  assertTrue "bodySchema is set" rOrder.metadata.bodySchema.isSome
  assertTrue "outputSchema is set" rOrder.metadata.outputSchema.isSome

  let rGlobal : Api.Route (TestState .postgres) _ ← unwrapRoute (mergeRoute MHGlobalItem "/api/mh-global-items" (database := .single .postgres))
  assertTrue "permissions includes mhglobalitem:merge"
    (rGlobal.metadata.permissions.contains "mhglobalitem:merge")

  let router : Api.Router (TestState .postgres) :=
    Api.Router.empty
      |>.addRoute rOrder
      |>.addRoute rGlobal
  let spec ← match AppFrame.SDK.ApiSpec.fromRouter router with
    | .ok s => pure s
    | .error e => throw <| IO.userError s!"ApiSpec failed: {e}"
  let zod := AppFrame.SDK.Zod.emitSchemasModule (reg := spec.registry)
  assertTrue "Zod emits MHOrderMerge" (zod.contains "MHOrderMergeSchema")
  assertTrue "Zod emits MergeAction" (zod.contains "MergeActionSchema")
  assertTrue "Zod emits MHOrderPKV" (zod.contains "MHOrderPKVSchema")

section
variable {b : Sql.Backend}
  [Sql.SqlColumn b Primitives.UuidV7]
  [Sql.SqlColumn b String]
  [Sql.SqlColumn b Int64]
  [Sql.SqlColumn b Bool]
  [Sql.SqlColumn b Std.Time.Timestamp]
  [Sql.SqlColumn b (List String)]

private def runMergeRouteHttp (db : AppFrame.Db b) : IO Unit := do
  setupTables db
  let router : Api.Router (TestState b) :=
    Api.Router.empty
      |>.addRoute (← unwrapRoute (mergeRoute MHOrder "/api/mh-orders" (database := .single db.target) (maxBatchSize := 2)))

  let stTenant1 := mkTestState db (mkPrincipal []) [(tenant1, ["mhorder:merge"])]
  let stNoPerm := mkTestState db (mkPrincipal []) []
  let stTenant2 := mkTestState db (mkPrincipal []) [(tenant2, ["mhorder:merge"])]

  -- 1. 200 OK insert via PUT
  let insBody := Lean.toJson (#[
    ({ id := orderId1, tenantId := tenant1, number := some "ORD-1", total := 100 } : MHOrder.Merge)
  ]) |>.compress
  let resp1 ← putJson router stTenant1 "/api/mh-orders" insBody
  assertEq "insert status" resp1.status 200
  let outcomes1 ← match Lean.Json.parse resp1.body >>= Lean.fromJson? (α := Array (MergeOutcome MHOrder.PKV)) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"decode outcomes1 failed: {e}"
  let [o1] := outcomes1.toList
    | throw <| IO.userError s!"expected 1 outcome, got {outcomes1.size}"
  assertEq "insert action" o1.action .inserted
  assertEq "insert version" o1.value.version.value 0

  -- 2. 200 OK update via PUT with returned version
  let updBody := Lean.toJson (#[
    ({ id := orderId1, tenantId := tenant1, version := some o1.value.version, number := some "ORD-1", total := 250 } : MHOrder.Merge)
  ]) |>.compress
  let resp2 ← putJson router stTenant1 "/api/mh-orders" updBody
  assertEq "update status" resp2.status 200
  let outcomes2 ← match Lean.Json.parse resp2.body >>= Lean.fromJson? (α := Array (MergeOutcome MHOrder.PKV)) with
    | .ok v => pure v
    | .error e => throw <| IO.userError s!"decode outcomes2 failed: {e}"
  let [o2] := outcomes2.toList
    | throw <| IO.userError s!"expected 1 outcome, got {outcomes2.size}"
  assertEq "update action" o2.action .updated
  assertEq "update version" o2.value.version.value 1

  -- 3. 403 Forbidden when missing permission
  let respForb ← putJson router stNoPerm "/api/mh-orders" updBody
  assertEq "forbidden status" respForb.status 403

  -- 4. 409 Conflict on stale version
  let respStale ← putJson router stTenant1 "/api/mh-orders" updBody
  assertEq "stale version status" respStale.status 409
  assertTrue "stale version code" (respStale.body.contains "versionConflict")

  -- 5. 404 Not Found on missing row with version := some
  let missingBody := Lean.toJson (#[
    ({ id := missingOrderId, tenantId := tenant1, version := some { value := 0 }, total := 1 } : MHOrder.Merge)
  ]) |>.compress
  let respNotFound ← putJson router stTenant1 "/api/mh-orders" missingBody
  assertEq "notFound status" respNotFound.status 404
  assertTrue "notFound code" (respNotFound.body.contains "notFound")

  -- 6. 404 Not Found on cross-tenant PK collision
  let crossBody := Lean.toJson (#[
    ({ id := orderId1, tenantId := tenant2, total := 999 } : MHOrder.Merge)
  ]) |>.compress
  let respCross ← putJson router stTenant2 "/api/mh-orders" crossBody
  assertEq "cross-tenant status" respCross.status 404
  assertTrue "cross-tenant code" (respCross.body.contains "notFound")

  -- 7. 409 Conflict on unique violation
  let dupNumBody := Lean.toJson (#[
    ({ id := orderId2, tenantId := tenant1, number := some "ORD-1", total := 5 } : MHOrder.Merge)
  ]) |>.compress
  let respDup ← putJson router stTenant1 "/api/mh-orders" dupNumBody
  assertEq "unique conflict status" respDup.status 409
  assertTrue "unique conflict code" (respDup.body.contains "conflict")

  -- 8. 409 Conflict on FK violation
  let fkBody := Lean.toJson (#[
    ({ id := orderId2, tenantId := tenant1, customerId := some missingCustomerId, total := 5 } : MHOrder.Merge)
  ]) |>.compress
  let respFk ← putJson router stTenant1 "/api/mh-orders" fkBody
  assertEq "fk violation status" respFk.status 409
  assertTrue "fk violation code" (respFk.body.contains "foreignKeyViolation")

  -- 9. 400 Bad Request on emptyBatch, duplicateKey, batchTooLarge, invalidJson
  let respEmpty ← putJson router stTenant1 "/api/mh-orders" "[]"
  assertEq "emptyBatch status" respEmpty.status 400
  let respInvalidJson ← putJson router stTenant1 "/api/mh-orders" "{not json"
  assertEq "invalidJson status" respInvalidJson.status 400
  let dupKeyBody := Lean.toJson (#[
    ({ id := orderId2, tenantId := tenant1, total := 1 } : MHOrder.Merge),
    ({ id := orderId2, tenantId := tenant1, total := 2 } : MHOrder.Merge)
  ]) |>.compress
  let respDupKey ← putJson router stTenant1 "/api/mh-orders" dupKeyBody
  assertEq "duplicateKey status" respDupKey.status 400

  -- 10. 422 Unprocessable Entity on validation failure (negative version)
  let badVerBody := Lean.toJson (#[
    ({ id := orderId2, tenantId := tenant1, version := some { value := -1 }, total := 1 } : MHOrder.Merge)
  ]) |>.compress
  let respVal ← putJson router stTenant1 "/api/mh-orders" badVerBody
  assertEq "validationFailed status" respVal.status 422

@[test db postgres "mergeRoute enforces tenant/global permissions and maps domain errors to HTTP status codes."]
public def testMergeRouteHttpPg (db : AppFrame.Db .postgres) : IO Unit := runMergeRouteHttp db

@[test db sqlite "mergeRoute enforces tenant/global permissions and maps domain errors to HTTP status codes."]
public def testMergeRouteHttpSq (db : AppFrame.Db .sqlite) : IO Unit := runMergeRouteHttp db

end

end AppFrameTests.Repository.Mergeable.Api
