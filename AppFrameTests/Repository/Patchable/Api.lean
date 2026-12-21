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
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Patchable.Db
import AppFrame.Repository.Patchable.Api
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Repository.Patchable.Api

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Patchable.Api
open AppFrame.UserService.Permissions
open AppFrameTests.Harness

private structure PHCustomerId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure PHOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure PHGlobalItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure PHPublicItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_write_guard (tenantId)]
private structure PHCustomer where
  id : PHCustomerId
  tenantId : AppFrame.UserService.TenantId
  name : String
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, BEq, Repr

@[db_write_guard (tenantId)]
private structure PHOrder where
  id : PHOrderId
  tenantId : AppFrame.UserService.TenantId
  customerId : Option PHCustomerId := none
  number : Option String := none
  total : Int64 := 0
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving BEq, Repr

@[db_relation]
private def phOrderCustomerRel : AppFrame.Relations.Relation PHOrder PHCustomer :=
  { name := "customer"
    cardinality := .optionalOne
    joinColumns := [("customerId", "id")]
    foreignKey := some { guardScoped := false } }

deriving instance DbTable, DbKeys, DbInsertable, DbPatchable for PHOrder

private structure PHGlobalItem where
  id : PHGlobalItemId
  code : String
  deriving DbTable, DbKeys, DbPatchable, BEq, Repr

private structure PHPublicItem where
  id : PHPublicItemId
  label : String
  deriving DbTable, DbKeys, DbPatchable, BEq, Repr

private structure TestState (b : Sql.Backend) where
  db : AppFrame.Db b
  principal : Principal
  checker : PermissionChecker
  deriving AppFrame.State.FromState

private structure NoAuthPatchState (b : Sql.Backend) where
  db : AppFrame.Db b
  deriving AppFrame.State.FromState

private structure GlobalOnlyPatchState (b : Sql.Backend) where
  db : AppFrame.Db b
  principal : Principal
  deriving AppFrame.State.FromState

private def _checkPublicPatchCompiles :
    Except Sql.PlanError (Api.Route (NoAuthPatchState .postgres) (State.WithCtx (Api.Validated (Array (Patchable.Patch .postgres PHPublicItem))) (NoAuthPatchState .postgres))) :=
  publicPatchRoute PHPublicItem "/api/ph-public-items" (database := .single .postgres)

private def _checkGlobalPatchCompiles :
    Except Sql.PlanError (Api.Route (GlobalOnlyPatchState .postgres) (State.WithCtx (Api.Validated (Array (Patchable.Patch .postgres PHGlobalItem))) (GlobalOnlyPatchState .postgres))) :=
  patchRoute PHGlobalItem "/api/ph-global-items" (database := .single .postgres)

private def _checkExplicitGlobalPatchOnTenantCompiles :
    Except Sql.PlanError (Api.Route (GlobalOnlyPatchState .postgres) (State.WithCtx (Api.Validated (Array (Patchable.Patch .postgres PHOrder))) (GlobalOnlyPatchState .postgres))) :=
  globalPatchRoute PHOrder "/api/ph-orders-global" (database := .single .postgres)

private def _checkExplicitTenantPatchCompiles :
    Except Sql.PlanError (Api.Route (TestState .postgres) (State.WithCtx (Api.Validated (Array (Patchable.Patch .postgres PHOrder))) (TestState .postgres))) :=
  tenantPatchRoute PHOrder "/api/ph-orders-tenant" (database := .single .postgres)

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

private def patchJson {b : Sql.Backend} (router : Api.Router (TestState b)) (state : TestState b)
    (path : String) (body : String) : IO HTTP.Response :=
  match router.toHttpEndpoints.find? (fun e => e.method == "PATCH" && e.path == path) with
  | some ep => ep.handler state { method := "PATCH", path, body }
  | none => throw <| IO.userError s!"no PATCH route for {path}"

private def setupTables {b : Sql.Backend} [Sql.Table b PHCustomer] [Sql.Table b PHOrder] (db : AppFrame.Db b) : IO Unit := do
  AppFrameTests.DbHarness.resetTables db [
    Sql.Table.schema (b := b) PHCustomer,
    Sql.Table.schema (b := b) PHOrder
  ]
  discard <| db.execute "CREATE UNIQUE INDEX IF NOT EXISTS \"uq_ph_orders_number\" ON \"ph_orders\" (\"number\")"

private def unwrapRoute {SOut SIn : Type} (r : Except Sql.PlanError (Api.Route SOut SIn)) :
    IO (Api.Route SOut SIn) :=
  match r with
  | .ok x => pure x
  | .error e => throw <| IO.userError s!"route error: {e}"

@[test "Patch routes expose metadata and emit Zod schemas from the API spec."]
public def testPatchRouteMetaAndSdk : IO Unit := do
  let rOrder : Api.Route (TestState .postgres) _ ← unwrapRoute (patchRoute PHOrder "/api/ph-orders" (database := .single .postgres) (maxBatchSize := 2))
  assertEq "operationId" rOrder.operationId "patchPHOrder"
  assertTrue "batchable" rOrder.metadata.batchable
  assertTrue "transactional" rOrder.metadata.transactional
  assertTrue "scopedPermissions includes phorder:patch"
    (rOrder.metadata.scopedPermissions.contains "phorder:patch")
  assertTrue "bodySchema is set" rOrder.metadata.bodySchema.isSome
  assertTrue "outputSchema is set" rOrder.metadata.outputSchema.isSome

  let rGlobal : Api.Route (TestState .postgres) _ ← unwrapRoute (patchRoute PHGlobalItem "/api/ph-global-items" (database := .single .postgres))
  assertTrue "permissions includes phglobalitem:patch"
    (rGlobal.metadata.permissions.contains "phglobalitem:patch")

  let router : Api.Router (TestState .postgres) :=
    Api.Router.empty
      |>.addRoute rOrder
      |>.addRoute rGlobal
  let spec ← match AppFrame.SDK.ApiSpec.fromRouter router with
    | .ok s => pure s
    | .error e => throw <| IO.userError s!"ApiSpec failed: {e}"
  let zod := AppFrame.SDK.Zod.emitSchemasModule (reg := spec.registry)
  assertTrue "Zod emits PHOrderPatch" (zod.contains "PHOrderPatchSchema")
  assertTrue "Zod emits PHOrderPKV" (zod.contains "PHOrderPKVSchema")

section
variable {b : Sql.Backend}
  [Sql.SqlColumn b Primitives.UuidV7]
  [Sql.SqlColumn b String]
  [Sql.SqlColumn b Int64]
  [Sql.SqlColumn b Bool]
  [Sql.SqlColumn b Std.Time.Timestamp]
  [Sql.SqlColumn b (List String)]

private def runPatchRouteHttp (db : AppFrame.Db b) : IO Unit := do
  setupTables db
  let o1 ← match ← db.insertOneReturning (M := PHOrder) { tenantId := tenant1, number := some "P-1", total := 10 } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed o1 failed: {e}"
  let o2 ← match ← db.insertOneReturning (M := PHOrder) { tenantId := tenant2, number := some "P-2", total := 20 } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed o2 failed: {e}"

  let router : Api.Router (TestState b) :=
    Api.Router.empty
      |>.addRoute (← unwrapRoute (patchRoute PHOrder "/api/ph-orders" (database := .single db.target) (maxBatchSize := 2)))

  -- 1. Authorized tenant1 patch -> 200 OK with incremented version
  let stTenant1 := mkTestState db (mkPrincipal []) [(tenant1, ["phorder:patch"])]
  let p1 : PHOrder.Patch := { o1.emptyPatch with total := .present 101 }
  let resOk ← patchJson router stTenant1 "/api/ph-orders" (Lean.toJson #[p1] |>.compress)
  assertEq "authorized patch status" resOk.status 200
  let decodedKeys ← match (Lean.fromJson? (← IO.ofExcept (Lean.Json.parse resOk.body)) : Except String (Array PHOrder.PKV)) with
    | .ok ks => pure ks
    | .error e => throw <| IO.userError s!"decode 200 response failed: {e}"
  match decodedKeys[0]? with
  | some k => assertEq "returned version 1" k.version.value 1
  | none => throw <| IO.userError "expected 1 returned PKV"

  -- 2. Unauthorized tenant2 patch -> 403 Forbidden
  let p2 : PHOrder.Patch := { o2.emptyPatch with total := .present 202 }
  let res403 ← patchJson router stTenant1 "/api/ph-orders" (Lean.toJson #[p2] |>.compress)
  assertEq "unauthorized tenant patch status" res403.status 403

  -- 3. Global permission allows cross-tenant batch -> 200 OK
  let stGlobal := mkTestState db (mkPrincipal ["phorder:patch"]) []
  let p1Next : PHOrder.Patch := { id := o1.id, tenantId := tenant1, version := { value := 1 }, total := .present 102 }
  let resGlobal ← patchJson router stGlobal "/api/ph-orders" (Lean.toJson #[p1Next, p2] |>.compress)
  assertEq "global patch status" resGlobal.status 200

  -- 4. Stale version -> 409 Conflict
  let res409 ← patchJson router stGlobal "/api/ph-orders" (Lean.toJson #[p1Next] |>.compress)
  assertEq "stale version status" res409.status 409

  -- 5. Missing row -> 404 Not Found
  let missingId : PHOrderId := ⟨⟨"cccccccc-cccc-7ccc-8ccc-cccccccccccc"⟩⟩
  let pMissing : PHOrder.Patch := { id := missingId, tenantId := tenant1, version := { value := 0 }, total := .present 1 }
  let res404 ← patchJson router stGlobal "/api/ph-orders" (Lean.toJson #[pMissing] |>.compress)
  assertEq "missing row status" res404.status 404

  -- 6. Empty patch -> 400 Bad Request
  let pEmpty : PHOrder.Patch := o1.emptyPatch
  let resEmpty ← patchJson router stGlobal "/api/ph-orders" (Lean.toJson #[pEmpty] |>.compress)
  assertEq "empty patch status" resEmpty.status 400

  -- 7. Validation failure (negative version) -> 422 Unprocessable Entity
  let pBadVer : PHOrder.Patch := { id := o1.id, tenantId := tenant1, version := { value := -1 }, total := .present 1 }
  let res422 ← patchJson router stGlobal "/api/ph-orders" (Lean.toJson #[pBadVer] |>.compress)
  assertEq "negative version status" res422.status 422

  -- 8. Invalid JSON -> 400 Bad Request
  let resInvalid ← patchJson router stGlobal "/api/ph-orders" "{not-json"
  assertEq "invalid json status" resInvalid.status 400

@[test db postgres "patchRoute enforces tenant/global permissions and maps domain errors to HTTP status codes."]
public def testPatchRouteHttpPg (db : AppFrame.Db .postgres) : IO Unit := runPatchRouteHttp db

@[test db sqlite "patchRoute enforces tenant/global permissions and maps domain errors to HTTP status codes."]
public def testPatchRouteHttpSq (db : AppFrame.Db .sqlite) : IO Unit := runPatchRouteHttp db

end

end AppFrameTests.Repository.Patchable.Api
