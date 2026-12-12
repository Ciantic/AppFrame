module

import Lean.Data.Json
import AppFrame
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.SQLx
import AppFrame.SDK
import AppFrame.Batching
import AppFrame.Repository.Insertable.SQLx
import AppFrame.Repository.Patchable.SQLx
import AppFrame.Repository.Patchable.HTTP
import AppFrame.Repository.Patchable.Permissions
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Patchable.HTTP

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Patchable.HTTP
open AppFrame.Repository.Patchable.Permissions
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

private structure PHCustomer where
  id : PHCustomerId
  tenantId : AppFrame.UserService.TenantId
  name : String
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, BEq, Repr

private structure PHOrder where
  id : PHOrderId
  tenantId : AppFrame.UserService.TenantId
  customerId : Option PHCustomerId := none
  number : Option String := none
  total : Int64 := 0
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbInsertable, DbPatchable, BEq, Repr

private structure PHGlobalItem where
  id : PHGlobalItemId
  code : String
  deriving DbTable, DbKeys, DbPatchable, BEq, Repr

private structure PHPublicItem where
  id : PHPublicItemId
  label : String
  deriving DbTable, DbKeys, DbPatchable, BEq, Repr

private structure TestState where
  db : AppFrame.SQLx.Db
  principal : Principal
  checker : TenantChecker
  deriving AppFrame.State.FromState

private structure NoAuthPatchState where
  db : AppFrame.SQLx.Db
  deriving AppFrame.State.FromState

private structure GlobalOnlyPatchState where
  db : AppFrame.SQLx.Db
  principal : Principal
  deriving AppFrame.State.FromState

private def _checkPublicPatchCompiles :
    HTTP.Route NoAuthPatchState (State.WithCtx (HTTP.Validated (Array (Patchable.Patch PHPublicItem))) NoAuthPatchState) :=
  publicPatchRoute PHPublicItem "/api/ph-public-items"

private def _checkGlobalPatchCompiles :
    HTTP.Route GlobalOnlyPatchState (State.WithCtx (HTTP.Validated (Array (Patchable.Patch PHGlobalItem))) GlobalOnlyPatchState) :=
  patchRoute PHGlobalItem "/api/ph-global-items"

private def _checkExplicitGlobalPatchOnTenantCompiles :
    HTTP.Route GlobalOnlyPatchState (State.WithCtx (HTTP.Validated (Array (Patchable.Patch PHOrder))) GlobalOnlyPatchState) :=
  globalPatchRoute PHOrder "/api/ph-orders-global"

private def _checkExplicitTenantPatchCompiles :
    HTTP.Route TestState (State.WithCtx (HTTP.Validated (Array (Patchable.Patch PHOrder))) TestState) :=
  tenantPatchRoute PHOrder "/api/ph-orders-tenant"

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

private def patchJson (router : HTTP.Router TestState) (state : TestState)
    (path : String) (body : String) : IO HTTP.Response :=
  match router.routes.find? (fun r => r.method == "PATCH" && r.path == path) with
  | some r => r.handle state { method := "PATCH", path, body }
  | none => throw <| IO.userError s!"no PATCH route for {path}"

private def setupTables (db : AppFrame.SQLx.Db) : IO Unit := do
  discard <| db.execute "DROP TABLE IF EXISTS \"ph_orders\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"ph_customers\" CASCADE"
  discard <| db.execute
    "CREATE TABLE \"ph_customers\" (
      \"id\" uuid PRIMARY KEY DEFAULT uuidv7(),
      \"tenantId\" uuid NOT NULL,
      \"name\" text NOT NULL
    )"
  discard <| db.execute
    "CREATE TABLE \"ph_orders\" (
      \"id\" uuid PRIMARY KEY DEFAULT uuidv7(),
      \"tenantId\" uuid NOT NULL,
      \"customerId\" uuid NULL REFERENCES \"ph_customers\"(\"id\"),
      \"number\" text NULL UNIQUE,
      \"total\" int8 NOT NULL DEFAULT 0,
      \"createdAt\" timestamptz NOT NULL DEFAULT now(),
      \"updatedAt\" timestamptz NOT NULL DEFAULT now(),
      \"version\" int8 NOT NULL DEFAULT 0
    )"

@[test "Patch routes expose metadata and emit Zod schemas from the API spec."]
public def testPatchRouteMetaAndSdk : IO Unit := do
  let rOrder : HTTP.Route TestState _ := patchRoute PHOrder "/api/ph-orders" (maxBatchSize := 2)
  assertEq "operationId" rOrder.metadata.operationId (some "patchPHOrder")
  assertTrue "batchable" rOrder.metadata.batchable
  assertTrue "transactional" rOrder.metadata.transactional
  assertTrue "tenantPermissions includes phorder:patch"
    (rOrder.metadata.tenantPermissions.contains "phorder:patch")
  assertTrue "bodySchema is set" rOrder.metadata.bodySchema.isSome
  assertTrue "outputSchema is set" rOrder.metadata.outputSchema.isSome

  let rGlobal : HTTP.Route TestState _ := patchRoute PHGlobalItem "/api/ph-global-items"
  assertTrue "permissions includes phglobalitem:patch"
    (rGlobal.metadata.permissions.contains "phglobalitem:patch")

  let router : HTTP.Router TestState :=
    HTTP.Router.empty
      |>.addRoute rOrder
      |>.addRoute rGlobal
  let spec ← match AppFrame.SDK.ApiSpec.fromRouter router with
    | .ok s => pure s
    | .error e => throw <| IO.userError s!"ApiSpec failed: {e}"
  let zod := AppFrame.SDK.Zod.emitSchemasModule (reg := spec.registry)
  assertTrue "Zod emits PHOrderPatch" (zod.contains "PHOrderPatchSchema")
  assertTrue "Zod emits PHOrderPKV" (zod.contains "PHOrderPKVSchema")

@[test db "patchRoute enforces tenant/global permissions and maps domain errors to HTTP status codes."]
public def testPatchRouteHttp (db : AppFrame.SQLx.Db) : IO Unit := do
  setupTables db
  let o1 ← match ← db.insertOneReturning (M := PHOrder) { tenantId := tenant1, number := some "P-1", total := 10 } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed o1 failed: {e}"
  let o2 ← match ← db.insertOneReturning (M := PHOrder) { tenantId := tenant2, number := some "P-2", total := 20 } with
    | .ok r => pure r
    | .error e => throw <| IO.userError s!"seed o2 failed: {e}"

  let router : HTTP.Router TestState :=
    HTTP.Router.empty
      |>.addRoute (patchRoute PHOrder "/api/ph-orders" (maxBatchSize := 2))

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

end AppFrameTests.Repository.Patchable.HTTP
