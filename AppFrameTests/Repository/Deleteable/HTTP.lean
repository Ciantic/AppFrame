module

import Lean.Data.Json
import AppFrame
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.SQLx
import AppFrame.SDK
import AppFrame.Batching
import AppFrame.Repository.Insertable.SQLx
import AppFrame.Repository.Deleteable.SQLx
import AppFrame.Repository.Deleteable.HTTP
import AppFrame.Repository.Deleteable.Permissions
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Deleteable.HTTP

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Deleteable
open AppFrame.Repository.Deleteable.HTTP
open AppFrame.Repository.Deleteable.Permissions
open AppFrame.UserService.Permissions
open AppFrameTests.Harness

private structure DHCustomerId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure DHOrderId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure DHGlobalItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure DHPublicItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure DHCustomer where
  id : DHCustomerId
  tenantId : AppFrame.UserService.TenantId
  name : String
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

private structure DHOrder where
  id : DHOrderId
  tenantId : AppFrame.UserService.TenantId
  customerId : Option DHCustomerId := none
  number : Option String := none
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

private structure DHGlobalItem where
  id : DHGlobalItemId
  code : String
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

private structure DHPublicItem where
  id : DHPublicItemId
  label : String
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

private structure TestState where
  db : AppFrame.SQLx.Db
  principal : Principal
  checker : TenantChecker
  deriving AppFrame.State.FromState

private structure NoAuthDeleteState where
  db : AppFrame.SQLx.Db
  deriving AppFrame.State.FromState

private structure GlobalOnlyDeleteState where
  db : AppFrame.SQLx.Db
  principal : Principal
  deriving AppFrame.State.FromState

private def _checkPublicDeleteCompiles :
    HTTP.Route NoAuthDeleteState (State.WithCtx (HTTP.Validated (Array (Deleteable.Delete DHPublicItem))) NoAuthDeleteState) :=
  publicDeleteRoute DHPublicItem "/api/dh-public-items"

private def _checkGlobalDeleteCompiles :
    HTTP.Route GlobalOnlyDeleteState (State.WithCtx (HTTP.Validated (Array (Deleteable.Delete DHGlobalItem))) GlobalOnlyDeleteState) :=
  deleteRoute DHGlobalItem "/api/dh-global-items"

private def _checkExplicitGlobalDeleteOnTenantCompiles :
    HTTP.Route GlobalOnlyDeleteState (State.WithCtx (HTTP.Validated (Array (Deleteable.Delete DHOrder))) GlobalOnlyDeleteState) :=
  globalDeleteRoute DHOrder "/api/dh-orders-global"

private def _checkExplicitTenantDeleteCompiles :
    HTTP.Route TestState (State.WithCtx (HTTP.Validated (Array (Deleteable.Delete DHOrder))) TestState) :=
  tenantDeleteRoute DHOrder "/api/dh-orders-tenant"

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

private def deleteJson (router : HTTP.Router TestState) (state : TestState)
    (path : String) (body : String) : IO HTTP.Response :=
  match router.routes.find? (fun r => r.method == "DELETE" && r.path == path) with
  | some r => r.handle state { method := "DELETE", path, body }
  | none => throw <| IO.userError s!"no DELETE route for {path}"

private def setupTables (db : AppFrame.SQLx.Db) : IO Unit := do
  discard <| db.execute "DROP TABLE IF EXISTS \"dh_orders\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"dh_customers\" CASCADE"
  discard <| db.execute "DROP TABLE IF EXISTS \"dh_global_items\" CASCADE"
  discard <| db.execute
    "CREATE TABLE \"dh_customers\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"tenantId\" uuid NOT NULL, \"name\" text NOT NULL)"
  discard <| db.execute
    "CREATE TABLE \"dh_orders\" (
      \"id\" uuid PRIMARY KEY DEFAULT uuidv7(),
      \"tenantId\" uuid NOT NULL,
      \"customerId\" uuid NULL REFERENCES \"dh_customers\"(\"id\") ON DELETE RESTRICT,
      \"number\" text NULL,
      \"createdAt\" timestamptz NOT NULL DEFAULT now(),
      \"updatedAt\" timestamptz NOT NULL DEFAULT now(),
      \"deletedAt\" timestamptz NULL,
      \"version\" int8 NOT NULL DEFAULT 0
    )"
  discard <| db.execute
    "CREATE TABLE \"dh_global_items\" (\"id\" uuid PRIMARY KEY DEFAULT uuidv7(), \"code\" text NOT NULL UNIQUE)"

private def buildTestRouter : HTTP.Router TestState :=
  (HTTP.Router.empty : HTTP.Router TestState)
    |>.addRoute (deleteRoute DHOrder "/api/dh-orders")
    |>.addRoute (deleteRoute DHCustomer "/api/dh-customers")
    |>.addRoute (deleteRoute DHGlobalItem "/api/dh-global-items")
    |>.addRoute (publicDeleteRoute DHGlobalItem "/api/public/dh-global-items")

@[test "deleteRoute populates RouteMeta with DELETE method, operationId, schemas, errors, and permissions."]
public def testDeleteRouteMetadata : IO Unit := do
  let rOrder : HTTP.Route TestState _ := deleteRoute DHOrder "/api/dh-orders" (maxBatchSize := 2)
  assertEq "method" rOrder.method "DELETE"
  assertEq "operationId" rOrder.metadata.operationId (some "deleteDHOrder")
  assertEq "batchable" rOrder.metadata.batchable true
  assertEq "transactional" rOrder.metadata.transactional true
  assertEq "tenantPermissions" rOrder.metadata.tenantPermissions ["dhorder:delete"]
  assertTrue "bodySchema present" rOrder.metadata.bodySchema.isSome
  assertTrue "outputSchema present" rOrder.metadata.outputSchema.isSome
  assertTrue "has notFound error" (rOrder.metadata.errors.any (fun e => e.variants.any (·.code == "notFound")))
  assertTrue "has versionConflict error" (rOrder.metadata.errors.any (fun e => e.variants.any (·.code == "versionConflict")))
  assertTrue "has foreignKeyViolation error" (rOrder.metadata.errors.any (fun e => e.variants.any (·.code == "foreignKeyViolation")))

  let rGlobal : HTTP.Route TestState _ := deleteRoute DHGlobalItem "/api/dh-global-items"
  assertEq "global permissions" rGlobal.metadata.permissions ["dhglobalitem:delete"]

  let router : HTTP.Router TestState :=
    HTTP.Router.empty
      |>.addRoute rOrder
      |>.addRoute rGlobal
  let spec ← IO.ofExcept <| AppFrame.SDK.ApiSpec.fromRouter router
  let zod := AppFrame.SDK.Zod.emitSchemasModule (reg := spec.registry)
  assertTrue "Zod emits DHOrderPKTV" (zod.contains "DHOrderPKTVSchema")
  assertTrue "Zod emits DHOrderPK" (zod.contains "DHOrderPKSchema")

@[test db "HTTP deleteRoute handles 200, 400, 403, 404, 409, and global cross-tenant override."]
public def testHttpDeleteFlow (db : AppFrame.SQLx.Db) : IO Unit := do
  setupTables db
  let router := buildTestRouter

  let cust ← match ← db.insertOneReturning (M := DHCustomer) { tenantId := tenant1, name := "Acme" } with
    | Except.ok r => pure r
    | Except.error e => throw <| IO.userError s!"seed cust failed: {e}"
  let ord1 ← match ← db.insertOneReturning (M := DHOrder) {
      tenantId := tenant1
      customerId := some cust.id
      number := some "ORD-1"
    } with
    | Except.ok r => pure r
    | Except.error e => throw <| IO.userError s!"seed ord1 failed: {e}"
  let ord2 ← match ← db.insertOneReturning (M := DHOrder) {
      tenantId := tenant2
      number := some "ORD-2"
    } with
    | Except.ok r => pure r
    | Except.error e => throw <| IO.userError s!"seed ord2 failed: {e}"

  -- 400 invalid JSON
  let s1 := mkTestState db (mkPrincipal []) [(tenant1, ["dhorder:delete"])]
  let rBad ← deleteJson router s1 "/api/dh-orders" "not json"
  assertEq "invalid JSON -> 400" rBad.status 400

  -- 400 emptyBatch
  let rEmpty ← deleteJson router s1 "/api/dh-orders" "[]"
  assertEq "empty batch -> 400" rEmpty.status 400

  -- 403 missing tenant permission
  let sNoPerm := mkTestState db (mkPrincipal []) []
  let rForbidden ← deleteJson router sNoPerm "/api/dh-orders" (Lean.toJson #[ord1.toDelete]).compress
  assertEq "missing permission -> 403" rForbidden.status 403

  -- 409 foreignKeyViolation when deleting referenced customer
  let sCust := mkTestState db (mkPrincipal []) [(tenant1, ["dhcustomer:delete"])]
  let rFk ← deleteJson router sCust "/api/dh-customers" (Lean.toJson #[cust.toDelete]).compress
  assertEq "FK violation -> 409" rFk.status 409

  -- 409 versionConflict when version is stale
  let staleBody := Lean.toJson #[{ ord1.toDelete with version := { value := 99 } }] |>.compress
  let rConflict ← deleteJson router s1 "/api/dh-orders" staleBody
  assertEq "versionConflict -> 409" rConflict.status 409

  -- 404 notFound when row doesn't exist
  let missingDel : DHOrder.Delete := {
    id := ⟨⟨"aaaaaaaa-aaaa-7aaa-8aaa-aaaaaaaaaaaa"⟩⟩
    tenantId := tenant1
    version := { value := 0 }
  }
  let rNotFound ← deleteJson router s1 "/api/dh-orders" (Lean.toJson #[missingDel]).compress
  assertEq "notFound -> 404" rNotFound.status 404

  -- 403 cross-tenant without global permission
  let rCrossDenied ← deleteJson router s1 "/api/dh-orders"
    (Lean.toJson #[ord1.toDelete, ord2.toDelete]).compress
  assertEq "cross-tenant without global perm -> 403" rCrossDenied.status 403

  -- 200 cross-tenant with global dhorder:delete permission
  let sGlobal := mkTestState db (mkPrincipal ["dhorder:delete"]) []
  let rOk ← deleteJson router sGlobal "/api/dh-orders"
    (Lean.toJson #[ord1.toDelete, ord2.toDelete]).compress
  assertEq "global cross-tenant delete -> 200" rOk.status 200
  let decodedKeys ← IO.ofExcept <| (Lean.Json.parse rOk.body >>= Lean.fromJson? (α := Array DHOrder.PK))
  let #[k0, k1] := decodedKeys
    | throw <| IO.userError s!"expected 2 returned keys, got {decodedKeys.size}"
  assertEq "first deleted id" k0.id ord1.id
  assertEq "second deleted id" k1.id ord2.id

end AppFrameTests.Repository.Deleteable.HTTP
