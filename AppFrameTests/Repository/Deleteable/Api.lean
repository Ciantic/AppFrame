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
import AppFrame.Repository.Deleteable.Db
import AppFrame.Repository.Deleteable.Api
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Repository.Deleteable.Api

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Deleteable
open AppFrame.Repository.Deleteable.Api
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

@[db_write_guard (tenantId)]
private structure DHCustomer where
  id : DHCustomerId
  tenantId : AppFrame.UserService.TenantId
  name : String
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

@[db_write_guard (tenantId)]
private structure DHOrder where
  id : DHOrderId
  tenantId : AppFrame.UserService.TenantId
  customerId : Option DHCustomerId := none
  number : Option String := none
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving BEq, Repr

@[db_relation]
private def dhOrderCustomerRel : AppFrame.Relations.Relation DHOrder DHCustomer :=
  { name := "customer"
    cardinality := .optionalOne
    joinColumns := [("customerId", "id")]
    foreignKey := some { onDelete := .restrict, guardScoped := false } }

deriving instance DbTable, DbKeys, DbInsertable, DbDeleteable for DHOrder

private structure DHGlobalItem where
  id : DHGlobalItemId
  code : String
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

private structure DHPublicItem where
  id : DHPublicItemId
  label : String
  deriving DbTable, DbKeys, DbInsertable, DbDeleteable, BEq, Repr

private structure TestState (b : Sql.Backend) where
  db : AppFrame.Db b
  principal : Principal
  checker : PermissionChecker
  deriving AppFrame.State.FromState

private structure NoAuthDeleteState (b : Sql.Backend) where
  db : AppFrame.Db b
  deriving AppFrame.State.FromState

private structure GlobalOnlyDeleteState (b : Sql.Backend) where
  db : AppFrame.Db b
  principal : Principal
  deriving AppFrame.State.FromState

private def _checkPublicDeleteCompiles :
    Except Sql.PlanError (Api.Route (NoAuthDeleteState .postgres) (State.WithCtx (Api.Validated (Array (Deleteable.Delete .postgres DHPublicItem))) (NoAuthDeleteState .postgres))) :=
  publicDeleteRoute DHPublicItem "/api/dh-public-items" (database := .single .postgres)

private def _checkGlobalDeleteCompiles :
    Except Sql.PlanError (Api.Route (GlobalOnlyDeleteState .postgres) (State.WithCtx (Api.Validated (Array (Deleteable.Delete .postgres DHGlobalItem))) (GlobalOnlyDeleteState .postgres))) :=
  deleteRoute DHGlobalItem "/api/dh-global-items" (database := .single .postgres)

private def _checkExplicitGlobalDeleteOnTenantCompiles :
    Except Sql.PlanError (Api.Route (GlobalOnlyDeleteState .postgres) (State.WithCtx (Api.Validated (Array (Deleteable.Delete .postgres DHOrder))) (GlobalOnlyDeleteState .postgres))) :=
  globalDeleteRoute DHOrder "/api/dh-orders-global" (database := .single .postgres)

private def _checkExplicitTenantDeleteCompiles :
    Except Sql.PlanError (Api.Route (TestState .postgres) (State.WithCtx (Api.Validated (Array (Deleteable.Delete .postgres DHOrder))) (TestState .postgres))) :=
  tenantDeleteRoute DHOrder "/api/dh-orders-tenant" (database := .single .postgres)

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

private def deleteJson {b : Sql.Backend} (router : Api.Router (TestState b)) (state : TestState b)
    (path : String) (body : String) : IO HTTP.Response :=
  match router.toHttpEndpoints.find? (fun e => e.method == "DELETE" && e.path == path) with
  | some ep => ep.handler state { method := "DELETE", path, body }
  | none => throw <| IO.userError s!"no DELETE route for {path}"

private def setupTables {b : Sql.Backend} [Sql.Table b DHCustomer] [Sql.Table b DHOrder] [Sql.Table b DHGlobalItem] (db : AppFrame.Db b) : IO Unit := do
  AppFrameTests.DbHarness.resetTables db [
    Sql.Table.schema (b := b) DHCustomer,
    Sql.Table.schema (b := b) DHOrder,
    Sql.Table.schema (b := b) DHGlobalItem
  ]

private def unwrapRoute {SOut SIn : Type} (r : Except Sql.PlanError (Api.Route SOut SIn)) :
    IO (Api.Route SOut SIn) :=
  match r with
  | .ok x => pure x
  | .error e => throw <| IO.userError s!"route error: {e}"

private def buildTestRouter {b : Sql.Backend} [Sql.SqlColumn b Primitives.UuidV7] [Sql.SqlColumn b String] [Sql.SqlColumn b Int64] [Sql.SqlColumn b Bool] [Sql.SqlColumn b Std.Time.Timestamp] [Sql.SqlColumn b (List String)] (target : Sql.Dialect b) : IO (Api.Router (TestState b)) := do
  let mut r : Api.Router (TestState b) := Api.Router.empty
  r := r |>.addRoute (← unwrapRoute (deleteRoute DHOrder "/api/dh-orders" (database := .single target)))
  r := r |>.addRoute (← unwrapRoute (deleteRoute DHCustomer "/api/dh-customers" (database := .single target)))
  r := r |>.addRoute (← unwrapRoute (deleteRoute DHGlobalItem "/api/dh-global-items" (database := .single target)))
  r := r |>.addRoute (← unwrapRoute (publicDeleteRoute DHGlobalItem "/api/public/dh-global-items" (database := .single target)))
  pure r

@[test "deleteRoute populates RouteMeta with DELETE method, operationId, schemas, errors, and permissions."]
public def testDeleteRouteMetadata : IO Unit := do
  let rOrder : Api.Route (TestState .postgres) _ ← unwrapRoute (deleteRoute DHOrder "/api/dh-orders" (database := .single .postgres) (maxBatchSize := 2))
  assertEq "method" (rOrder.http?.map (·.method)) (some "DELETE")
  assertEq "operationId" rOrder.operationId "deleteDHOrder"
  assertEq "batchable" rOrder.metadata.batchable true
  assertEq "transactional" rOrder.metadata.transactional true
  assertEq "scopedPermissions" rOrder.metadata.scopedPermissions ["dhorder:delete"]
  assertTrue "bodySchema present" rOrder.metadata.bodySchema.isSome
  assertTrue "outputSchema present" rOrder.metadata.outputSchema.isSome
  assertTrue "has notFound error" (rOrder.metadata.errors.any (fun e => e.variants.any (·.code == "notFound")))
  assertTrue "has versionConflict error" (rOrder.metadata.errors.any (fun e => e.variants.any (·.code == "versionConflict")))
  assertTrue "has foreignKeyViolation error" (rOrder.metadata.errors.any (fun e => e.variants.any (·.code == "foreignKeyViolation")))

  let rGlobal : Api.Route (TestState .postgres) _ ← unwrapRoute (deleteRoute DHGlobalItem "/api/dh-global-items" (database := .single .postgres))
  assertEq "global permissions" rGlobal.metadata.permissions ["dhglobalitem:delete"]

  let router : Api.Router (TestState .postgres) :=
    Api.Router.empty
      |>.addRoute rOrder
      |>.addRoute rGlobal
  let spec ← IO.ofExcept <| AppFrame.SDK.ApiSpec.fromRouter router
  let zod := AppFrame.SDK.Zod.emitSchemasModule (reg := spec.registry)
  assertTrue "Zod emits DHOrderDelete" (zod.contains "DHOrderDeleteSchema")
  assertTrue "Zod emits DHOrderPK" (zod.contains "DHOrderPKSchema")

section
variable {b : Sql.Backend}
  [Sql.SqlColumn b Primitives.UuidV7]
  [Sql.SqlColumn b String]
  [Sql.SqlColumn b Int64]
  [Sql.SqlColumn b Bool]
  [Sql.SqlColumn b Std.Time.Timestamp]
  [Sql.SqlColumn b (List String)]

private def runHttpDeleteFlow (db : AppFrame.Db b) : IO Unit := do
  setupTables db
  let router ← buildTestRouter db.target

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

@[test db postgres "HTTP deleteRoute handles 200, 400, 403, 404, 409, and global cross-tenant override."]
public def testHttpDeleteFlowPg (db : AppFrame.Db .postgres) : IO Unit := runHttpDeleteFlow db

@[test db sqlite "HTTP deleteRoute handles 200, 400, 403, 404, 409, and global cross-tenant override."]
public def testHttpDeleteFlowSq (db : AppFrame.Db .sqlite) : IO Unit := runHttpDeleteFlow db

end

end AppFrameTests.Repository.Deleteable.Api
