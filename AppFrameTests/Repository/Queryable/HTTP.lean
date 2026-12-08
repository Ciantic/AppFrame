module

import Lean.Data.Json
import AppFrame
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.SQLx
import AppFrame.Batching
import AppFrame.Repository.Queryable.SQLx
import AppFrame.Repository.Queryable.HTTP
import AppFrame.Repository.Queryable.Permissions
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness

namespace AppFrameTests.Repository.Queryable.HTTP

open AppFrame
open AppFrame.Repository.Queryable
open AppFrame.Repository.Queryable.HTTP
open AppFrame.Repository.Queryable.Permissions
open AppFrame.UserService.Permissions
open AppFrameTests.Harness

private structure QCustomerId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure QInvoiceId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure QInvoiceRowId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure QGlobalItemId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure QPublicItemId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

@[db_order (name),
  db_query_ops id (eq, any),
  db_query_ops tenantId (eq, any),
  db_query_ops name (eq, iLike)]
private structure QCustomer where
  id : QCustomerId
  tenantId : AppFrame.UserService.TenantId
  name : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (number, total),
  db_query_ops id (eq, any),
  db_query_ops tenantId (eq, any),
  db_query_ops customerId (eq, isNull),
  db_query_ops number (eq, startsWith, iLike),
  db_query_ops total (eq, gte, lte)]
private structure QInvoice where
  id : QInvoiceId
  tenantId : AppFrame.UserService.TenantId
  customerId : Option QCustomerId := none
  number : String
  total : Int64 := 0
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (amount),
  db_query_ops id (eq, any),
  db_query_ops tenantId (eq, any),
  db_query_ops invoiceId (eq, any),
  db_query_ops amount (eq, gte, lte)]
private structure QInvoiceRow where
  id : QInvoiceRowId
  tenantId : AppFrame.UserService.TenantId
  invoiceId : QInvoiceId
  description : String
  amount : Int64 := 0
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (code),
  db_query_ops id (eq, any),
  db_query_ops code (eq, startsWith)]
private structure QGlobalItem where
  id : QGlobalItemId
  code : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (label),
  db_query_ops id (eq, any),
  db_query_ops label (eq, startsWith)]
private structure QPublicItem where
  id : QPublicItemId
  label : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_relation]
private def qInvoiceCustomerRel : Relations.Relation QInvoice QCustomer :=
  { name := "customer", cardinality := .optionalOne, includable := true,
    joinColumns := [("tenantId", "tenantId"), ("customerId", "id")] }

@[db_relation]
private def qInvoiceRowsRel : Relations.Relation QInvoice QInvoiceRow :=
  { name := "rows", cardinality := .many, includable := true,
    joinColumns := [("tenantId", "tenantId"), ("id", "invoiceId")] }

private structure QPermParentId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

private structure QPermChildId where
  value : Primitives.Uuid
  deriving DbColumn, BEq, DecidableEq

@[db_order (label),
  db_query_ops id (eq, any),
  db_query_ops tenantId (eq, any),
  db_query_ops label (eq),
  db_query_permission billing:item]
private structure QPermParent where
  id : QPermParentId
  tenantId : AppFrame.UserService.TenantId
  label : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (note),
  db_query_ops id (eq, any),
  db_query_ops tenantId (eq, any),
  db_query_ops parentId (eq, any),
  db_query_ops note (eq, iLike),
  db_query_permission billing:detail and billing:audit]
private structure QPermChild where
  id : QPermChildId
  tenantId : AppFrame.UserService.TenantId
  parentId : QPermParentId
  note : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (label),
  db_query_ops id (eq, any),
  db_query_ops tenantId (eq, any),
  db_query_ops parentId (eq, any),
  db_query_permission billing:item,
  db_query_permission billing:summary]
private structure QPermSameChild where
  id : QPermChildId
  tenantId : AppFrame.UserService.TenantId
  parentId : QPermParentId
  label : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_relation]
private def qPermParentChildrenRel : Relations.Relation QPermParent QPermChild :=
  { name := "children", cardinality := .many, includable := true,
    joinColumns := [("tenantId", "tenantId"), ("id", "parentId")] }

@[db_relation]
private def qPermParentSameChildrenRel : Relations.Relation QPermParent QPermSameChild :=
  { name := "sameChildren", cardinality := .many, includable := true,
    joinColumns := [("tenantId", "tenantId"), ("id", "parentId")] }

deriving instance Repository.Queryable.HasQueryGraph for QInvoice, QPermParent

-- 1. Default auth (tenant-scoped, auto-detected from `tenantId`)
private query_route QInvoice "/api/q-invoices" (defaultLimit := 10) (maxLimit := 25)

-- 2. Custom name, operationId, and permission override
private query_route QInvoice "/api/billing/invoices"
  (name := customInvoiceQueryRoute)
  (operationId := "listBillingInvoices")
  (permission := "billing:query")
  (batchable := false)

-- 3. Default auth on non-tenant model (global permission, no `TenantPermissionChecker` required)
private query_route QGlobalItem "/api/q-global-items"

-- 4. Explicit opt-out from auth (no `Principal` or `TenantPermissionChecker` required)
private query_route QPublicItem "/api/q-public-items" (auth := none)

-- 5. Model-level `@[db_query_permission]` replaces the default `{entity}:query`
private query_route QPermParent "/api/q-perm-parents"

-- 6. Route-level `(permission := ...)` still wins over `@[db_query_permission]`
private query_route QPermParent "/api/q-perm-parents-override"
  (name := customPermParentQueryRoute)
  (permission := "billing:override")

-- 7. Multiple `@[db_query_permission]` literals propagate to route metadata
private query_route QPermChild "/api/q-perm-children"

-- Verify compile-time minimal state requirements:
private structure NoAuthState where
  db : AppFrame.SQLx.Db
  deriving AppFrame.State.FromState

private structure GlobalOnlyState where
  db : AppFrame.SQLx.Db
  principal : Principal
  deriving AppFrame.State.FromState

private structure FullAppState where
  db : AppFrame.SQLx.Db
  auth : RequestAuthenticator
  checker : TenantChecker
  deriving AppFrame.State.Stateful

private def _checkNoAuthRouteCompiles :
    AppFrame.HTTP.Route NoAuthState (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query QPublicItem)) NoAuthState) :=
  QPublicItem.queryRoute

private def _checkGlobalRouteCompiles :
    AppFrame.HTTP.Route GlobalOnlyState (AppFrame.State.WithCtx (AppFrame.HTTP.Validated (Query QGlobalItem)) GlobalOnlyState) :=
  QGlobalItem.queryRoute

private def mkTenantId (suffix : String) : AppFrame.UserService.TenantId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

private def mkUserId (suffix : String) : AppFrame.UserService.UserId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

private def mkUuid (suffix : String) : Primitives.Uuid :=
  ⟨s!"01950000-0000-7000-8000-00000001{suffix}"⟩

@[test "Route metadata and options."]
public def testRouteMetadata : IO Unit := do
  let invRoute :
      AppFrame.HTTP.Route (AppFrame.State.WithCtx Principal FullAppState) _ :=
    QInvoice.queryRoute
  assertEq "invoice method" invRoute.method "GET"
  assertEq "invoice path" invRoute.path "/api/q-invoices"
  assertEq "invoice operationId" invRoute.metadata.operationId (some "qInvoiceQuery")
  assertEq "invoice batchable" invRoute.metadata.batchable true
  assertEq "invoice transactional" invRoute.metadata.transactional true
  assertEq "invoice tenantPermissions" invRoute.metadata.tenantPermissions ["qinvoice:query"]
  assertEq "invoice permissions" invRoute.metadata.permissions []
  assertTrue "invoice errors include invalidQuery"
    (invRoute.metadata.errors.any fun e => e.variants.any fun v => v.code == "invalidQuery")
  assertTrue "invoice errors include forbidden"
    (invRoute.metadata.errors.any fun e => e.variants.any fun v => v.code == "forbidden")

  let customRoute :
      AppFrame.HTTP.Route (AppFrame.State.WithCtx Principal FullAppState) _ :=
    customInvoiceQueryRoute
  assertEq "custom path" customRoute.path "/api/billing/invoices"
  assertEq "custom operationId" customRoute.metadata.operationId (some "listBillingInvoices")
  assertEq "custom batchable" customRoute.metadata.batchable false
  assertEq "custom tenantPermissions" customRoute.metadata.tenantPermissions ["billing:query"]

  let globalRoute :
      AppFrame.HTTP.Route GlobalOnlyState _ :=
    QGlobalItem.queryRoute
  assertEq "global operationId" globalRoute.metadata.operationId (some "qGlobalItemQuery")
  assertEq "global permissions" globalRoute.metadata.permissions ["qglobalitem:query"]
  assertEq "global tenantPermissions" globalRoute.metadata.tenantPermissions []

  let publicRoute :
      AppFrame.HTTP.Route NoAuthState _ :=
    QPublicItem.queryRoute
  assertEq "public operationId" publicRoute.metadata.operationId (some "qPublicItemQuery")
  assertEq "public permissions" publicRoute.metadata.permissions []
  assertEq "public tenantPermissions" publicRoute.metadata.tenantPermissions []
  assertTrue "public errors exclude forbidden"
    (!publicRoute.metadata.errors.any fun e => e.variants.any fun v => v.code == "forbidden")

@[test "Extract top level tenant IDs."]
public def testExtractTopLevelTenantIds : IO Unit := do
  let t1 := mkTenantId "0001"
  let t2 := mkTenantId "0002"
  let c := QInvoice.cols

  let qEq := QInvoice.query |>.filter (c.tenantId.eq t1)
  assertEq "top-level eq" (extractTopLevelTenantIds QInvoice qEq) (OwnerTenantSet.singleton t1)

  let qAny := QInvoice.query |>.filter (c.tenantId.any [t1, t2])
  assertEq "top-level any" (extractTopLevelTenantIds QInvoice qAny) (OwnerTenantSet.ofList [t1, t2])

  let qNestedAnd := QInvoice.query |>.filter (Filter.and [c.number.eq "INV-1", Filter.and [c.tenantId.eq t1]])
  assertEq "nested and" (extractTopLevelTenantIds QInvoice qNestedAnd) (OwnerTenantSet.singleton t1)

  let qOr := QInvoice.query |>.filter (Filter.or [c.tenantId.eq t1, c.number.eq "INV-1"])
  assertEq "inside or ignored" (extractTopLevelTenantIds QInvoice qOr) OwnerTenantSet.empty

  let qNone := QInvoice.query |>.filter (c.number.eq "INV-1")
  assertEq "missing tenant" (extractTopLevelTenantIds QInvoice qNone) OwnerTenantSet.empty

@[test "Collect required query permissions."]
public def testCollectRequiredPermissions : IO Unit := do
  let graph := HasQueryGraph.graph QInvoice
  let qBase := QInvoice.query
  assertEq "root only"
    (collectRequiredQueryPermissions QInvoice graph qBase)
    [AppFrame.UserService.Permission.of "qinvoice" "query"]

  let qRef := QInvoice.query |>.includeRef qInvoiceCustomerRel (select := some [QCustomer.Field.id, QCustomer.Field.name])
  assertEq "with ref include"
    (collectRequiredQueryPermissions QInvoice graph qRef)
    [AppFrame.UserService.Permission.of "qinvoice" "query",
     AppFrame.UserService.Permission.of "qcustomer" "query"]

  let qBoth := qRef |>.includeMany qInvoiceRowsRel (QInvoiceRow.query |>.select [QInvoiceRow.Field.id, QInvoiceRow.Field.amount])
  assertEq "with ref and many include"
    (collectRequiredQueryPermissions QInvoice graph qBoth)
    [AppFrame.UserService.Permission.of "qinvoice" "query",
     AppFrame.UserService.Permission.of "qcustomer" "query",
     AppFrame.UserService.Permission.of "qinvoicerow" "query"]

@[test "Model-level `@[db_query_permission]` overrides query permissions."]
public def testModelQueryPermissionOverride : IO Unit := do
  assertEq "root permission from model attribute"
    (defaultQueryPermissions QPermParent) [AppFrame.UserService.Permission.mk "billing:item"]
  assertEq "multiple permissions from single attribute"
    (defaultQueryPermissions QPermChild)
    [AppFrame.UserService.Permission.mk "billing:detail",
     AppFrame.UserService.Permission.mk "billing:audit"]
  assertEq "multiple permissions from repeated attributes"
    (defaultQueryPermissions QPermSameChild)
    [AppFrame.UserService.Permission.mk "billing:item",
     AppFrame.UserService.Permission.mk "billing:summary"]
  assertEq "model without attribute keeps default"
    (defaultQueryPermissions QInvoice) [AppFrame.UserService.Permission.of "qinvoice" "query"]

  let q := QPermParent.query |>.includeMany qPermParentChildrenRel QPermChild.query
  assertEq "include permissions from target model attribute"
    (collectRequiredQueryPermissions QPermParent (HasQueryGraph.graph QPermParent) q)
    [AppFrame.UserService.Permission.mk "billing:item",
     AppFrame.UserService.Permission.mk "billing:detail",
     AppFrame.UserService.Permission.mk "billing:audit"]

  let qSame := QPermParent.query |>.includeMany qPermParentSameChildrenRel QPermSameChild.query
  assertEq "shared model permission deduplicates across include"
    (collectRequiredQueryPermissions QPermParent (HasQueryGraph.graph QPermParent) qSame)
    [AppFrame.UserService.Permission.mk "billing:item",
     AppFrame.UserService.Permission.mk "billing:summary"]

  let route : AppFrame.HTTP.Route (AppFrame.State.WithCtx Principal FullAppState) _ :=
    QPermParent.queryRoute
  assertEq "route metadata uses model attribute"
    route.metadata.tenantPermissions ["billing:item"]

  let multiRoute : AppFrame.HTTP.Route (AppFrame.State.WithCtx Principal FullAppState) _ :=
    QPermChild.queryRoute
  assertEq "route metadata includes all model permissions"
    multiRoute.metadata.tenantPermissions ["billing:detail", "billing:audit"]

  let overrideRoute : AppFrame.HTTP.Route (AppFrame.State.WithCtx Principal FullAppState) _ :=
    customPermParentQueryRoute
  assertEq "route-level permission wins over model attribute"
    overrideRoute.metadata.tenantPermissions ["billing:override"]

@[test "Decode request query wire format and limits."]
public def testDecodeRequestQuery : IO Unit := do
  let graph := HasQueryGraph.graph QInvoice
  let limits : QueryLimits := { defaultLimit := 10, maxLimit := 25 }

  -- Omitted ?q=
  match decodeRequestQuery QInvoice { method := "GET", path := "/api/q-invoices", query := "" } graph limits with
  | .ok q => assertEq "omitted q decodes empty" q QInvoice.query
  | .error e => throw <| IO.userError s!"expected ok for empty query, got: {e}"

  -- Raw JSON ?q={...}
  let rawReq : AppFrame.HTTP.Request := {
    method := "GET"
    path := "/api/q-invoices"
    query := "q=%7B%22limit%22%3A5%7D"
  }
  match decodeRequestQuery QInvoice rawReq graph limits with
  | .ok q => assertEq "raw json limit" q.raw.limit (some 5)
  | .error e => throw <| IO.userError s!"expected ok for raw json, got: {e}"

  -- Base64Url JSON: {"limit":7} -> eyJsaW1pdCI6N30
  let b64Req : AppFrame.HTTP.Request := {
    method := "GET"
    path := "/api/q-invoices"
    query := "q=eyJsaW1pdCI6N30"
  }
  match decodeRequestQuery QInvoice b64Req graph limits with
  | .ok q => assertEq "base64 limit" q.raw.limit (some 7)
  | .error e => throw <| IO.userError s!"expected ok for base64, got: {e}"

  -- Limit exceeding maxLimit
  let overLimitReq : AppFrame.HTTP.Request := {
    method := "GET"
    path := "/api/q-invoices"
    query := "q=%7B%22limit%22%3A99%7D"
  }
  match decodeRequestQuery QInvoice overLimitReq graph limits with
  | .ok _ => throw <| IO.userError "expected error for limit > maxLimit"
  | .error _ => pure ()

  -- Unknown include
  let badIncReq : AppFrame.HTTP.Request := {
    method := "GET"
    path := "/api/q-invoices"
    query := "q=%7B%22include%22%3A%7B%22unknown%22%3A%7B%7D%7D%7D"
  }
  match decodeRequestQuery QInvoice badIncReq graph limits with
  | .ok _ => throw <| IO.userError "expected error for unknown include"
  | .error _ => pure ()

private def findRouteHandler {S : Type} (router : AppFrame.HTTP.Router S) (method path : String) :
    IO (AppFrame.HTTP.Handler S) := do
  match router.routes.find? (fun r => r.method == method && r.path == path) with
  | some r => pure r.toHandler
  | none => throw <| IO.userError s!"route not found: {method} {path}"

@[http_route post "/api/q-public-items/create"]
private def createPublicItem (db : AppFrame.SQLx.Db) (item : QPublicItem) : IO QPublicItem := do
  let _ ← db.execute
    "INSERT INTO \"q_public_items\" (\"id\", \"label\") VALUES ($1, $2)"
    #[item.id, item.label]
  pure item

@[test db "Derived query routes end to end."]
public def testQueryRoutesDb (db : AppFrame.SQLx.Db) : IO Unit := do
  let schemaRows ← db.query "SELECT current_schema()::text AS schema"
  let schema :=
    match schemaRows[0]? with
    | some row => (row.get "schema" : Except String String) |>.toOption |>.getD "public"
    | none => "public"
  let schemas : List Postgres.TableSchema :=
    (AppFrame.UserService.postgresSchema ++ [
      Postgres.Table.schema QCustomer,
      Postgres.Table.schema QInvoice,
      Postgres.Table.schema QInvoiceRow,
      Postgres.Table.schema QGlobalItem,
      Postgres.Table.schema QPublicItem
    ]).map fun t => { t with schemaName := schema }
  for stmt in Postgres.Ddl.emitSchemaStatements schemas do
    let _ ← db.execute stmt
  for tbl in ["q_invoice_rows", "q_invoices", "q_customers", "q_global_items", "q_public_items", "memberships", "users", "tenants"] do
    let _ ← db.execute s!"DELETE FROM \"{tbl}\""

  let t1 := mkTenantId "0001"
  let t2 := mkTenantId "0002"
  let cust1 : QCustomerId := ⟨mkUuid "0001"⟩
  let inv1 : QInvoiceId := ⟨mkUuid "0011"⟩
  let inv2 : QInvoiceId := ⟨mkUuid "0012"⟩
  let row1 : QInvoiceRowId := ⟨mkUuid "0021"⟩
  let gItem1 : QGlobalItemId := ⟨mkUuid "0031"⟩
  let pItem1 : QPublicItemId := ⟨mkUuid "0041"⟩

  let _ ← db.execute
    "INSERT INTO \"tenants\" (\"id\", \"name\") VALUES ($1, $2), ($3, $4)"
    #[t1, "Tenant One", t2, "Tenant Two"]
  let _ ← db.execute
    "INSERT INTO \"q_customers\" (\"id\", \"tenantId\", \"name\") VALUES ($1, $2, $3)"
    #[cust1, t1, "Acme Corp"]
  let _ ← db.execute
    "INSERT INTO \"q_invoices\" (\"id\", \"tenantId\", \"customerId\", \"number\", \"total\") VALUES ($1, $2, $3, $4, $5), ($6, $7, NULL, $8, $9)"
    #[inv1, t1, cust1, "INV-1", (100 : Int64), inv2, t2, "INV-2", (200 : Int64)]
  let _ ← db.execute
    "INSERT INTO \"q_invoice_rows\" (\"id\", \"tenantId\", \"invoiceId\", \"description\", \"amount\") VALUES ($1, $2, $3, $4, $5)"
    #[row1, t1, inv1, "Consulting", (100 : Int64)]
  let _ ← db.execute
    "INSERT INTO \"q_global_items\" (\"id\", \"code\") VALUES ($1, $2)"
    #[gItem1, "GLOBAL-1"]
  let _ ← db.execute
    "INSERT INTO \"q_public_items\" (\"id\", \"label\") VALUES ($1, $2)"
    #[pItem1, "PUBLIC-1"]

  let pInv := AppFrame.UserService.Permission.of "qinvoice" "query"
  let pCust := AppFrame.UserService.Permission.of "qcustomer" "query"
  let pRow := AppFrame.UserService.Permission.of "qinvoicerow" "query"
  let pGlobal := AppFrame.UserService.Permission.of "qglobalitem" "query"

  let admin : Principal := {
    userId := mkUserId "0010"
    userName := some "admin"
    permissions := #[pInv, pCust, pRow, pGlobal]
  }
  let tenantOnlyUser : Principal := {
    userId := mkUserId "0020"
    userName := some "bob"
    permissions := #[]
  }
  let tenantWithRowsUser : Principal := {
    userId := mkUserId "0030"
    userName := some "carol"
    permissions := #[]
  }
  let _ ← db.execute
    "INSERT INTO \"users\" (\"id\", \"userName\") VALUES ($1, $2), ($3, $4), ($5, $6)"
    #[admin.userId, "admin", tenantOnlyUser.userId, "bob", tenantWithRowsUser.userId, "carol"]
  let _ ← db.execute
    "INSERT INTO \"memberships\" (\"userId\", \"tenantId\", \"permissions\") VALUES ($1, $2, $3), ($4, $5, $6)"
    #[tenantOnlyUser.userId, t1, #[pInv], tenantWithRowsUser.userId, t1, #[pInv, pRow]]

  let lookupUser : String → IO (Option Principal)
    | "admin" => pure (some admin)
    | "bob" => pure (some tenantOnlyUser)
    | "carol" => pure (some tenantWithRowsUser)
    | _ => pure none

  let state : FullAppState := {
    db := db
    auth := devHeaderAuthenticator lookupUser
    checker := membershipTenantChecker db
  }

  let authed := AppFrame.HTTP.Router.empty
    |>.addRoute QInvoice.queryRoute
    |>.addRoute QGlobalItem.queryRoute

  let router := AppFrame.HTTP.Router.empty
    |>.addRoute QPublicItem.queryRoute
    |>.addRoute createPublicItem.route
    |>.scope authenticate authed

  let invHandler ← findRouteHandler router "GET" "/api/q-invoices"
  let globalHandler ← findRouteHandler router "GET" "/api/q-global-items"
  let publicHandler ← findRouteHandler router "GET" "/api/q-public-items"

  -- 1. Unauthenticated -> 401
  let resUnauth ← invHandler state { method := "GET", path := "/api/q-invoices" }
  assertEq "unauth 401" resUnauth.status 401

  -- 2. Invalid ?q= -> 400
  let resBadQ ← invHandler state {
    method := "GET"
    path := "/api/q-invoices"
    headers := #[("x-user", "admin")]
    query := "q=not-valid-base64!!!"
  }
  assertEq "invalid q 400" resBadQ.status 400

  -- 3. Tenant user without tenantId filter -> 403
  let resMissingTenant ← invHandler state {
    method := "GET"
    path := "/api/q-invoices"
    headers := #[("x-user", "bob")]
  }
  assertEq "missing tenantId 403" resMissingTenant.status 403

  -- 4. Tenant user with tenantId inside `or` -> 403
  let orPayload := s!"\{\"filters\":\{\"or\":[\{\"tenantId\":\"{t1}\"},\{\"number\":\"INV-1\"}]}}"
  let resOrTenant ← invHandler state {
    method := "GET"
    path := "/api/q-invoices"
    headers := #[("x-user", "bob")]
    query := s!"q={orPayload}"
  }
  assertEq "or tenantId 403" resOrTenant.status 403

  -- 5. Tenant user querying another tenant -> 403
  let t2Payload := s!"\{\"filters\":\{\"tenantId\":\"{t2}\"}}"
  let resOtherTenant ← invHandler state {
    method := "GET"
    path := "/api/q-invoices"
    headers := #[("x-user", "bob")]
    query := s!"q={t2Payload}"
  }
  assertEq "other tenant 403" resOtherTenant.status 403

  -- 6. Tenant user querying own tenant -> 200 with 1 invoice
  let t1Payload := s!"\{\"select\":[\"id\",\"number\"],\"filters\":\{\"tenantId\":\"{t1}\"}}"
  let resOwnTenant ← invHandler state {
    method := "GET"
    path := "/api/q-invoices"
    headers := #[("x-user", "bob")]
    query := s!"q={t1Payload}"
  }
  assertEq "own tenant 200" resOwnTenant.status 200
  let parsedOwn ← IO.ofExcept <| (Lean.Json.parse resOwnTenant.body).mapError IO.userError
  match parsedOwn with
  | .arr items =>
    assertEq "own tenant count" items.size 1
    assertEq "own tenant number" (items[0]!.getObjValAs? String "number" |>.toOption) (some "INV-1")
  | other => throw <| IO.userError s!"expected JSON array, got {other.compress}"

  -- 7. Tenant user including rows WITHOUT qinvoicerow:query -> 403
  let incRowsPayload :=
    s!"\{\"select\":[\"id\",\"number\"],\"filters\":\{\"tenantId\":\"{t1}\"},\"include\":\{\"rows\":\{\"select\":[\"description\",\"amount\"]}}}"
  let resNoRowPerm ← invHandler state {
    method := "GET"
    path := "/api/q-invoices"
    headers := #[("x-user", "bob")]
    query := s!"q={incRowsPayload}"
  }
  assertEq "include without target perm 403" resNoRowPerm.status 403

  -- 8. Tenant user WITH qinvoicerow:query -> 200 with stitched rows
  let resWithRowPerm ← invHandler state {
    method := "GET"
    path := "/api/q-invoices"
    headers := #[("x-user", "carol")]
    query := s!"q={incRowsPayload}"
  }
  assertEq "include with target perm 200" resWithRowPerm.status 200
  let parsedWithRows ← IO.ofExcept <| (Lean.Json.parse resWithRowPerm.body).mapError IO.userError
  match parsedWithRows with
  | .arr items =>
    assertEq "carol invoice count" items.size 1
    match items[0]!.getObjVal? "rows" with
    | .ok (.arr rows) =>
      assertEq "carol stitched rows count" rows.size 1
      assertEq "carol row description" (rows[0]!.getObjValAs? String "description" |>.toOption) (some "Consulting")
    | .ok other => throw <| IO.userError s!"expected rows array, got {other.compress}"
    | .error e => throw <| IO.userError s!"expected rows field: {e}"
  | other => throw <| IO.userError s!"expected JSON array, got {other.compress}"

  -- 9. Global admin querying cross-tenant with customer ref include -> 200 with 2 invoices
  let adminPayload :=
    "{\"select\":[\"id\",\"number\"],\"include\":{\"customer\":{\"select\":[\"name\"]}},\"orderBy\":[\"number asc\"]}"
  let resAdmin ← invHandler state {
    method := "GET"
    path := "/api/q-invoices"
    headers := #[("x-user", "admin")]
    query := s!"q={adminPayload}"
  }
  assertEq "admin cross-tenant 200" resAdmin.status 200
  let parsedAdmin ← IO.ofExcept <| (Lean.Json.parse resAdmin.body).mapError IO.userError
  match parsedAdmin with
  | .arr items =>
    assertEq "admin invoice count" items.size 2
    match items[0]!.getObjVal? "customer" with
    | .ok custObj =>
      assertEq "admin customer name" (custObj.getObjValAs? String "name" |>.toOption) (some "Acme Corp")
    | .error e => throw <| IO.userError s!"expected customer object: {e}"
  | other => throw <| IO.userError s!"expected JSON array, got {other.compress}"

  -- 10. Non-tenant global model: bob -> 403, admin -> 200
  let resGlobalDenied ← globalHandler state {
    method := "GET"
    path := "/api/q-global-items"
    headers := #[("x-user", "bob")]
  }
  assertEq "global model denied 403" resGlobalDenied.status 403

  let resGlobalOk ← globalHandler state {
    method := "GET"
    path := "/api/q-global-items"
    headers := #[("x-user", "admin")]
  }
  assertEq "global model ok 200" resGlobalOk.status 200

  -- 11. Opt-out public query route: no auth header -> 200
  let resPublic ← publicHandler state {
    method := "GET"
    path := "/api/q-public-items"
  }
  assertEq "public route 200" resPublic.status 200

  -- 12. Batch transaction integration: insert + derived query route in one transaction (read-your-writes)
  let batchedRouter ← router.withBatching "/api/batch"
  let batchHandler ← findRouteHandler batchedRouter "POST" "/api/batch"
  let pItem2 : QPublicItemId := ⟨mkUuid "0042"⟩
  let batchBody := Lean.Json.arr #[
    Lean.Json.mkObj [
      ("kind", Lean.Json.str "transaction"),
      ("id", Lean.Json.str "tx1"),
      ("operations", Lean.Json.arr #[
        Lean.Json.mkObj [
          ("kind", Lean.Json.str "request"),
          ("id", Lean.Json.str "ins"),
          ("operationId", Lean.Json.str "createPublicItem"),
          ("body", Lean.toJson ({ id := pItem2, label := "BATCH-ITEM" } : QPublicItem))
        ],
        Lean.Json.mkObj [
          ("kind", Lean.Json.str "request"),
          ("id", Lean.Json.str "qry"),
          ("operationId", Lean.Json.str "qPublicItemQuery"),
          ("query", Lean.Json.str "q={\"filters\":{\"label\":\"BATCH-ITEM\"}}")
        ]
      ])
    ]
  ]
  let resBatch ← batchHandler state {
    method := "POST"
    path := "/api/batch"
    body := batchBody.compress
  }
  assertEq "batch 200" resBatch.status 200
  let parsedBatch ← IO.ofExcept <| (Lean.Json.parse resBatch.body).mapError IO.userError
  match parsedBatch with
  | .arr txResults =>
    let txRes := txResults[0]!
    assertEq "batch tx committed" (txRes.getObjValAs? Bool "committed" |>.toOption) (some true)
    match txRes.getObjVal? "results" with
    | .ok (.arr ops) =>
      assertEq "batch query status" (ops[1]!.getObjValAs? Nat "status" |>.toOption) (some 200)
      match ops[1]!.getObjVal? "body" with
      | .ok (.arr rows) =>
        assertEq "batch query saw inserted row" rows.size 1
        assertEq "batch query row label" (rows[0]!.getObjValAs? String "label" |>.toOption) (some "BATCH-ITEM")
      | .ok other => throw <| IO.userError s!"expected batch query array body, got {other.compress}"
      | .error e => throw <| IO.userError s!"expected batch query body: {e}"
    | .ok other => throw <| IO.userError s!"expected batch results array, got {other.compress}"
    | .error e => throw <| IO.userError s!"expected batch results: {e}"
  | other => throw <| IO.userError s!"expected batch array, got {other.compress}"

@[db_order (invoiceCount, tiebreaker := [tenantId]),
  db_query_ops tenantId (eq, any),
  db_query_ops invoiceCount (eq, gte),
  db_subquery r#"
    SELECT "tenantId", COUNT(*) AS "invoiceCount"
    FROM "q_invoices"
    GROUP BY "tenantId"
  "#]
private structure QSubquerySummary where
  tenantId : AppFrame.UserService.TenantId
  invoiceCount : Int64 := 0
  deriving AppFrame.Payload, DbQueryable, BEq, Repr

query_route QSubquerySummary "/api/q-subquery-summaries"

@[test "Subquery query_route metadata and tenant auth."]
public def testSubqueryQueryRoute : IO Unit := do
  let route : AppFrame.HTTP.Route (AppFrame.State.WithCtx Principal FullAppState) _ :=
    QSubquerySummary.queryRoute
  assertEq "subquery route path" route.path "/api/q-subquery-summaries"
  assertEq "subquery operationId" route.metadata.operationId (some "qSubquerySummaryQuery")
  assertEq "subquery tenantPermissions" route.metadata.tenantPermissions ["qsubquerysummary:query"]
  let spec := buildQueryRouteSpec QSubquerySummary (OptQueryGraph.graph QSubquerySummary)
  assertEq "spec rootEntity" spec.rootEntity "QSubquerySummary"

end AppFrameTests.Repository.Queryable.HTTP
