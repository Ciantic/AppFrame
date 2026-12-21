module

import Lean.Data.Json
import AppFrame
import AppFrame.State
import AppFrame.HTTP
public import AppFrame.Db
import AppFrame.Postgres
import AppFrame.Sqlite.Target
import AppFrame.Batching
import AppFrame.Repository.Queryable.Db
import AppFrame.Repository.Queryable.Api
import AppFrame.Repository.Insertable.Db
import AppFrame.UserService
import AppFrame.UserService.Permissions
public import AppFrameTests.Harness
import AppFrameTests.DbHarness

namespace AppFrameTests.Repository.Queryable.Api

open AppFrame
open AppFrame.Repository (QueryAuthContext QueryAuthorizer)
open AppFrame.Repository.Queryable
open AppFrame.Repository.Queryable.Api
open AppFrame.UserService.Permissions
open AppFrameTests.Harness

private structure QCustomerId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure QInvoiceId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure QInvoiceRowId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure QGlobalItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure QPublicItemId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_write_guard (tenantId),
  db_order (name),
  db_query_ops {
    id, tenantId : (eq, any),
    name : (eq, iLike)
  }]
private structure QCustomer where
  id : QCustomerId
  tenantId : AppFrame.UserService.TenantId
  name : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_write_guard (tenantId),
  db_order (number, total),
  db_query_ops {
    id, tenantId : (eq, any),
    customerId : (eq, isNull),
    number : (eq, startsWith, iLike),
    total : (eq, gte, lte)
  }]
private structure QInvoice where
  id : QInvoiceId
  tenantId : AppFrame.UserService.TenantId
  customerId : Option QCustomerId := none
  number : String
  total : Int64 := 0
  deriving DbTable, DbQueryable, BEq, Repr

@[db_write_guard (tenantId),
  db_order (amount),
  db_query_ops {
    id, tenantId, invoiceId : (eq, any),
    amount : (eq, gte, lte)
  }]
private structure QInvoiceRow where
  id : QInvoiceRowId
  tenantId : AppFrame.UserService.TenantId
  invoiceId : QInvoiceId
  description : String
  amount : Int64 := 0
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (code),
  db_query_ops {
    id : (eq, any),
    code : (eq, startsWith)
  }]
private structure QGlobalItem where
  id : QGlobalItemId
  code : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_order (label),
  db_query_ops {
    id : (eq, any),
    label : (eq, startsWith)
  }]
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
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

private structure QPermChildId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq

@[db_write_guard (tenantId),
  db_order (label),
  db_query_ops {
    id, tenantId : (eq, any),
    label : (eq)
  },
  db_query_permission billing:item]
private structure QPermParent where
  id : QPermParentId
  tenantId : AppFrame.UserService.TenantId
  label : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_write_guard (tenantId),
  db_order (note),
  db_query_ops {
    id, tenantId, parentId : (eq, any),
    note : (eq, iLike)
  },
  db_query_permission billing:detail and billing:audit]
private structure QPermChild where
  id : QPermChildId
  tenantId : AppFrame.UserService.TenantId
  parentId : QPermParentId
  note : String
  deriving DbTable, DbQueryable, BEq, Repr

@[db_write_guard (tenantId),
  db_order (label),
  db_query_ops { id, tenantId, parentId : (eq, any) },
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

-- Verify compile-time minimal state requirements:
private structure NoAuthState where
  db : AppFrame.Db
  deriving AppFrame.State.FromState

private structure GlobalOnlyState where
  db : AppFrame.Db
  principal : Principal
  deriving AppFrame.State.FromState

private structure FullAppState where
  db : AppFrame.Db
  auth : RequestAuthenticator
  checker : PermissionChecker
  deriving AppFrame.State.Stateful

private instance : AppFrame.DatabaseState FullAppState := .single _

private def _checkNoAuthRouteCompiles :
    Except Sql.PlanError (AppFrame.Api.Route NoAuthState (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query QPublicItem)) NoAuthState)) :=
  publicQueryRoute QPublicItem "/api/q-public-items" (database := .single .postgres)

private def _checkGlobalRouteCompiles :
    Except Sql.PlanError (AppFrame.Api.Route GlobalOnlyState (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query QGlobalItem)) GlobalOnlyState)) :=
  queryRoute QGlobalItem "/api/q-global-items" (database := .single .postgres)

private def _checkExplicitGlobalOnTenantCompiles :
    Except Sql.PlanError (AppFrame.Api.Route GlobalOnlyState (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query QInvoice)) GlobalOnlyState)) :=
  globalQueryRoute QInvoice "/api/global-invoices" (database := .single .postgres)

private def _checkExplicitTenantRouteCompiles :
    Except Sql.PlanError (AppFrame.Api.Route (AppFrame.State.WithCtx Principal FullAppState)
      (AppFrame.State.WithCtx (AppFrame.Api.Validated (Query QInvoice)) (AppFrame.State.WithCtx Principal FullAppState))) :=
  tenantQueryRoute QInvoice "/api/tenant-invoices" (database := .single .postgres)

private def unwrapRoute {SOut SIn : Type} (r : Except Sql.PlanError (Api.Route SOut SIn)) :
    IO (Api.Route SOut SIn) :=
  match r with
  | .ok x => pure x
  | .error e => throw <| IO.userError s!"route error: {e}"

private def mkTenantId (suffix : String) : AppFrame.UserService.TenantId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

private def mkUserId (suffix : String) : AppFrame.UserService.UserId :=
  ⟨⟨s!"01950000-0000-7000-8000-00000000{suffix}"⟩⟩

private def mkUuid (suffix : String) : Primitives.UuidV7 :=
  ⟨s!"01950000-0000-7000-8000-00000001{suffix}"⟩

@[test "Route metadata and options."]
public def testRouteMetadata : IO Unit := do
  let invRoute :
      AppFrame.Api.Route (AppFrame.State.WithCtx Principal FullAppState) _ ←
    unwrapRoute (queryRoute QInvoice "/api/q-invoices" (database := .single .postgres) (defaultLimit := 10) (maxLimit := 25))
  assertEq "invoice method" (invRoute.http?.map (·.method)) (some "GET")
  assertEq "invoice path" (invRoute.http?.map (·.path)) (some "/api/q-invoices")
  assertEq "invoice operationId" invRoute.operationId "queryQInvoice"
  assertEq "invoice batchable" invRoute.metadata.batchable true
  assertEq "invoice transactional" invRoute.metadata.transactional true
  assertEq "invoice scopedPermissions" invRoute.metadata.scopedPermissions ["qinvoice:query"]
  assertEq "invoice permissions" invRoute.metadata.permissions []
  assertTrue "invoice errors include invalidQuery"
    (invRoute.metadata.errors.any fun e => e.variants.any fun v => v.code == "invalidQuery")
  assertTrue "invoice errors include forbidden"
    (invRoute.metadata.errors.any fun e => e.variants.any fun v => v.code == "forbidden")

  let customRoute :
      AppFrame.Api.Route (AppFrame.State.WithCtx Principal FullAppState) _ ←
    unwrapRoute (tenantQueryRoute QInvoice "/api/billing/invoices" (database := .single .postgres)
      (operationId := some "listBillingInvoices")
      (batchable := false)
      (permission := some (AppFrame.UserService.Permission.of "billing" "query")))
  assertEq "custom path" (customRoute.http?.map (·.path)) (some "/api/billing/invoices")
  assertEq "custom operationId" customRoute.operationId "listBillingInvoices"
  assertEq "custom batchable" customRoute.metadata.batchable false
  assertEq "custom scopedPermissions" customRoute.metadata.scopedPermissions ["billing:query"]

  let globalRoute :
      AppFrame.Api.Route GlobalOnlyState _ ←
    unwrapRoute (queryRoute QGlobalItem "/api/q-global-items" (database := .single .postgres))
  assertEq "global operationId" globalRoute.operationId "queryQGlobalItem"
  assertEq "global permissions" globalRoute.metadata.permissions ["qglobalitem:query"]
  assertEq "global scopedPermissions" globalRoute.metadata.scopedPermissions []

  let publicRoute :
      AppFrame.Api.Route NoAuthState _ ←
    unwrapRoute (publicQueryRoute QPublicItem "/api/q-public-items" (database := .single .postgres))
  assertEq "public operationId" publicRoute.operationId "queryQPublicItem"
  assertEq "public permissions" publicRoute.metadata.permissions []
  assertEq "public scopedPermissions" publicRoute.metadata.scopedPermissions []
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
  assertEq "inside or cannot establish ownership" (extractTopLevelTenantIds QInvoice qOr) OwnerTenantSet.empty

  let qMixed := qOr |>.filter (c.tenantId.eq t1)
  assertEq "guard under or invalidates scoped authorization" (extractTopLevelTenantIds QInvoice qMixed) OwnerTenantSet.empty

  let qNone := QInvoice.query |>.filter (c.number.eq "INV-1")
  assertEq "missing tenant" (extractTopLevelTenantIds QInvoice qNone) OwnerTenantSet.empty

private structure IncludeState where
  principal : Principal
  checker : PermissionChecker
  deriving AppFrame.State.FromState

@[test "Scoped includes require every join to preserve the root guard."]
public def testIncludeScope : IO Unit := do
  let tid := mkTenantId "0001"
  let state : IncludeState := {
    principal := { subject := .user (mkUserId "0002") }
    checker := PermissionChecker.ofTenant fun _ tenant _ => pure (tenant == tid)
  }
  let rel := { qInvoiceRowsRel with joinColumns := [("id", "invoiceId")] }
  let q := QInvoice.query |>.filter (QInvoice.cols.tenantId.eq tid) |>.includeMany rel QInvoiceRow.query
  let graph := QueryGraph.empty |>.addEdge rel
  let ctx : QueryAuthContext QInvoice := { query := q, graph, limits := {} }
  assertTrue "tenant grants alone cannot cross a missing guard"
    (!(← QueryAuthorizer.authorize state ctx).isOk)
  let elevated := { state with principal := { state.principal with
    permissions := #[AppFrame.UserService.Permission.of "qinvoicerow" "query"] } }
  assertTrue "global child permission covers a missing guard"
    (← QueryAuthorizer.authorize elevated ctx).isOk
  assertTrue "unknown include fails closed"
    (!(← QueryAuthorizer.authorize elevated { ctx with graph := QueryGraph.empty }).isOk)
  assertTrue "matching guard preserves scope"
    (← QueryAuthorizer.authorize state { ctx with graph := HasQueryGraph.graph QInvoice }).isOk

  let back : Relations.Relation QInvoiceRow QCustomer := {
    name := "detail", cardinality := .many, includable := true
    joinColumns := [("tenantId", "tenantId")]
  }
  let nested := QInvoice.query |>.filter (QInvoice.cols.tenantId.eq tid)
    |>.includeMany rel (QInvoiceRow.query |>.includeMany back QCustomer.query)
  let nestedCtx := { ctx with query := nested, graph := graph.addEdge back }
  assertTrue "a descendant cannot recover a lost root guard"
    (!(← QueryAuthorizer.authorize elevated nestedCtx).isOk)

@[test "Collect required query permissions."]
public def testCollectRequiredPermissions : IO Unit := do
  let graph := HasQueryGraph.graph QInvoice
  let qBase := QInvoice.query
  assertEq "root only"
    (collectRequiredQueryPermissions QInvoice graph qBase)
    (some [AppFrame.UserService.Permission.of "qinvoice" "query"])

  let qRef := QInvoice.query |>.includeRef qInvoiceCustomerRel (select := some [QCustomer.Field.id, QCustomer.Field.name])
  assertEq "with ref include"
    (collectRequiredQueryPermissions QInvoice graph qRef)
    (some [AppFrame.UserService.Permission.of "qinvoice" "query",
     AppFrame.UserService.Permission.of "qcustomer" "query"])

  let qBoth := qRef |>.includeMany qInvoiceRowsRel (QInvoiceRow.query |>.select [QInvoiceRow.Field.id, QInvoiceRow.Field.amount])
  assertEq "with ref and many include"
    (collectRequiredQueryPermissions QInvoice graph qBoth)
    (some [AppFrame.UserService.Permission.of "qinvoice" "query",
     AppFrame.UserService.Permission.of "qcustomer" "query",
     AppFrame.UserService.Permission.of "qinvoicerow" "query"])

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
    (some [AppFrame.UserService.Permission.mk "billing:item",
     AppFrame.UserService.Permission.mk "billing:detail",
     AppFrame.UserService.Permission.mk "billing:audit"])

  let qSame := QPermParent.query |>.includeMany qPermParentSameChildrenRel QPermSameChild.query
  assertEq "shared model permission deduplicates across include"
    (collectRequiredQueryPermissions QPermParent (HasQueryGraph.graph QPermParent) qSame)
    (some [AppFrame.UserService.Permission.mk "billing:item",
     AppFrame.UserService.Permission.mk "billing:summary"])

  let route : AppFrame.Api.Route (AppFrame.State.WithCtx Principal FullAppState) _ ←
    unwrapRoute (queryRoute QPermParent "/api/q-perm-parents" (database := .single .postgres))
  assertEq "route metadata uses model attribute"
    route.metadata.scopedPermissions ["billing:item"]

  let multiRoute : AppFrame.Api.Route (AppFrame.State.WithCtx Principal FullAppState) _ ←
    unwrapRoute (queryRoute QPermChild "/api/q-perm-children" (database := .single .postgres))
  assertEq "route metadata includes all model permissions"
    multiRoute.metadata.scopedPermissions ["billing:detail", "billing:audit"]

  let overrideRoute : AppFrame.Api.Route (AppFrame.State.WithCtx Principal FullAppState) _ ←
    unwrapRoute (tenantQueryRoute QPermParent "/api/q-perm-parents-override" (database := .single .postgres)
      (permission := some (AppFrame.UserService.Permission.of "billing" "override")))
  assertEq "route-level permission wins over model attribute"
    overrideRoute.metadata.scopedPermissions ["billing:override"]

@[test "Decode request query wire format and limits."]
public def testDecodeRequestQuery : IO Unit := do
  let graph := HasQueryGraph.graph QInvoice
  let limits : QueryLimits := { defaultLimit := 10, maxLimit := 25 }

  -- Omitted ?q=
  match decodeRequestQuery QInvoice {} graph limits with
  | .ok q => assertEq "omitted q decodes empty" q QInvoice.query
  | .error e => throw <| IO.userError s!"expected ok for empty query, got: {e}"

  -- Raw JSON ?q={...}
  let rawReq : AppFrame.Api.Request := {
    query := #[("q", "{\"limit\":5}")]
  }
  match decodeRequestQuery QInvoice rawReq graph limits with
  | .ok q => assertEq "raw json limit" q.raw.limit (some 5)
  | .error e => throw <| IO.userError s!"expected ok for raw json, got: {e}"

  -- Base64Url JSON: {"limit":7} -> eyJsaW1pdCI6N30
  let b64Req : AppFrame.Api.Request := {
    query := #[("q", "eyJsaW1pdCI6N30")]
  }
  match decodeRequestQuery QInvoice b64Req graph limits with
  | .ok q => assertEq "base64 limit" q.raw.limit (some 7)
  | .error e => throw <| IO.userError s!"expected ok for base64, got: {e}"

  -- Limit exceeding maxLimit
  let overLimitReq : AppFrame.Api.Request := {
    query := #[("q", "{\"limit\":99}")]
  }
  match decodeRequestQuery QInvoice overLimitReq graph limits with
  | .ok _ => throw <| IO.userError "expected error for limit > maxLimit"
  | .error _ => pure ()

  -- Unknown include
  let badIncReq : AppFrame.Api.Request := {
    query := #[("q", "{\"include\":{\"unknown\":{}}}")]
  }
  match decodeRequestQuery QInvoice badIncReq graph limits with
  | .ok _ => throw <| IO.userError "expected error for unknown include"
  | .error _ => pure ()

private def findRouteHandler {S : Type} (router : AppFrame.Api.Router S) (method path : String) :
    IO (AppFrame.HTTP.Handler S) := do
  match router.toHttpEndpoints.find? (fun e => e.method == method && e.path == path) with
  | some ep => pure ep.handler
  | none => throw <| IO.userError s!"route not found: {method} {path}"

@[http_route post "/api/q-public-items/create"]
private def createPublicItem (db : AppFrame.Db) (item : QPublicItem) : IO QPublicItem := do
  let _ ← db.execute
    "INSERT INTO \"q_public_items\" (\"id\", \"label\") VALUES ($1, $2)"
    #[item.id, item.label]
  pure item

@[test db "Derived query routes end to end."]
public def testQueryRoutesDb (db : AppFrame.Db) : IO Unit := do
  let schemas : List Sql.TableSchema :=
    AppFrame.UserService.schema.tables ++ [
      Sql.Table.schema QCustomer,
      Sql.Table.schema QInvoice,
      Sql.Table.schema QInvoiceRow,
      Sql.Table.schema QGlobalItem,
      Sql.Table.schema QPublicItem
    ]
  AppFrameTests.DbHarness.resetTables db schemas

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

  let adminId := mkUserId "0010"
  let bobId := mkUserId "0020"
  let carolId := mkUserId "0030"
  let admin : Principal := {
    subject := .user adminId (some "admin")
    permissions := #[pInv, pCust, pRow, pGlobal]
  }
  let tenantOnlyUser : Principal := {
    subject := .user bobId (some "bob")
    permissions := #[]
  }
  let tenantWithRowsUser : Principal := {
    subject := .user carolId (some "carol")
    permissions := #[]
  }
  let _ ← db.insert (M := AppFrame.UserService.User)
    #[{ id := .present adminId, userName := "admin" },
      { id := .present bobId, userName := "bob" },
      { id := .present carolId, userName := "carol" }]
  let _ ← db.insert (M := AppFrame.UserService.Membership)
    #[{ userId := bobId, tenantId := t1, permissions := [pInv] },
      { userId := carolId, tenantId := t1, permissions := [pInv, pRow] }]

  let lookupUser : String → IO (Option Principal)
    | "admin" => pure (some admin)
    | "bob" => pure (some tenantOnlyUser)
    | "carol" => pure (some tenantWithRowsUser)
    | _ => pure none

  let state : FullAppState := {
    db := db
    auth := devHeaderAuthenticator lookupUser
    checker := membershipPermissionChecker db
  }

  let authed := AppFrame.Api.Router.empty
    |>.addRoute (← unwrapRoute (queryRoute QInvoice "/api/q-invoices" (database := .single db.target) (defaultLimit := 10) (maxLimit := 25)))
    |>.addRoute (← unwrapRoute (queryRoute QGlobalItem "/api/q-global-items" (database := .single db.target)))

  let router := AppFrame.Api.Router.empty
    |>.addRoute (← unwrapRoute (publicQueryRoute QPublicItem "/api/q-public-items" (database := .single db.target)))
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
          ("operationId", Lean.Json.str "queryQPublicItem"),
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

@[db_write_guard (tenantId),
  db_order (invoiceCount, tiebreaker := [tenantId]),
  db_query_ops {
    tenantId : (eq, any),
    invoiceCount : (eq, gte)
  },
  db_subquery (reads := [QInvoice],
    AppFrame.Sql.Backend.postgres := r#"
      SELECT "tenantId", COUNT(*) AS "invoiceCount"
      FROM "q_invoices"
      GROUP BY "tenantId"
    "#,
    AppFrame.Sql.Backend.sqlite := r#"
      SELECT "tenantId", COUNT(*) AS "invoiceCount"
      FROM "q_invoices"
      GROUP BY "tenantId"
    "#)]
private structure QSubquerySummary where
  tenantId : AppFrame.UserService.TenantId
  invoiceCount : Int64 := 0
  deriving AppFrame.Payload, DbQueryable, BEq, Repr

@[test "Subquery queryRoute metadata and tenant auth."]
public def testSubqueryQueryRoute : IO Unit := do
  let route : AppFrame.Api.Route (AppFrame.State.WithCtx Principal FullAppState) _ ←
    unwrapRoute (queryRoute QSubquerySummary "/api/q-subquery-summaries" (database := .single .postgres))
  assertEq "subquery route path" (route.http?.map (·.path)) (some "/api/q-subquery-summaries")
  assertEq "subquery operationId" route.operationId "queryQSubquerySummary"
  assertEq "subquery scopedPermissions" route.metadata.scopedPermissions ["qsubquerysummary:query"]
  let spec := buildQueryRouteSpec QSubquerySummary (OptQueryGraph.graph QSubquerySummary)
  assertEq "spec rootEntity" spec.rootEntity "QSubquerySummary"

end AppFrameTests.Repository.Queryable.Api
