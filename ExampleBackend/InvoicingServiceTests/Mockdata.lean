module

import ExampleBackend.Mockdata
import ExampleBackend.Router
import AppFrame.Repository.Queryable.Db
public import AppFrame.Db
public import AppFrame.Postgres.Target
public import AppFrameTests.Harness

namespace ExampleBackend.InvoicingServiceTests.Mockdata

open AppFrame
open AppFrame.Repository.Queryable
open AppFrameTests.Harness
open InvoicingService

private def testServiceRoutes (db : Db .postgres) (ids : ExampleBackend.Mockdata.SeedIds) : IO Unit := do
  let user : UserService.UserId := ⟨⟨"01950000-0000-7000-8000-000000000022"⟩⟩
  let principal : UserService.Permissions.Principal := { subject := .user user }
  let state : ExampleBackend.AppState := {
    business := ← IO.ofExcept (Database.ofDb db)
    auth := { authenticate := fun _ => pure (some principal) } }
  let router ← ExampleBackend.buildRouter
  let some query := router.routes.find? (fun r => r.http?.any fun h =>
      h.path == "/api/invoices" && h.method == "GET")
    | throw <| IO.userError "missing invoice query"
  assertTrue "query declares both dependencies"
    (query.metadata.databaseKeys.contains ``InvoicingService.schema &&
     query.metadata.databaseKeys.contains ``UserService.schema)
  let exec ← IO.ofExcept (Batching.BatchExecutor.build router.routes)
  let body := Lean.toJson #[ids.invoice1Id, ids.invoice2Id]
  let results ← IO.ofExcept (← exec.execute (outerReq := {}) (state := state)
    (entries := #[.transaction none false #[.request none "sendInvoices" "" (some body)]]))
  let #[.transaction _ true #[.request _ 200 (some (.arr sent))]] := results
    | throw <| IO.userError s!"sendInvoices failed: {Lean.toJson results}"
  assertEq "one result per invoice" sent.size 2
  let perm := UserService.Permission.of "invoice" "query"
  let allowed := fun (s : ExampleBackend.AppState) =>
    UserService.Permissions.ScopedPermissionChecker.checkAll s principal #[.tenant ids.tenantId perm]
  let some slot := (DatabaseState.slots (S := ExampleBackend.AppState)).head?
    | throw <| IO.userError "missing business database"
  db.withTxIf fun tx => do
    discard <| tx.execute "INSERT INTO users (id, \"userName\") VALUES ($1, $2)" #[.uuid user.value.value, .text "test"]
    let pArray ← IO.ofExcept <| Sql.SqlColumn.encode (b := .postgres) #[perm]
    discard <| tx.execute
      "INSERT INTO memberships (\"userId\", \"tenantId\", permissions) VALUES ($1, $2, $3)"
      #[.uuid user.value.value, .uuid ids.tenantId.value.value, pArray]
    assertTrue "checker sees uncommitted grant" (← allowed (← slot.replace state { backend := .postgres, db := tx }))
    return (false, ())
  assertTrue "grant rolled back" (!(← allowed state))

private def testSeed (db : AppFrame.Db .postgres) : IO Unit := do
  let ids ← ExampleBackend.Mockdata.setupDb db
  testServiceRoutes db ids
  let invoices ← db.queryModels (Invoice.query |>.filter (Invoice.cols.tenantId.eq ids.tenantId))
  assertEq "invoice count" invoices.size 3
  let some invoice := invoices.find? (fun i => i.id == ids.invoice3Id)
    | throw <| IO.userError "missing archived invoice"
  assertEq "archived number" invoice.number (some "INV-2025-OLD")
  assertEq "archived total" invoice.totalAmount.amount 250
  assertEq "archived timestamp" invoice.createdAt.value
    (Std.Time.Timestamp.ofSecondsSinceUnixEpoch 1764583200)
  assertEq "deleted timestamp" invoice.deletedAt.value
    (some (Std.Time.Timestamp.ofSecondsSinceUnixEpoch 1767571200))
  let rows ← db.queryModels (InvoiceRow.query |>.filter (InvoiceRow.cols.tenantId.eq ids.tenantId))
  assertEq "invoice row count" rows.size 6
  let some row := rows.find? (fun r => r.description == some "Consulting hours")
    | throw <| IO.userError "missing consulting row"
  assertTrue "row belongs to invoice" (row.invoiceId == ids.invoice1Id)
  assertEq "row total" row.totalAmount.amount 200
  assertEq "row timestamp" row.createdAt.value
    (Std.Time.Timestamp.ofSecondsSinceUnixEpoch 1768039200)
  assertThrows "seeding existing IDs fails" (ExampleBackend.Mockdata.seedMockdata db)

public def dbSuite (db : AppFrame.Db .postgres) : TestSuite :=
  { name := "InvoicingService.Mockdata"
    isDb := true
    cases := [{ name := "seed inserts", run := testSeed db }] }

end ExampleBackend.InvoicingServiceTests.Mockdata
