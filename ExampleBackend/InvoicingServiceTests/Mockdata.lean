module

import ExampleBackend.Mockdata
import AppFrame.Repository.Queryable.SQLx
public import AppFrame.SQLx.Core
public import AppFrameTests.Harness

namespace ExampleBackend.InvoicingServiceTests.Mockdata

open AppFrame
open AppFrame.Repository.Queryable
open AppFrameTests.Harness
open InvoicingService

private def testSeed (db : SQLx.Db) : IO Unit := do
  let ids ← ExampleBackend.Mockdata.setupDb db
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

public def dbSuite (db : SQLx.Db) : TestSuite :=
  { name := "InvoicingService.Mockdata"
    isDb := true
    cases := [{ name := "seed inserts", run := testSeed db }] }

end ExampleBackend.InvoicingServiceTests.Mockdata
