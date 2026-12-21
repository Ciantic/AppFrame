module

public import AppFrame
public import AppFrame.Planning
public import AppFrame.Db
import AppFrame.Repository.Insertable.Db
public import AppFrame.UserService
public import ExampleBackend.InvoicingService
public import ExampleBackend.Database

namespace ExampleBackend.Mockdata

open AppFrame
open AppFrame.Sql
open AppFrame.Repository.Insertable
open AppFrame
open InvoicingService

/-- Fixed UUIDs returned by `seedMockdata` so callers can query seeded records directly. -/
public structure SeedIds where
  tenantId : UserService.TenantId
  customerId : CustomerId
  invoice1Id : InvoiceId
  invoice2Id : InvoiceId
  invoice3Id : InvoiceId

private def defaultSeedIds : SeedIds :=
  { tenantId := ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
    customerId := ⟨⟨"01950000-0000-7000-8000-000000000010"⟩⟩
    invoice1Id := ⟨⟨"01950000-0000-7000-8000-000000000101"⟩⟩
    invoice2Id := ⟨⟨"01950000-0000-7000-8000-000000000102"⟩⟩
    invoice3Id := ⟨⟨"01950000-0000-7000-8000-000000000103"⟩⟩ }

/-- Combined table schema for `UserService` and `InvoicingService`. -/
public def allSchemas : Except String (List TableSchema) :=
  Database.tables BusinessDb

/-- Initialize all database tables, constraints, and indexes idempotently. -/
public def initSchema (db : Db .postgres) : IO Unit := do
  let tables ← IO.ofExcept allSchemas
  let stmts ← IO.ofExcept <| (Planning.emitSchemaStatements db.target tables).mapError toString
  db.withTx fun db => do
    for stmt in stmts do
      discard <| db.execute stmt

private def seedBatch {M : Type} [Insertable .postgres M]
    (db : Db .postgres) (items : Array (Insertable.Insert .postgres M)) : IO Unit := do
  match ← db.insert (M := M) items with
  | .ok _ => pure ()
  | .error err => throw <| IO.userError s!"Seed insert failed: {err}"

private def timestamp (value : String) : IO Std.Time.Timestamp := do
  match Std.Time.DateTime.fromISO8601String value with
  | .ok dateTime => pure dateTime.toTimestamp
  | .error err => throw <| IO.userError s!"Invalid seed timestamp '{value}': {err}"

/-- Insert deterministic mock data into a database without the seed IDs. -/
public def seedMockdata (db : Db .postgres) : IO SeedIds := do
  let ids := defaultSeedIds
  let customerTime ← timestamp "2026-01-01T00:00:00Z"
  let invoice1Time ← timestamp "2026-01-10T10:00:00Z"
  let invoice2Time ← timestamp "2026-01-12T10:00:00Z"
  let invoice3Time ← timestamp "2025-12-01T10:00:00Z"
  let deletedTime ← timestamp "2026-01-05T00:00:00Z"

  db.withTx fun db => do
    let tenant : UserService.Tenant.Insert := {
      id := ids.tenantId
      name := "Acme Corp"
    }
    seedBatch (M := UserService.Tenant) db #[tenant]
    let customer : Customer.Insert := {
      id := ids.customerId
      tenantId := ids.tenantId
      name := "Nordic Widgets Oy"
      email := ⟨"billing@nordicwidgets.example"⟩
      address := "Mannerheimintie 1, Helsinki"
      businessId := "1234567-8"
      createdAt := .present ⟨customerTime⟩
      updatedAt := .present ⟨customerTime⟩
    }
    seedBatch (M := Customer) db #[customer]

    let invoices : Array Invoice.Insert := #[
      {
        id := ids.invoice1Id
        tenantId := ids.tenantId
        number := some "INV-2026-001"
        customerId := some ids.customerId
        netAmount := ⟨280⟩
        taxAmount := ⟨70⟩
        totalAmount := ⟨350⟩
        notes := some "Standard widget order"
        createdAt := .present ⟨invoice1Time⟩
        updatedAt := .present ⟨invoice1Time⟩
      },
      {
        id := ids.invoice2Id
        tenantId := ids.tenantId
        number := some "INV-2026-VIP"
        customerId := some ids.customerId
        netAmount := ⟨960⟩
        taxAmount := ⟨240⟩
        totalAmount := ⟨1200⟩
        notes := some "Priority VIP contract"
        createdAt := .present ⟨invoice2Time⟩
        updatedAt := .present ⟨invoice2Time⟩
      },
      {
        id := ids.invoice3Id
        tenantId := ids.tenantId
        number := some "INV-2025-OLD"
        customerId := some ids.customerId
        netAmount := ⟨200⟩
        taxAmount := ⟨50⟩
        totalAmount := ⟨250⟩
        notes := some "Archived invoice"
        createdAt := .present ⟨invoice3Time⟩
        updatedAt := .present ⟨invoice3Time⟩
        deletedAt := ⟨some deletedTime⟩
      }
    ]
    seedBatch (M := Invoice) db invoices

    let rows : Array InvoiceRow.Insert := #[
      {
        id := .present ⟨⟨"01950000-0000-7000-8000-000000001001"⟩⟩
        tenantId := ids.tenantId
        invoiceId := ids.invoice1Id
        description := some "Consulting hours"
        quantity := some 2.0
        unit := some "h"
        unitPrice := some ⟨100⟩
        netAmount := ⟨160⟩
        taxAmount := ⟨40⟩
        totalAmount := ⟨200⟩
        createdAt := .present ⟨invoice1Time⟩
        updatedAt := .present ⟨invoice1Time⟩
      },
      {
        id := .present ⟨⟨"01950000-0000-7000-8000-000000001002"⟩⟩
        tenantId := ids.tenantId
        invoiceId := ids.invoice1Id
        description := some "Widget pack"
        quantity := some 1.0
        unit := some "pcs"
        unitPrice := some ⟨100⟩
        netAmount := ⟨80⟩
        taxAmount := ⟨20⟩
        totalAmount := ⟨100⟩
        createdAt := .present ⟨invoice1Time⟩
        updatedAt := .present ⟨invoice1Time⟩
      },
      {
        id := .present ⟨⟨"01950000-0000-7000-8000-000000001003"⟩⟩
        tenantId := ids.tenantId
        invoiceId := ids.invoice1Id
        description := some "Shipping fee"
        quantity := some 1.0
        unit := some "pcs"
        unitPrice := some ⟨50⟩
        netAmount := ⟨40⟩
        taxAmount := ⟨10⟩
        totalAmount := ⟨50⟩
        createdAt := .present ⟨invoice1Time⟩
        updatedAt := .present ⟨invoice1Time⟩
      },
      {
        id := .present ⟨⟨"01950000-0000-7000-8000-000000001004"⟩⟩
        tenantId := ids.tenantId
        invoiceId := ids.invoice2Id
        description := some "Annual enterprise license"
        quantity := some 1.0
        unit := some "yr"
        unitPrice := some ⟨800⟩
        netAmount := ⟨640⟩
        taxAmount := ⟨160⟩
        totalAmount := ⟨800⟩
        createdAt := .present ⟨invoice2Time⟩
        updatedAt := .present ⟨invoice2Time⟩
      },
      {
        id := .present ⟨⟨"01950000-0000-7000-8000-000000001005"⟩⟩
        tenantId := ids.tenantId
        invoiceId := ids.invoice2Id
        description := some "Dedicated onboarding"
        quantity := some 4.0
        unit := some "h"
        unitPrice := some ⟨100⟩
        netAmount := ⟨320⟩
        taxAmount := ⟨80⟩
        totalAmount := ⟨400⟩
        createdAt := .present ⟨invoice2Time⟩
        updatedAt := .present ⟨invoice2Time⟩
      },
      {
        id := .present ⟨⟨"01950000-0000-7000-8000-000000001006"⟩⟩
        tenantId := ids.tenantId
        invoiceId := ids.invoice3Id
        description := some "Legacy support"
        quantity := some 1.0
        unit := some "mo"
        unitPrice := some ⟨250⟩
        netAmount := ⟨200⟩
        taxAmount := ⟨50⟩
        totalAmount := ⟨250⟩
        createdAt := .present ⟨invoice3Time⟩
        updatedAt := .present ⟨invoice3Time⟩
      }
    ]
    seedBatch (M := InvoiceRow) db rows

  return ids

/-- Initialize schema and seed mock data in one step. -/
public def setupDb (db : Db .postgres) : IO SeedIds := do
  initSchema db
  seedMockdata db

end ExampleBackend.Mockdata
