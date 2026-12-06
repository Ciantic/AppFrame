module

public import AppFrame
public import AppFrame.SQLx
public import AppFrame.UserService
public import ExampleBackend.InvoicingService

namespace ExampleBackend.Mockdata

open AppFrame
open AppFrame.Postgres
open AppFrame.SQLx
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

/-- Combined PostgreSQL schema for `UserService` and `InvoicingService`. -/
public def allSchemas : List TableSchema :=
  UserService.postgresSchema ++ InvoicingService.postgresSchema

/-- Initialize all database tables, constraints, and indexes idempotently. -/
public def initSchema (pool : Pool) : IO Unit := do
  let stmts := Postgres.Ddl.emitSchemaStatements allSchemas
  pool.withTx fun tx => do
    for stmt in stmts do
      discard <| tx.execute stmt

/-- Insert deterministic mock tenants, customers, invoices, and invoice rows idempotently. -/
public def seedMockdata (pool : Pool) : IO SeedIds := do
  let ids := defaultSeedIds
  let tenantUuid := ids.tenantId.value.value
  let customerUuid := ids.customerId.value.value
  let inv1Uuid := ids.invoice1Id.value.value
  let inv2Uuid := ids.invoice2Id.value.value
  let inv3Uuid := ids.invoice3Id.value.value

  pool.withTx fun tx => do
    discard <| tx.execute
      "INSERT INTO \"tenants\" (\"id\", \"name\")
       VALUES ($1, $2)
       ON CONFLICT (\"id\") DO NOTHING"
      #[.uuid tenantUuid, .text "Acme Corp"]

    discard <| tx.execute
      "INSERT INTO \"customers\"
         (\"id\", \"tenantId\", \"name\", \"email\", \"address\", \"businessId\", \"createdAt\", \"updatedAt\")
       VALUES ($1, $2, $3, $4, $5, $6, '2026-01-01T00:00:00Z', '2026-01-01T00:00:00Z')
       ON CONFLICT (\"id\") DO NOTHING"
      #[
        .uuid customerUuid,
        .uuid tenantUuid,
        .text "Nordic Widgets Oy",
        .text "billing@nordicwidgets.example",
        .text "Mannerheimintie 1, Helsinki",
        .text "1234567-8"
      ]

    discard <| tx.execute
      "INSERT INTO \"invoices\"
         (\"id\", \"tenantId\", \"number\", \"customerId\", \"netAmount\", \"taxAmount\", \"totalAmount\",
          \"notes\", \"createdAt\", \"updatedAt\", \"deletedAt\")
       VALUES
         ($1, $2, 'INV-2026-001', $3, 280, 70, 350, 'Standard widget order', '2026-01-10T10:00:00Z', '2026-01-10T10:00:00Z', NULL),
         ($4, $2, 'INV-2026-VIP', $3, 960, 240, 1200, 'Priority VIP contract', '2026-01-12T10:00:00Z', '2026-01-12T10:00:00Z', NULL),
         ($5, $2, 'INV-2025-OLD', $3, 200, 50, 250, 'Archived invoice', '2025-12-01T10:00:00Z', '2025-12-01T10:00:00Z', '2026-01-05T00:00:00Z')
       ON CONFLICT (\"id\") DO NOTHING"
      #[.uuid inv1Uuid, .uuid tenantUuid, .uuid customerUuid, .uuid inv2Uuid, .uuid inv3Uuid]

    discard <| tx.execute
      "INSERT INTO \"invoice_rows\"
         (\"id\", \"tenantId\", \"invoiceId\", \"description\", \"quantity\", \"unit\",
          \"unitPrice\", \"netAmount\", \"taxAmount\", \"totalAmount\", \"createdAt\", \"updatedAt\")
       VALUES
         ('01950000-0000-7000-8000-000000001001', $1, $2, 'Consulting hours', 2.0, 'h', 100, 160, 40, 200, '2026-01-10T10:00:00Z', '2026-01-10T10:00:00Z'),
         ('01950000-0000-7000-8000-000000001002', $1, $2, 'Widget pack', 1.0, 'pcs', 100, 80, 20, 100, '2026-01-10T10:00:00Z', '2026-01-10T10:00:00Z'),
         ('01950000-0000-7000-8000-000000001003', $1, $2, 'Shipping fee', 1.0, 'pcs', 50, 40, 10, 50, '2026-01-10T10:00:00Z', '2026-01-10T10:00:00Z'),
         ('01950000-0000-7000-8000-000000001004', $1, $3, 'Annual enterprise license', 1.0, 'yr', 800, 640, 160, 800, '2026-01-12T10:00:00Z', '2026-01-12T10:00:00Z'),
         ('01950000-0000-7000-8000-000000001005', $1, $3, 'Dedicated onboarding', 4.0, 'h', 100, 320, 80, 400, '2026-01-12T10:00:00Z', '2026-01-12T10:00:00Z'),
         ('01950000-0000-7000-8000-000000001006', $1, $4, 'Legacy support', 1.0, 'mo', 250, 200, 50, 250, '2025-12-01T10:00:00Z', '2025-12-01T10:00:00Z')
       ON CONFLICT (\"id\") DO NOTHING"
      #[.uuid tenantUuid, .uuid inv1Uuid, .uuid inv2Uuid, .uuid inv3Uuid]

  return ids

/-- Initialize schema and seed mock data in one step. -/
public def setupDb (pool : Pool) : IO SeedIds := do
  initSchema pool
  seedMockdata pool

end ExampleBackend.Mockdata
