# Future: SQL Schema & DDL Generation

Ideas for replacing EF Core entity configurations and migrations with pure Lean schema definitions and a PostgreSQL DDL emitter.

## Declarative Schema Model

Define schema metadata in `AppFrame.Common` as plain Lean data:

```lean
inductive SqlType where
  | uuid | text | numeric (precision scale : Nat) | timestamptz | date | bigint | jsonb

inductive ColumnRole where
  | primaryKey | tenant | createdAt | updatedAt | deletedAt | version | computed (sql : String) | normal

structure ColumnSchema where
  name : String
  sqlType : SqlType
  nullable : Bool := false
  defaultSql : Option String := none
  role : ColumnRole := .normal

structure ForeignKeySchema where
  columns : List String
  refTable : String
  refColumns : List String
  onDelete : String := "NO ACTION"

structure TableSchema where
  name : String
  columns : List ColumnSchema
  uniqueIndexes : List (List String) := []
  indexes : List (List String) := []
  foreignKeys : List ForeignKeySchema := []
```

## PostgreSQL Features to Match `ExampleInvoicingApp`

- **Defaults**: `uuidv7()` for `*Id` primary keys, `now()` for `CreatedAt` / `UpdatedAt`, `0` for `Version`.
- **Generated columns**: `Invoice.TotalAmount` as `GENERATED ALWAYS AS ("NetAmount" + "TaxAmount") STORED` (or virtual).
- **Multi-tenant composite FKs**: `(TenantId, Id)` unique index on parent tables (`Customers`, `Sellers`, `Invoices`, `InvoiceSents`), referenced by `(TenantId, CustomerId)`, `(TenantId, InvoiceId)`, etc.
- **Cascade rules**: `InvoiceRows → Invoices` and `InvoiceRowSents → InvoiceSents` with `ON DELETE CASCADE`; tenant/master FKs with `NO ACTION`.
- **Triggers**: `invoice_row_amounts`, `invoice_totals`, `invoice_sent_row_amounts`, and version-bump triggers emitted as `SqlScript` values alongside the table DDL.

## Ergonomics: Replacing C# Attributes

Instead of `[DbTenant]`, `[DbCreatedAt]`, `[DbVersion]`, etc.:
- **Option A (Custom Macro / Elaborator)**: A `table_schema` or `model` syntax/command that generates both the Lean `structure` and its `TableSchema` (and `ToJson`/`FromJson`) from a single block.
- **Option B (`deriving` + explicit overrides)**: Derive base column lists from the `structure` via Lean metaprogramming, plus a small per-table config for defaults, indexes, and triggers.

## Pure DDL Emitter

A pure function `emitCreateTable : TableSchema → String` can be unit-tested directly with `#eval` / `lake test` without needing a running Postgres instance.
