module

public import AppFrame
public import AppFrame.Repository.Queryable.SQLx
public import ExampleBackend.InvoicingService
public import ExampleBackend.Mockdata
import AppFrame.FFI.PgtestServer

namespace ExampleBackend.MainQueries

open AppFrame
open AppFrame.Repository.Queryable
open AppFrame.SQLx
open InvoicingService

/-- Build a `QueryGraph` wiring `Invoice` to its `Invoice.rowsRel` (`InvoiceRow`) relation. -/
public def buildInvoiceGraph : Except String QueryGraph :=
  QueryGraph.empty.addRelation Invoice.rowsRel

/-- Typed full-row query: find active invoices for a tenant matching a number prefix
and minimum total, ordered by `totalAmount DESC`. -/
public def activeInvoicesQuery (tenantId : UserService.TenantId) : Query Invoice :=
  let c := Invoice.cols
  Invoice.query
    |>.filters [
      c.tenantId.eq tenantId,
      c.deletedAt.isNull,
      c.number.startsWith "INV-",
      c.totalAmount.gte { amount := 100 }
    ]
    |>.orderBy [c.totalAmount.desc, c.createdAt.desc]
    |>.limit 20
    |>.offset 0

/-- Execute `activeInvoicesQuery` and decode full `Invoice` rows. -/
public def listActiveInvoices (db : Db) (tenantId : UserService.TenantId) :
    IO (Array Invoice) :=
  db.queryModels (activeInvoicesQuery tenantId)

/-- Typed projection + split-query `include` query (runtime / JSON-serializable `Invoice.Projection`). -/
public def invoiceSummariesWithTopRowsQuery (tenantId : UserService.TenantId) : Query Invoice :=
  let c := Invoice.cols
  let rc := InvoiceRow.cols
  Invoice.query
    |>.select [Invoice.Field.id, Invoice.Field.number, Invoice.Field.totalAmount]
    |>.filters [
      c.tenantId.eq tenantId,
      c.deletedAt.isNull,
      Filter.or [
        c.totalAmount.between { amount := 100 } { amount := 500 },
        c.number.iLike "%VIP%"
      ]
    ]
    |>.includeMany Invoice.rowsRel (
      InvoiceRow.query
        |>.select [InvoiceRow.Field.id, InvoiceRow.Field.description, InvoiceRow.Field.quantity, InvoiceRow.Field.totalAmount]
        |>.filter (rc.totalAmount.gt { amount := 0 })
        |>.orderBy [rc.totalAmount.desc]
        |>.limit 5
    )
    |>.orderBy [c.totalAmount.desc]
    |>.limit 20

/-- Scalar DTO projection (`@[projection_of Invoice]`) validated against `Invoice` at compile time. -/
@[projection_of Invoice]
public structure InvoiceBrief where
  id : InvoiceId
  number : Option String
  totalAmount : Money
  deriving Repr

/-- Execute a scalar DTO projection directly into `Array InvoiceBrief`. -/
public def listInvoiceBriefs (db : Db) (tenantId : UserService.TenantId) :
    IO (Array InvoiceBrief) := do
  let c := Invoice.cols
  db.queryInto InvoiceBrief (
    Invoice.query
      |>.filters [c.tenantId.eq tenantId, c.deletedAt.isNull]
      |>.orderBy [c.totalAmount.desc]
      |>.limit 20
  )

/-- Approach 2b: Nested DTO projections with `@[db_relation]` includes (`customer` and `rows`). -/
@[projection_of Customer]
public structure CustomerSummary where
  id : CustomerId
  name : String
  deriving Repr

@[projection_of InvoiceRow]
public structure InvoiceRowSummary where
  id : InvoiceRowId
  description : Option String
  totalAmount : Money
  deriving Repr

@[projection_of Invoice]
public structure InvoiceSummary where
  id : InvoiceId
  number : Option String
  totalAmount : Money
  customer : Option CustomerSummary
  rows : Array InvoiceRowSummary
  deriving Repr

/-- Query definition for `InvoiceSummary` nested DTO projection with per-parent top-2 rows. -/
public def invoiceSummariesDtoQuery (tenantId : UserService.TenantId) : Query Invoice :=
  let c := Invoice.cols
  let rc := InvoiceRow.cols
  Invoice.query
    |>.filters [c.tenantId.eq tenantId, c.deletedAt.isNull]
    |>.includeMany Invoice.rowsRel (
      InvoiceRow.query
        |>.filter (rc.totalAmount.gt { amount := 0 })
        |>.orderBy [rc.totalAmount.desc]
        |>.limit 2
    )
    |>.orderBy [c.totalAmount.desc]
    |>.limit 20

/-- Execute a nested DTO projection with batched split-query `include`s.
No `QueryGraph` wiring or `Present` / `Lean.Json` unwrapping is needed. -/
public def listInvoiceSummariesDto (db : Db) (tenantId : UserService.TenantId) :
    IO (Array InvoiceSummary) :=
  db.queryInto InvoiceSummary (invoiceSummariesDtoQuery tenantId)

/-- Execute `invoiceSummariesWithTopRowsQuery` using batched split-query includes,
returning `Invoice.Projection` values ready for JSON serialization. -/
public def listInvoiceSummariesWithTopRows (db : Db) (tenantId : UserService.TenantId) :
    IO (Array (Queryable.Projection Invoice)) := do
  let graph ← IO.ofExcept (buildInvoiceGraph.mapError IO.userError)
  db.queryProjections (invoiceSummariesWithTopRowsQuery tenantId) graph

/-- Decode an external JSON query (such as from `?q=` or a POST body) against `Invoice`
and `QueryGraph`, then execute it as projections. -/
public def runJsonInvoiceQuery (db : Db) (json : Lean.Json) :
    IO (Array (Queryable.Projection Invoice)) := do
  let graph ← IO.ofExcept (buildInvoiceGraph.mapError IO.userError)
  let q ← IO.ofExcept ((Query.fromJson? (M := Invoice) json graph).mapError IO.userError)
  db.queryProjections q graph

/-- Inspect the rendered PostgreSQL `SELECT` statement and bound parameters for a `Query Invoice`. -/
public def previewInvoiceSql (q : Query Invoice) : Except String RenderedSql :=
  q.renderSql

private def printQueryPreview (label : String) (q : Query Invoice) (graph : QueryGraph) : IO Unit := do
  IO.println s!"=== {label} ==="
  let plan ← IO.ofExcept ((q.planProjections (graph := graph)).mapError IO.userError)
  IO.println plan
  let wireJson := q.toJson
  IO.println s!"Wire JSON:\n{wireJson.pretty}"
  let roundTripped ← IO.ofExcept ((Query.fromJson? (M := Invoice) wireJson graph).mapError IO.userError)
  let rtPlan ← IO.ofExcept ((roundTripped.planProjections (graph := graph)).mapError IO.userError)
  IO.println s!"Round-trip SQL:\n  {rtPlan.sql}"
  IO.println ""

/-- Print all SQL statements and bound parameters of a planned query without executing it. -/
public def printPlanSql {α : Type} (label : String) (plan : QueryPlan α) : IO Unit := do
  IO.println s!"=== Planned SQL: {label} ==="
  IO.println plan
  IO.println ""

end ExampleBackend.MainQueries

public def main : IO Unit := do
  let previewTenantId : AppFrame.UserService.TenantId :=
    ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  let graph ← IO.ofExcept (ExampleBackend.MainQueries.buildInvoiceGraph.mapError IO.userError)
  ExampleBackend.MainQueries.printQueryPreview
    "Active Invoices (full rows)"
    (ExampleBackend.MainQueries.activeInvoicesQuery previewTenantId)
    graph
  ExampleBackend.MainQueries.printQueryPreview
    "Invoice Summaries + Top 5 Rows (projection + split-query include)"
    (ExampleBackend.MainQueries.invoiceSummariesWithTopRowsQuery previewTenantId)
    graph

  -- Inspect a DTO projection plan purely in memory without touching the database
  let dtoPreviewPlan ← IO.ofExcept <|
    ((ExampleBackend.MainQueries.invoiceSummariesDtoQuery previewTenantId)
      |>.planInto ExampleBackend.MainQueries.InvoiceSummary)
    |>.mapError IO.userError
  ExampleBackend.MainQueries.printPlanSql
    "InvoiceSummary DTO (planInto, not executed)"
    dtoPreviewPlan

  let dbUrl ← match (← IO.getEnv "DATABASE_URL") with
    | some url => pure url
    | none => AppFrame.FFI.PgtestServer.start

  AppFrame.SQLx.withPool dbUrl (config := { maxConnections := 2, minConnections := 1 }) fun pool => do
    let seed ← ExampleBackend.Mockdata.setupDb pool

    -- Two-step flow: plan the query, log its SQL, then execute the plan
    let activePlan ← IO.ofExcept <|
      ((ExampleBackend.MainQueries.activeInvoicesQuery seed.tenantId) |>.planModels)
      |>.mapError IO.userError
    ExampleBackend.MainQueries.printPlanSql "activeInvoicesQuery (before executePlan)" activePlan
    let active ← pool.executePlan activePlan
    IO.println s!"=== Live executePlan (models): activeInvoicesQuery ({active.size} rows) ==="
    for inv in active do
      IO.println s!"  - {inv.number.getD "<no-number>"} total={inv.totalAmount.amount} notes={inv.notes.getD ""}"
    IO.println ""

    -- Shorthand flow: execute without manually planning first
    let briefs ← ExampleBackend.MainQueries.listInvoiceBriefs pool seed.tenantId
    IO.println s!"=== Live queryInto (scalar DTO): InvoiceBrief ({briefs.size} rows) ==="
    for b in briefs do
      IO.println s!"  - {b.id.value.value}: {b.number.getD "-"} total={b.totalAmount.amount}"
    IO.println ""

    -- Two-step flow for a nested DTO projection: plan -> log SQL -> executePlan
    let summaryPlan ← IO.ofExcept <|
      ((ExampleBackend.MainQueries.invoiceSummariesDtoQuery seed.tenantId)
        |>.planInto ExampleBackend.MainQueries.InvoiceSummary)
      |>.mapError IO.userError
    ExampleBackend.MainQueries.printPlanSql "InvoiceSummary DTO (before executePlan)" summaryPlan
    let dtoSummaries ← pool.executePlan summaryPlan
    IO.println s!"=== Live executePlan (nested DTO): InvoiceSummary ({dtoSummaries.size} rows) ==="
    for s in dtoSummaries do
      let custName := s.customer.map (·.name) |>.getD "<none>"
      IO.println s!"  - {s.number.getD "-"} customer={custName} total={s.totalAmount.amount} ({s.rows.size} rows)"
      for row in s.rows do
        IO.println s!"      * {row.description.getD ""} ({row.totalAmount.amount})"
    IO.println ""

    let summaries ← ExampleBackend.MainQueries.listInvoiceSummariesWithTopRows pool seed.tenantId
    IO.println s!"=== Live queryProjections: invoiceSummariesWithTopRowsQuery ({summaries.size} rows) ==="
    IO.println (Lean.toJson summaries |>.pretty)
    IO.println ""

    let wireInput :=
      (ExampleBackend.MainQueries.invoiceSummariesWithTopRowsQuery seed.tenantId).toJson
    let fromWire ← ExampleBackend.MainQueries.runJsonInvoiceQuery pool wireInput
    IO.println s!"=== Live runJsonInvoiceQuery ({fromWire.size} rows) ==="
    IO.println (Lean.toJson fromWire |>.pretty)
    IO.println ""

    let custSummaryGraph := AppFrame.Repository.Queryable.HasQueryGraph.graph InvoicingService.CustomerInvoiceSummary
    let sc := InvoicingService.CustomerInvoiceSummary.cols
    let custSummaryQ :=
      InvoicingService.CustomerInvoiceSummary.query
        |>.filter (sc.tenantId.eq seed.tenantId)
        |>.includeRef InvoicingService.CustomerInvoiceSummary.customerRel
            (select := some [InvoicingService.Customer.Field.id, InvoicingService.Customer.Field.name])
        |>.orderBy [sc.totalAmount.desc]
    let custSummaries ← pool.queryProjections custSummaryQ (graph := custSummaryGraph)
    IO.println s!"=== Live subquery: CustomerInvoiceSummary ({custSummaries.size} rows) ==="
    IO.println (Lean.toJson custSummaries |>.pretty)
