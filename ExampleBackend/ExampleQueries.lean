module

public import AppFrame
public import AppFrame.Query.SQLx
public import ExampleBackend.InvoicingService
public import ExampleBackend.Mockdata
import AppFrame.FFI.PgtestServer

namespace ExampleBackend.ExampleQueries

open AppFrame
open AppFrame.Query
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
public def listActiveInvoices (pool : Pool) (tenantId : UserService.TenantId) :
    IO (Array Invoice) :=
  pool.queryModels (activeInvoicesQuery tenantId)

/-- Typed projection + split-query `include` query:
selects only `id`, `number`, and `totalAmount` on `Invoice`, filters with `Filter.or`,
and includes the top 5 `InvoiceRow`s per invoice ordered by `totalAmount DESC`. -/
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

/-- Execute `invoiceSummariesWithTopRowsQuery` using batched split-query includes,
returning `Invoice.Projection` values ready for JSON serialization. -/
public def listInvoiceSummariesWithTopRows (pool : Pool) (tenantId : UserService.TenantId) :
    IO (Array (Queryable.Projection Invoice)) := do
  let graph ← IO.ofExcept (buildInvoiceGraph.mapError IO.userError)
  pool.queryProjections (invoiceSummariesWithTopRowsQuery tenantId) graph

/-- Decode an external JSON query (such as from `?q=` or a POST body) against `Invoice`
and `QueryGraph`, then execute it as projections. -/
public def runJsonInvoiceQuery (pool : Pool) (json : Lean.Json) :
    IO (Array (Queryable.Projection Invoice)) := do
  let graph ← IO.ofExcept (buildInvoiceGraph.mapError IO.userError)
  let q ← IO.ofExcept ((Query.fromJson? (M := Invoice) json graph).mapError IO.userError)
  pool.queryProjections q graph

/-- Inspect the rendered PostgreSQL `SELECT` statement and bound parameters for a `Query Invoice`. -/
public def previewInvoiceSql (q : Query Invoice) : Except String RenderedSql :=
  q.renderSql

private def printQueryPreview (label : String) (q : Query Invoice) (graph : QueryGraph) : IO Unit := do
  IO.println s!"=== {label} ==="
  let rendered ← IO.ofExcept (q.renderSql.mapError IO.userError)
  IO.println s!"SQL:\n  {rendered.sql}"
  IO.println s!"Params ({rendered.params.size}): {rendered.params.map reprStr |>.toList}"
  let wireJson := q.toJson
  IO.println s!"Wire JSON:\n{wireJson.pretty}"
  let roundTripped ← IO.ofExcept ((Query.fromJson? (M := Invoice) wireJson graph).mapError IO.userError)
  let renderedRt ← IO.ofExcept (roundTripped.renderSql.mapError IO.userError)
  IO.println s!"Round-trip SQL:\n  {renderedRt.sql}"
  IO.println ""

end ExampleBackend.ExampleQueries

public def main : IO Unit := do
  let previewTenantId : AppFrame.UserService.TenantId :=
    ⟨⟨"01950000-0000-7000-8000-000000000001"⟩⟩
  let graph ← IO.ofExcept (ExampleBackend.ExampleQueries.buildInvoiceGraph.mapError IO.userError)
  ExampleBackend.ExampleQueries.printQueryPreview
    "Active Invoices (full rows)"
    (ExampleBackend.ExampleQueries.activeInvoicesQuery previewTenantId)
    graph
  ExampleBackend.ExampleQueries.printQueryPreview
    "Invoice Summaries + Top 5 Rows (projection + split-query include)"
    (ExampleBackend.ExampleQueries.invoiceSummariesWithTopRowsQuery previewTenantId)
    graph

  let dbUrl ← match (← IO.getEnv "DATABASE_URL") with
    | some url => pure url
    | none => AppFrame.FFI.PgtestServer.start

  AppFrame.SQLx.withPool dbUrl (config := { maxConnections := 2, minConnections := 1 }) fun pool => do
    let seed ← ExampleBackend.Mockdata.setupDb pool

    let active ← ExampleBackend.ExampleQueries.listActiveInvoices pool seed.tenantId
    IO.println s!"=== Live queryModels: activeInvoicesQuery ({active.size} rows) ==="
    for inv in active do
      IO.println s!"  - {inv.number.getD "<no-number>"} total={inv.totalAmount.amount} notes={inv.notes.getD ""}"
    IO.println ""

    let summaries ← ExampleBackend.ExampleQueries.listInvoiceSummariesWithTopRows pool seed.tenantId
    IO.println s!"=== Live queryProjections: invoiceSummariesWithTopRowsQuery ({summaries.size} rows) ==="
    IO.println (Lean.toJson summaries |>.pretty)
    IO.println ""

    let wireInput :=
      (ExampleBackend.ExampleQueries.invoiceSummariesWithTopRowsQuery seed.tenantId).toJson
    let fromWire ← ExampleBackend.ExampleQueries.runJsonInvoiceQuery pool wireInput
    IO.println s!"=== Live runJsonInvoiceQuery ({fromWire.size} rows) ==="
    IO.println (Lean.toJson fromWire |>.pretty)
