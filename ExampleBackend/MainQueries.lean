module

public import AppFrame
public import AppFrame.Repository.Queryable.SQLx
public import ExampleBackend.InvoicingService
public import ExampleBackend.Mockdata
import AppFrame.FFI.PgtestServer

namespace ExampleBackend.MainQueries

open AppFrame
open AppFrame.Repository.Queryable
open InvoicingService

/-- Customer fields included with an invoice. -/
@[projection_of Customer]
public structure CustomerSummary where
  id : CustomerId
  name : String
  deriving Repr

/-- Invoice row fields included with an invoice. -/
@[projection_of InvoiceRow]
public structure InvoiceRowSummary where
  id : InvoiceRowId
  description : Option String
  quantity : Option Float
  totalAmount : Money
  deriving Repr

/-- A single invoice together with its customer and rows. -/
@[projection_of Invoice]
public structure InvoiceDetails where
  id : InvoiceId
  number : Option String
  totalAmount : Money
  customer : Option CustomerSummary
  rows : Array InvoiceRowSummary
  deriving Repr

/-- Fetch one invoice by id, including its customer and its rows ordered by total amount. -/
public def invoiceDetailsQuery (invoiceId : InvoiceId) : Query Invoice :=
  let c := Invoice.cols
  let rc := InvoiceRow.cols
  Invoice.query
    |>.filter (c.id.eq invoiceId)
    |>.includeRef Invoice.customerRel
    |>.includeMany Invoice.rowsRel (InvoiceRow.query |>.orderBy [rc.totalAmount.desc])

end ExampleBackend.MainQueries

public def main : IO Unit := do
  let dbUrl ← match (← IO.getEnv "DATABASE_URL") with
    | some url => pure url
    | none => AppFrame.FFI.PgtestServer.start
  AppFrame.SQLx.withPool dbUrl (config := { maxConnections := 2, minConnections := 1 }) fun pool => do
    let seed ← ExampleBackend.Mockdata.setupDb pool
    let invoices ← pool.queryInto ExampleBackend.MainQueries.InvoiceDetails
      (ExampleBackend.MainQueries.invoiceDetailsQuery seed.invoice1Id)
    IO.println (repr invoices)
