module

import AppFrame.Postgres
import AppFrame.SQLx

import AppFrame
import AppFrame.Repository.Queryable.Db
import ExampleBackend.InvoicingService
import ExampleBackend.Mockdata
import AppFrame.FFI.PgtestServer

open AppFrame
open AppFrame.Repository.Queryable
open InvoicingService

/-- Customer fields included with an invoice. -/
@[projection_of Customer]
structure CustomerSummary where
  id : CustomerId
  name : String
  deriving Repr

/-- Invoice row fields included with an invoice. -/
@[projection_of InvoiceRow]
structure InvoiceRowSummary where
  id : InvoiceRowId
  description : Option String
  quantity : Option Float
  totalAmount : Money
  deriving Repr

/-- A single invoice together with its customer and rows. -/
@[projection_of Invoice]
structure InvoiceDetails where
  id : InvoiceId
  number : Option String
  totalAmount : Money
  customer : Option CustomerSummary
  rows : Array InvoiceRowSummary
  deriving Repr

/-- Fetch one invoice by id, including its customer and its rows ordered by total amount. -/
def invoiceDetailsQuery (invoiceId : InvoiceId) : Query Invoice :=
  let c := Invoice.cols
  let rc := InvoiceRow.cols
  Invoice.query
    |>.filter (c.id.eq invoiceId)
    |>.includeRef Invoice.customerRel
    |>.includeMany Invoice.rowsRel (InvoiceRow.query |>.orderBy [rc.totalAmount.desc])

public def main : IO Unit := do
  let dbUrl ← match (← IO.getEnv "DATABASE_URL") with
    | some url => pure url
    | none => AppFrame.FFI.PgtestServer.start
  AppFrame.SQLx.withPool dbUrl (target := .postgres) (config := { maxConnections := some 2, minConnections := 1 }) fun pool => do
    let seed ← ExampleBackend.Mockdata.setupDb pool
    let invoices ← pool.queryInto InvoiceDetails
      (invoiceDetailsQuery seed.invoice1Id)
    IO.println (repr invoices)
