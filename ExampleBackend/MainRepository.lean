module

import AppFrame.Postgres
import AppFrame.SQLx

import AppFrame
import AppFrame.Repository.Insertable.Db
import AppFrame.Repository.Patchable.Db
import ExampleBackend.InvoicingService
import ExampleBackend.Mockdata
import AppFrame.FFI.PgtestServer

open AppFrame
open InvoicingService

private def unwrap {α ε : Type} [ToString ε] (res : Except ε α) : IO α :=
  IO.ofExcept <| res.mapError (IO.userError ∘ toString)

public def main : IO Unit := do
  let dbUrl ← match (← IO.getEnv "DATABASE_URL") with
    | some url => pure url
    | none => AppFrame.FFI.PgtestServer.start
  AppFrame.SQLx.withPool dbUrl (target := .postgres) (config := { maxConnections := some 2, minConnections := 1 }) fun pool => do
    let seed ← ExampleBackend.Mockdata.setupDb pool

    -- 1. Insert a couple of invoices (DB generates `id`, `createdAt`, `updatedAt`, `version`)
    let insertedInvoices ← unwrap =<< pool.insertReturning (M := Invoice) #[
      { tenantId := seed.tenantId
        customerId := some seed.customerId
        number := some "INV-DRAFT-1"
        netAmount := { amount := 10000 }
        taxAmount := { amount := 2400 }
        totalAmount := { amount := 12400 } },
      { tenantId := seed.tenantId
        customerId := some seed.customerId
        number := some "INV-DRAFT-2"
        notes := some "Temporary note"
        netAmount := { amount := 5000 }
        taxAmount := { amount := 1200 }
        totalAmount := { amount := 6200 } }
    ]
    let [inv1, inv2] := insertedInvoices.toList
      | throw <| IO.userError s!"expected 2 inserted invoices, got {insertedInvoices.size}"
    IO.println s!"Inserted invoices: {repr insertedInvoices}"

    -- 2. Insert a few invoice rows attached to those invoices
    let insertedRows ← unwrap =<< pool.insertReturning (M := InvoiceRow) #[
      { tenantId := seed.tenantId
        invoiceId := inv1.id
        description := some "Consulting"
        quantity := some 10.0
        unit := some "h"
        netAmount := { amount := 10000 }
        taxAmount := { amount := 2400 }
        totalAmount := { amount := 12400 } },
      { tenantId := seed.tenantId
        invoiceId := inv2.id
        description := some "Hosting"
        quantity := some 1.0
        unit := some "mo"
        netAmount := { amount := 5000 }
        taxAmount := { amount := 1200 }
        totalAmount := { amount := 6200 } }
    ]
    let [row1, row2] := insertedRows.toList
      | throw <| IO.userError s!"expected 2 inserted rows, got {insertedRows.size}"
    IO.println s!"Inserted rows: {repr insertedRows}"

    -- 3. Patch both invoices (update `inv1` amounts/number, clear `inv2.notes` to NULL)
    let patchedInvoices ← unwrap =<< pool.patchReturning (M := Invoice) #[
      { inv1.emptyPatch with
        number := .present (some "INV-2026-101")
        netAmount := .present { amount := 12000 }
        taxAmount := .present { amount := 2880 }
        totalAmount := .present { amount := 14880 } },
      { inv2.emptyPatch with
        notes := .present none }
    ]
    IO.println s!"Patched invoices: {repr patchedInvoices}"

    -- 4. Patch both invoice rows and return their updated PK + incremented `version`
    let patchedRowKeys ← unwrap =<< pool.patch (M := InvoiceRow) #[
      { row1.emptyPatch with
        quantity := .present (some 12.0)
        netAmount := .present { amount := 12000 }
        taxAmount := .present { amount := 2880 }
        totalAmount := .present { amount := 14880 } },
      { row2.emptyPatch with
        description := .present (some "Managed Hosting") }
    ]
    IO.println s!"Patched row keys/versions: {(Lean.toJson patchedRowKeys).pretty}"
