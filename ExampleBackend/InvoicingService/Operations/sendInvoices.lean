module

public import AppFrame.HTTP
public import AppFrame.SQLx.Core
-- Registers the transactional-route check that infers `transactional` from a `TxNestable` parameter.
import AppFrame.Batching
public import ExampleBackend.InvoicingService.Models.Invoice
public import ExampleBackend.InvoicingService.Models.InvoiceSent

open AppFrame

namespace InvoicingService.Operations

/-- Dummy batch send-invoice operation.

This pins down the wire contract before the real implementation lands: a JSON array of invoice
ids in, one placeholder `InvoiceSentId` per invoice out. It deliberately does not touch the
database yet — the `TxNestable` parameter marks the route transactional (so it can run inside
`POST /api/batch` transaction blocks), and the returned ids are placeholders until sending
actually creates `InvoiceSent` rows.

Wire shape of the request body:

```json
["01950000-0000-7000-8000-000000000001", "01950000-0000-7000-8000-000000000002"]
``` -/
@[http_route post "/api/invoices/send"]
public def sendInvoices (_tx : SQLx.TxNestable) (invoiceIds : Array InvoiceId) :
    Array InvoiceSentId :=
  -- Placeholder ids; replaced by the real `InvoiceSent` rows once sending is implemented.
  invoiceIds.map fun _ =>
    { value := { value := "00000000-0000-0000-0000-000000000000" } }

end InvoicingService.Operations
