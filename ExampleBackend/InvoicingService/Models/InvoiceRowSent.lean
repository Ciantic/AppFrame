module

public import AppFrame
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.InvoiceSent

open AppFrame

namespace InvoicingService

public structure InvoiceRowSentId where
  value : Primitives.Uuid
  deriving Primitive

public structure InvoiceRowSent where
  id : InvoiceRowSentId
  tenantId : UserService.TenantId
  invoiceSentId : InvoiceSentId
  description : String
  quantity : Float
  unit : String
  unitPrice : Money
  taxRate : TaxRate
  netAmount : Money := { amount := 0.0 }
  taxAmount : Money := { amount := 0.0 }
  totalAmount : Money := { amount := 0.0 }
  deriving Model, Postgres.Table

@[expose]
public def InvoiceSent.rowsRel : Relations.Relation InvoiceSent InvoiceRowSent :=
  { name := "rows", cardinality := .many, includable := true }

end InvoicingService
