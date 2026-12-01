module

public import AppFrame.Common
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.InvoiceSent

open AppFrame

namespace InvoicingService

public structure InvoiceRowSentId where
  value : Common.Uuid
  deriving Common.Primitive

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
  deriving Common.Model, Postgres.Table

@[expose]
public def InvoiceSent.rowsRel : Common.Relation InvoiceSent InvoiceRowSent :=
  { name := "rows", cardinality := .many, includable := true }

end InvoicingService
