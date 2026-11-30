import AppFrame.Common
import AppFrame.UserService
import ExampleBackend.InvoicingService.Primitives
import ExampleBackend.InvoicingService.Models.InvoiceSent

namespace InvoicingService

structure InvoiceRowSentId where
  value : Common.Uuid
  deriving Common.Primitive

structure InvoiceRowSent where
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

def InvoiceSent.rowsRel : Common.Relation InvoiceSent InvoiceRowSent :=
  { name := "rows", cardinality := .many, includable := true }

end InvoicingService
