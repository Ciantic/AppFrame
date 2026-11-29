import Common
import UserService
import InvoicingService.Primitives
import InvoicingService.Models.InvoiceSent

namespace InvoicingService

structure InvoiceRowSentId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq, Common.ToJsonTransparent, Common.FromJsonTransparent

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
  deriving Repr, BEq, Lean.ToJson, Lean.FromJson

def InvoiceSent.rowsRel : Common.Relation InvoiceSent InvoiceRowSent :=
  { name := "rows", cardinality := .many, includable := true }

end InvoicingService
