import Std.Time
import Common
import UserService
import InvoicingService.Primitives
import InvoicingService.Models.Invoice

namespace InvoicingService

structure InvoiceRowId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq

structure InvoiceRow where
  id : InvoiceRowId
  tenantId : UserService.TenantId
  invoiceId : InvoiceId
  description : Option String := none
  quantity : Option Float := none
  unit : Option String := none
  unitPrice : Option Money := none
  taxRate : Option TaxRate := none
  netAmount : Money := { amount := 0.0 }
  taxAmount : Money := { amount := 0.0 }
  totalAmount : Money := { amount := 0.0 }
  createdAt : Std.Time.Timestamp
  updatedAt : Std.Time.Timestamp
  version : Int64 := 0
  deriving Repr, BEq

def Invoice.rowsRel : Common.Relation Invoice InvoiceRow :=
  { name := "rows", cardinality := .many, includable := true }

end InvoicingService
