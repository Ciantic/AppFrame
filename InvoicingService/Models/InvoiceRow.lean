import Common
import UserService
import InvoicingService.Primitives
import InvoicingService.Models.Invoice

namespace InvoicingService

structure InvoiceRowId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq, Common.ToJsonTransparent, Common.FromJsonTransparent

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
  createdAt : Common.CreatedAt
  updatedAt : Common.UpdatedAt
  version : Common.Version := {}
  deriving Repr, BEq, Lean.ToJson, Lean.FromJson

def Invoice.rowsRel : Common.Relation Invoice InvoiceRow :=
  { name := "rows", cardinality := .many, includable := true }

end InvoicingService
