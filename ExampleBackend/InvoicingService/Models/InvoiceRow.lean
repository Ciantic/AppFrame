import AppFrame.Common
import AppFrame.UserService
import ExampleBackend.InvoicingService.Primitives
import ExampleBackend.InvoicingService.Models.Invoice

namespace InvoicingService

structure InvoiceRowId where
  value : Common.Uuid
  deriving Common.Primitive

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
  deriving Common.Model, Postgres.Table

def Invoice.rowsRel : Common.Relation Invoice InvoiceRow :=
  { name := "rows", cardinality := .many, includable := true }

end InvoicingService
