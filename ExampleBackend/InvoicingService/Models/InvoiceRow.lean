module

public import AppFrame.Common
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.Invoice

open AppFrame

namespace InvoicingService

public structure InvoiceRowId where
  value : Common.Uuid
  deriving Common.Primitive

public structure InvoiceRow where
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

@[expose]
public def Invoice.rowsRel : Common.Relation Invoice InvoiceRow :=
  { name := "rows", cardinality := .many, includable := true }

end InvoicingService
