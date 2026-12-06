module

public import AppFrame
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.Invoice

open AppFrame

namespace InvoicingService

public structure InvoiceRowId where
  value : Primitives.Uuid
  deriving DbColumn

public structure InvoiceRow where
  id : InvoiceRowId
  tenantId : UserService.TenantId
  invoiceId : InvoiceId
  description : Option String := none
  quantity : Option Float := none
  unit : Option String := none
  unitPrice : Option Money := none
  taxRate : Option TaxRate := none
  netAmount : Money := { amount := 0 }
  taxAmount : Money := { amount := 0 }
  totalAmount : Money := { amount := 0 }
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving DbTable

@[expose]
public def Invoice.rowsRel : Relations.Relation Invoice InvoiceRow :=
  { name := "rows", cardinality := .many, includable := true,
    joinColumns := [("tenantId", "tenantId"), ("id", "invoiceId")] }

end InvoicingService
