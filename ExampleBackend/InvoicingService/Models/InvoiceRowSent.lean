module

public import AppFrame
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.InvoiceSent

open AppFrame

namespace InvoicingService

public structure InvoiceRowSentId where
  value : Primitives.UuidV7
  deriving DbColumn

@[db_write_guard (tenantId)]
public structure InvoiceRowSent where
  id : InvoiceRowSentId
  tenantId : UserService.TenantId
  invoiceSentId : InvoiceSentId
  description : String
  quantity : Float
  unit : String
  unitPrice : Money
  taxRate : TaxRate
  netAmount : Money := { amount := 0 }
  taxAmount : Money := { amount := 0 }
  totalAmount : Money := { amount := 0 }

@[db_relation, expose]
public def InvoiceRowSent.tenantRel : Relations.Relation InvoiceRowSent UserService.Tenant :=
  { name := "tenant"
    cardinality := .one
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def InvoiceRowSent.invoiceSentRel : Relations.Relation InvoiceRowSent InvoiceSent :=
  { name := "invoiceSent"
    cardinality := .one
    joinColumns := [("tenantId", "tenantId"), ("invoiceSentId", "id")]
    foreignKey := some { onDelete := .cascade } }

@[db_relation, expose]
public def InvoiceSent.rowsRel : Relations.Relation InvoiceSent InvoiceRowSent :=
  InvoiceRowSent.invoiceSentRel.inverse (name := "rows") (cardinality := .many) (includable := true)

deriving instance DbTable for InvoiceRowSent

end InvoicingService
