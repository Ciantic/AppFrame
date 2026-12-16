module

public import AppFrame
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.Invoice

open AppFrame
open AppFrame.Repository.Queryable
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

namespace InvoicingService

public structure InvoiceRowId where
  value : Primitives.UuidV7
  deriving DbColumn

@[db_write_guard (tenantId),
  db_order (totalAmount, quantity, createdAt),
  db_query_ops {
    id : (eq, any),
    tenantId : (eq),
    invoiceId : (eq, any),
    description : (iLike, contains, isNull),
    quantity : (eq, gt, gte, lt, lte, isNull),
    unit : (eq, isNull),
    unitPrice : (eq, gt, gte, lt, lte, isNull),
    taxRate : (eq, isNull),
    netAmount, taxAmount : (eq, gt, gte, lt, lte),
    totalAmount : (eq, gt, gte, lt, lte, between)
  }]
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

@[db_relation, expose]
public def InvoiceRow.tenantRel : Relations.Relation InvoiceRow UserService.Tenant :=
  { name := "tenant"
    cardinality := .one
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def InvoiceRow.invoiceRel : Relations.Relation InvoiceRow Invoice :=
  { name := "invoice"
    cardinality := .one
    joinColumns := [("tenantId", "tenantId"), ("invoiceId", "id")]
    foreignKey := some { onDelete := .cascade } }

@[db_relation, expose]
public def Invoice.rowsRel : Relations.Relation Invoice InvoiceRow :=
  InvoiceRow.invoiceRel.inverse (name := "rows") (cardinality := .many) (includable := true)

deriving instance DbTable, DbQueryable, DbKeys, DbInsertable, DbPatchable, DbMergeable, DbDeleteable for InvoiceRow

end InvoicingService
