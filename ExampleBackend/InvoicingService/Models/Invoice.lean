module

public import Std.Time
public import AppFrame
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.Customer
public import ExampleBackend.InvoicingService.Models.Seller

open AppFrame
open AppFrame.Repository.Queryable
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

namespace InvoicingService

public structure InvoiceId where
  value : Primitives.UuidV7
  deriving DbColumn

@[db_write_guard (tenantId),
  db_order (number, issueDate, dueDate, totalAmount, createdAt, updatedAt),
  db_query_ops {
    id : (eq, any),
    tenantId : (eq),
    number : (eq, startsWith, iLike, isNull),
    customerId : (eq, any, isNull),
    sellerId, language : (eq, isNull),
    issueDate, dueDate : (eq, gte, lte, between, isNull),
    netAmount, taxAmount, totalAmount : (eq, gt, gte, lt, lte, between),
    notes : (iLike, contains, isNull),
    createdAt : (gte, lte, between),
    updatedAt : (gte, lte),
    deletedAt : (isNull)
  }]
public structure Invoice where
  id : InvoiceId
  tenantId : UserService.TenantId
  number : Option String := none
  customerId : Option CustomerId := none
  sellerId : Option SellerId := none
  language : Option Primitives.LanguageCode := none
  issueDate : Option Std.Time.PlainDate := none
  dueDate : Option Std.Time.PlainDate := none
  netAmount : Money := { amount := 0 }
  taxAmount : Money := { amount := 0 }
  totalAmount : Money := { amount := 0 }
  notes : Option String := none
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}

@[db_relation, expose]
public def Invoice.tenantRel : Relations.Relation Invoice UserService.Tenant :=
  { name := "tenant"
    cardinality := .one
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def Invoice.customerRel : Relations.Relation Invoice Customer :=
  { name := "customer"
    cardinality := .optionalOne
    includable := true
    joinColumns := [("tenantId", "tenantId"), ("customerId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def Customer.invoicesRel : Relations.Relation Customer Invoice :=
  Invoice.customerRel.inverse (name := "invoices") (cardinality := .many) (includable := true)

@[db_relation, expose]
public def Invoice.sellerRel : Relations.Relation Invoice Seller :=
  { name := "seller"
    cardinality := .optionalOne
    joinColumns := [("tenantId", "tenantId"), ("sellerId", "id")]
    foreignKey := some {} }

deriving instance DbTable, DbQueryable, DbKeys, DbInsertable, DbPatchable, DbMergeable, DbDeleteable for Invoice

end InvoicingService
