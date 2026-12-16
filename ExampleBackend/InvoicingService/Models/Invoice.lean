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
  db_query_ops id (eq, any),
  db_query_ops tenantId (eq),
  db_query_ops number (eq, startsWith, iLike, isNull),
  db_query_ops customerId (eq, any, isNull),
  db_query_ops sellerId (eq, isNull),
  db_query_ops language (eq, isNull),
  db_query_ops issueDate (eq, gte, lte, between, isNull),
  db_query_ops dueDate (eq, gte, lte, between, isNull),
  db_query_ops netAmount (eq, gt, gte, lt, lte, between),
  db_query_ops taxAmount (eq, gt, gte, lt, lte, between),
  db_query_ops totalAmount (eq, gt, gte, lt, lte, between),
  db_query_ops notes (iLike, contains, isNull),
  db_query_ops createdAt (gte, lte, between),
  db_query_ops updatedAt (gte, lte),
  db_query_ops deletedAt (isNull)]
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
