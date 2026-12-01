module

public import Std.Time
public import AppFrame.Common
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.Customer
public import ExampleBackend.InvoicingService.Models.Seller

open AppFrame

namespace InvoicingService

public structure InvoiceId where
  value : Common.Uuid
  deriving Common.Primitive

public structure Invoice where
  id : InvoiceId
  tenantId : UserService.TenantId
  number : Option String := none
  customerId : Option CustomerId := none
  sellerId : Option SellerId := none
  language : Option Common.LanguageCode := none
  issueDate : Option Std.Time.PlainDate := none
  dueDate : Option Std.Time.PlainDate := none
  netAmount : Money := { amount := 0.0 }
  taxAmount : Money := { amount := 0.0 }
  totalAmount : Money := { amount := 0.0 }
  notes : Option String := none
  createdAt : Common.CreatedAt
  updatedAt : Common.UpdatedAt
  deletedAt : Common.DeletedAt := {}
  version : Common.Version := {}
  deriving Common.Model, Postgres.Table

@[expose]
public def Invoice.tenantRel : Common.Relation Invoice UserService.Tenant :=
  { name := "tenant", cardinality := .one }

@[expose]
public def Invoice.customerRel : Common.Relation Invoice Customer :=
  { name := "customer", cardinality := .optionalOne, includable := true }

@[expose]
public def Customer.invoicesRel : Common.Relation Customer Invoice :=
  { name := "invoices", cardinality := .many, includable := true }

@[expose]
public def Invoice.sellerRel : Common.Relation Invoice Seller :=
  { name := "seller", cardinality := .optionalOne }

end InvoicingService
