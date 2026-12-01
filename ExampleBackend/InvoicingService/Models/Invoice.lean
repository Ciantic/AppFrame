module

public import Std.Time
public import AppFrame
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Primitives
public import ExampleBackend.InvoicingService.Models.Customer
public import ExampleBackend.InvoicingService.Models.Seller

open AppFrame

namespace InvoicingService

public structure InvoiceId where
  value : Primitives.Uuid
  deriving Primitive

public structure Invoice where
  id : InvoiceId
  tenantId : UserService.TenantId
  number : Option String := none
  customerId : Option CustomerId := none
  sellerId : Option SellerId := none
  language : Option Primitives.LanguageCode := none
  issueDate : Option Std.Time.PlainDate := none
  dueDate : Option Std.Time.PlainDate := none
  netAmount : Money := { amount := 0.0 }
  taxAmount : Money := { amount := 0.0 }
  totalAmount : Money := { amount := 0.0 }
  notes : Option String := none
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  deletedAt : Primitives.DeletedAt := {}
  version : Primitives.Version := {}
  deriving Model, Postgres.Table

@[expose]
public def Invoice.tenantRel : Relations.Relation Invoice UserService.Tenant :=
  { name := "tenant", cardinality := .one }

@[expose]
public def Invoice.customerRel : Relations.Relation Invoice Customer :=
  { name := "customer", cardinality := .optionalOne, includable := true }

@[expose]
public def Customer.invoicesRel : Relations.Relation Customer Invoice :=
  { name := "invoices", cardinality := .many, includable := true }

@[expose]
public def Invoice.sellerRel : Relations.Relation Invoice Seller :=
  { name := "seller", cardinality := .optionalOne }

end InvoicingService
