import Std.Time
import AppFrame.Common
import AppFrame.UserService
import ExampleBackend.InvoicingService.Primitives
import ExampleBackend.InvoicingService.Models.Customer
import ExampleBackend.InvoicingService.Models.Seller

namespace InvoicingService

structure InvoiceId where
  value : Common.Uuid
  deriving Common.Primitive

structure Invoice where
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

def Invoice.tenantRel : Common.Relation Invoice UserService.Tenant :=
  { name := "tenant", cardinality := .one }

def Invoice.customerRel : Common.Relation Invoice Customer :=
  { name := "customer", cardinality := .optionalOne, includable := true }

def Customer.invoicesRel : Common.Relation Customer Invoice :=
  { name := "invoices", cardinality := .many, includable := true }

def Invoice.sellerRel : Common.Relation Invoice Seller :=
  { name := "seller", cardinality := .optionalOne }

end InvoicingService
