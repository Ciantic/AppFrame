import Std.Time
import Common
import UserService
import InvoicingService.Primitives
import InvoicingService.Models.Customer
import InvoicingService.Models.Seller

namespace InvoicingService

structure InvoiceId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq, Common.ToJsonTransparent, Common.FromJsonTransparent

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
  deriving Repr, BEq, Lean.ToJson, Lean.FromJson

def Invoice.tenantRel : Common.Relation Invoice UserService.Tenant :=
  { name := "tenant", cardinality := .one }

def Invoice.customerRel : Common.Relation Invoice Customer :=
  { name := "customer", cardinality := .optionalOne, includable := true }

def Customer.invoicesRel : Common.Relation Customer Invoice :=
  { name := "invoices", cardinality := .many, includable := true }

def Invoice.sellerRel : Common.Relation Invoice Seller :=
  { name := "seller", cardinality := .optionalOne }

end InvoicingService
