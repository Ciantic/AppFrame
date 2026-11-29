import Std.Time
import Common
import UserService
import InvoicingService.Primitives
import InvoicingService.Models.Customer
import InvoicingService.Models.Seller

namespace InvoicingService

structure InvoiceId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq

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
  createdAt : Std.Time.Timestamp
  updatedAt : Std.Time.Timestamp
  deletedAt : Option Std.Time.Timestamp := none
  version : Int64 := 0
  deriving Repr, BEq

end InvoicingService
