import Std.Time
import Common
import UserService

namespace InvoicingService

structure SellerId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq

structure Seller where
  id : SellerId
  tenantId : UserService.TenantId
  name : String
  businessId : String
  eInvoiceAddress : Option String := none
  eInvoiceOperator : Option String := none
  language : Option Common.LanguageCode := none
  createdAt : Std.Time.Timestamp
  updatedAt : Std.Time.Timestamp
  version : Int64 := 0
  deriving Repr, BEq, DecidableEq

end InvoicingService
