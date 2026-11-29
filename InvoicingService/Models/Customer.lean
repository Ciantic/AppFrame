import Std.Time
import Common
import UserService

namespace InvoicingService

structure CustomerId where
  value : Common.Uuid
  deriving Repr, BEq, DecidableEq

structure Customer where
  id : CustomerId
  tenantId : UserService.TenantId
  name : String
  email : Common.EmailAddress
  address : String
  businessId : String
  eInvoiceAddress : Option String := none
  eInvoiceOperator : Option String := none
  language : Option Common.LanguageCode := none
  createdAt : Std.Time.Timestamp
  updatedAt : Std.Time.Timestamp
  version : Int64 := 0
  deriving Repr, BEq, DecidableEq

end InvoicingService
