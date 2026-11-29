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
  createdAt : Common.CreatedAt
  updatedAt : Common.UpdatedAt
  version : Common.Version := {}
  deriving Repr, BEq, DecidableEq

end InvoicingService
