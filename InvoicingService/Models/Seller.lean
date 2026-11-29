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
  createdAt : Common.CreatedAt
  updatedAt : Common.UpdatedAt
  version : Common.Version := {}
  deriving Repr, BEq, DecidableEq

end InvoicingService
