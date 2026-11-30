import AppFrame.Common
import AppFrame.UserService

namespace InvoicingService

structure SellerId where
  value : Common.Uuid
  deriving Common.Primitive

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
  deriving Common.Model, Postgres.Table

end InvoicingService
