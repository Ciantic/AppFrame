module

public import AppFrame
public import AppFrame.UserService

open AppFrame

namespace InvoicingService

public structure SellerId where
  value : Primitives.Uuid
  deriving Primitive

public structure Seller where
  id : SellerId
  tenantId : UserService.TenantId
  name : String
  businessId : String
  eInvoiceAddress : Option String := none
  eInvoiceOperator : Option String := none
  language : Option Primitives.LanguageCode := none
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving Model, Postgres.Table

end InvoicingService
