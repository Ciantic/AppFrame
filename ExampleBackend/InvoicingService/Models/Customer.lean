module

public import AppFrame
public import AppFrame.UserService

open AppFrame

namespace InvoicingService

public structure CustomerId where
  value : Primitives.Uuid
  deriving DbColumn

public structure Customer where
  id : CustomerId
  tenantId : UserService.TenantId
  name : String
  email : Primitives.EmailAddress
  address : String
  businessId : String
  eInvoiceAddress : Option String := none
  eInvoiceOperator : Option String := none
  language : Option Primitives.LanguageCode := none
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving DbTable

end InvoicingService
