module

public import AppFrame.Common
public import AppFrame.UserService

open AppFrame

namespace InvoicingService

public structure CustomerId where
  value : Common.Uuid
  deriving Common.Primitive

public structure Customer where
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
  deriving Common.Model, Postgres.Table

end InvoicingService
