module

public import AppFrame
public import AppFrame.UserService

open AppFrame
open AppFrame.Repository.Queryable
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable

namespace InvoicingService

public structure CustomerId where
  value : Primitives.Uuid
  deriving DbColumn

@[db_order (name),
  db_query_ops id (eq, any),
  db_query_ops tenantId (eq),
  db_query_ops name (eq, iLike)]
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
  deriving DbTable, DbQueryable, DbKeys, DbInsertable, DbPatchable

end InvoicingService
