module

public import AppFrame
public import AppFrame.UserService

open AppFrame
open AppFrame.Repository.Queryable
open AppFrame.Repository
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

namespace InvoicingService

public structure CustomerId where
  value : Primitives.UuidV7
  deriving DbColumn

@[db_write_guard (tenantId),
  db_order (name),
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

@[db_relation, expose]
public def Customer.tenantRel : Relations.Relation Customer UserService.Tenant :=
  { name := "tenant"
    cardinality := .one
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

deriving instance DbTable, DbQueryable, DbKeys, DbInsertable, DbPatchable, DbMergeable, DbDeleteable for Customer

end InvoicingService
