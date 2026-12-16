module

public import AppFrame
public import AppFrame.UserService

open AppFrame

namespace InvoicingService

public structure SellerId where
  value : Primitives.UuidV7
  deriving DbColumn

@[db_write_guard (tenantId)]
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

@[db_relation, expose]
public def Seller.tenantRel : Relations.Relation Seller UserService.Tenant :=
  { name := "tenant"
    cardinality := .one
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

deriving instance DbTable for Seller

end InvoicingService
