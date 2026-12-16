module

public import Std.Time
public import AppFrame
public import AppFrame.UserService.Primitives.Permission
public import AppFrame.UserService.Models.Tenant

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

namespace AppFrame.UserService

public structure ApiKeyId where
  value : AppFrame.Primitives.UuidV7
  deriving DbColumn

@[db_write_guard (tenantId),
  db_order (name, createdAt),
  db_query_ops id (eq, any),
  db_query_ops tenantId (eq, any),
  db_query_ops name (eq, iLike)]
public structure ApiKey where
  id : ApiKeyId
  tenantId : Option TenantId := none
  name : String
  keyHash : String
  permissions : List Permission := []
  revokedAt : Option Std.Time.Timestamp := none
  createdAt : AppFrame.Primitives.CreatedAt
  updatedAt : AppFrame.Primitives.UpdatedAt

@[db_relation, expose]
public def ApiKey.tenantRel : AppFrame.Relations.Relation ApiKey Tenant :=
  { name := "tenant"
    cardinality := .optionalOne
    joinColumns := [("tenantId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def Tenant.apiKeysRel : AppFrame.Relations.Relation Tenant ApiKey :=
  ApiKey.tenantRel.inverse (name := "apiKeys") (cardinality := .many)

deriving instance DbTable, DbQueryable, DbKeys, DbInsertable, DbPatchable, DbMergeable, DbDeleteable for ApiKey

end AppFrame.UserService
