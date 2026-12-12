module

public import AppFrame

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

namespace AppFrame.UserService

public structure TenantId where
  value : AppFrame.Primitives.UuidV7
  deriving AppFrame.DbColumn

public instance : AppFrame.Postgres.PgTenantKey TenantId where

@[db_order (name),
  db_query_ops id (eq, any),
  db_query_ops name (eq, iLike)]
public structure Tenant where
  id : TenantId
  name : String
  deriving DbTable, DbQueryable, DbKeys, DbInsertable, DbPatchable, DbMergeable, DbDeleteable

end AppFrame.UserService
