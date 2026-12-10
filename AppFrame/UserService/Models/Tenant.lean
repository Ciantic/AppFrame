module

public import AppFrame

namespace AppFrame.UserService

public structure TenantId where
  value : AppFrame.Primitives.UuidV7
  deriving AppFrame.DbColumn

public instance : AppFrame.Postgres.PgTenantKey TenantId where

public structure Tenant where
  id : TenantId
  name : String
  deriving AppFrame.DbTable, AppFrame.Repository.DbKeys, AppFrame.Repository.Insertable.DbInsertable

end AppFrame.UserService
