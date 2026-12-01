module

public import AppFrame.Common

namespace AppFrame.UserService

public structure TenantId where
  value : AppFrame.Common.Uuid
  deriving AppFrame.Common.Primitive

public instance : AppFrame.Postgres.PgTenantKey TenantId where

public structure Tenant where
  id : TenantId
  name : String
  deriving AppFrame.Common.Model, AppFrame.Postgres.Table

end AppFrame.UserService
