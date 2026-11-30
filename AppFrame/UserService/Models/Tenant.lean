module

public import AppFrame.Common

namespace UserService

public structure TenantId where
  value : Common.Uuid
  deriving Common.Primitive

public instance : Postgres.PgTenantKey TenantId where

public structure Tenant where
  id : TenantId
  name : String
  deriving Common.Model, Postgres.Table

end UserService
