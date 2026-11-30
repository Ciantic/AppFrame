import AppFrame.Common

namespace UserService

structure TenantId where
  value : Common.Uuid
  deriving Common.Primitive

instance : Postgres.PgTenantKey TenantId where

structure Tenant where
  id : TenantId
  name : String
  deriving Common.Model, Postgres.Table

end UserService
