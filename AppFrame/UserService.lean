module

public import AppFrame.Common
public import AppFrame.UserService.Primitives
public import AppFrame.UserService.Models

namespace UserService

public def postgresSchema : List Postgres.TableSchema := [
  Postgres.Table.schema Tenant,
  Postgres.Table.schema User,
  Postgres.Table.schema Role,
  Postgres.Table.schema Membership,
  Postgres.Table.schema UserSession
]

end UserService
