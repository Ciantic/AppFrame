module

public import AppFrame
public import AppFrame.UserService.Primitives
public import AppFrame.UserService.Models

namespace AppFrame.UserService

public def postgresSchema : List AppFrame.Postgres.TableSchema := [
  AppFrame.Postgres.Table.schema Tenant,
  AppFrame.Postgres.Table.schema User,
  AppFrame.Postgres.Table.schema Role,
  AppFrame.Postgres.Table.schema Membership,
  AppFrame.Postgres.Table.schema UserSession,
  AppFrame.Postgres.Table.schema ApiKey
]

end AppFrame.UserService
