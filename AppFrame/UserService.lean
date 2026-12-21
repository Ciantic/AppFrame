module

public import AppFrame
public import AppFrame.Database
public import AppFrame.UserService.Primitives
public import AppFrame.UserService.Models

namespace AppFrame.UserService

public def tables : List AppFrame.Sql.TableSchema := [
  AppFrame.Sql.Table.schema Tenant,
  AppFrame.Sql.Table.schema User,
  AppFrame.Sql.Table.schema Role,
  AppFrame.Sql.Table.schema Membership,
  AppFrame.Sql.Table.schema UserSession,
  AppFrame.Sql.Table.schema ApiKey
]

public inductive Schema

public instance : AppFrame.ServiceSchema Schema where
  tables := UserService.tables

end AppFrame.UserService
