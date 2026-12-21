module

public import AppFrame
public import AppFrame.Database
public import AppFrame.UserService.Primitives
public import AppFrame.UserService.Models

namespace AppFrame.UserService

public opaque schema (b : AppFrame.Sql.Backend)
    [AppFrame.Sql.Table b Tenant]
    [AppFrame.Sql.Table b User]
    [AppFrame.Sql.Table b Role]
    [AppFrame.Sql.Table b Membership]
    [AppFrame.Sql.Table b UserSession]
    [AppFrame.Sql.Table b ApiKey] : AppFrame.ServiceSchema b := .of [
  .table Tenant,
  .table User,
  .table Role,
  .table Membership,
  .table UserSession,
  .table ApiKey
]

end AppFrame.UserService
