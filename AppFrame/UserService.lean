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
    [AppFrame.Sql.Table b ApiKey] : AppFrame.ServiceSchema := .of [
  .table (b := b) Tenant,
  .table (b := b) User,
  .table (b := b) Role,
  .table (b := b) Membership,
  .table (b := b) UserSession,
  .table (b := b) ApiKey
]

end AppFrame.UserService
