module

public import AppFrame
public import AppFrame.Database
public import AppFrame.UserService.Primitives
public import AppFrame.UserService.Models

namespace AppFrame.UserService

public opaque schema : AppFrame.ServiceSchema := .of [
  .table Tenant,
  .table User,
  .table Role,
  .table Membership,
  .table UserSession,
  .table ApiKey
]

end AppFrame.UserService
