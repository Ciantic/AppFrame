module

public import Std.Time
public import AppFrame.Common
public import AppFrame.UserService.Primitives
public import AppFrame.UserService.Models.User

namespace AppFrame.UserService

public structure UserSessionId where
  value : AppFrame.Common.Uuid
  deriving AppFrame.Common.Primitive

public structure UserSession where
  id : UserSessionId
  userId : UserId
  tokenHash : SessionToken
  expiresAt : Std.Time.Timestamp
  revokedAt : Option Std.Time.Timestamp := none
  createdAt : AppFrame.Common.CreatedAt
  updatedAt : AppFrame.Common.UpdatedAt
  deriving AppFrame.Common.Model, AppFrame.Postgres.Table

@[expose]
public def UserSession.userRel : AppFrame.Common.Relation UserSession User :=
  { name := "user", cardinality := .one }

@[expose]
public def User.sessionsRel : AppFrame.Common.Relation User UserSession :=
  { name := "sessions", cardinality := .many }

end AppFrame.UserService
