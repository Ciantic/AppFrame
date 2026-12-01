module

public import Std.Time
public import AppFrame
public import AppFrame.UserService.Primitives
public import AppFrame.UserService.Models.User

namespace AppFrame.UserService

public structure UserSessionId where
  value : AppFrame.Primitives.Uuid
  deriving AppFrame.Primitive

public structure UserSession where
  id : UserSessionId
  userId : UserId
  tokenHash : SessionToken
  expiresAt : Std.Time.Timestamp
  revokedAt : Option Std.Time.Timestamp := none
  createdAt : AppFrame.Primitives.CreatedAt
  updatedAt : AppFrame.Primitives.UpdatedAt
  deriving AppFrame.Model, AppFrame.Postgres.Table

@[expose]
public def UserSession.userRel : AppFrame.Relations.Relation UserSession User :=
  { name := "user", cardinality := .one }

@[expose]
public def User.sessionsRel : AppFrame.Relations.Relation User UserSession :=
  { name := "sessions", cardinality := .many }

end AppFrame.UserService
