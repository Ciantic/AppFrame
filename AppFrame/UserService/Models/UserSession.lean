module

public import Std.Time
public import AppFrame.Common
public import AppFrame.UserService.Primitives
public import AppFrame.UserService.Models.User

namespace UserService

public structure UserSessionId where
  value : Common.Uuid
  deriving Common.Primitive

public structure UserSession where
  id : UserSessionId
  userId : UserId
  tokenHash : SessionToken
  expiresAt : Std.Time.Timestamp
  revokedAt : Option Std.Time.Timestamp := none
  createdAt : Common.CreatedAt
  updatedAt : Common.UpdatedAt
  deriving Common.Model, Postgres.Table

@[expose]
public def UserSession.userRel : Common.Relation UserSession User :=
  { name := "user", cardinality := .one }

@[expose]
public def User.sessionsRel : Common.Relation User UserSession :=
  { name := "sessions", cardinality := .many }

end UserService
