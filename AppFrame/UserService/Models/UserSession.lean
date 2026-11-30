import Std.Time
import AppFrame.Common
import AppFrame.UserService.Primitives
import AppFrame.UserService.Models.User

namespace UserService

structure UserSessionId where
  value : Common.Uuid
  deriving Common.Primitive

structure UserSession where
  id : UserSessionId
  userId : UserId
  tokenHash : SessionToken
  expiresAt : Std.Time.Timestamp
  revokedAt : Option Std.Time.Timestamp := none
  createdAt : Common.CreatedAt
  updatedAt : Common.UpdatedAt
  deriving Common.Model, Postgres.Table

def UserSession.userRel : Common.Relation UserSession User :=
  { name := "user", cardinality := .one }

def User.sessionsRel : Common.Relation User UserSession :=
  { name := "sessions", cardinality := .many }

end UserService
