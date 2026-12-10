module

public import Std.Time
public import AppFrame
public import AppFrame.UserService.Primitives
public import AppFrame.UserService.Models.User

namespace AppFrame.UserService

public structure UserSessionId where
  value : AppFrame.Primitives.UuidV7
  deriving AppFrame.DbColumn

public structure UserSession where
  id : UserSessionId
  userId : UserId
  tokenHash : SessionToken
  expiresAt : Std.Time.Timestamp
  revokedAt : Option Std.Time.Timestamp := none
  createdAt : AppFrame.Primitives.CreatedAt
  updatedAt : AppFrame.Primitives.UpdatedAt

@[db_relation, expose]
public def UserSession.userRel : AppFrame.Relations.Relation UserSession User :=
  { name := "user"
    cardinality := .one
    joinColumns := [("userId", "id")]
    foreignKey := some {} }

@[db_relation, expose]
public def User.sessionsRel : AppFrame.Relations.Relation User UserSession :=
  UserSession.userRel.inverse (name := "sessions") (cardinality := .many)

deriving instance AppFrame.DbTable for UserSession

end AppFrame.UserService
