module

public import AppFrame

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

namespace AppFrame.UserService

public structure UserId where
  value : AppFrame.Primitives.UuidV7
  deriving DbColumn

@[db_order (userName),
  db_query_ops {
    id : (eq, any),
    userName : (eq, iLike)
  }]
public structure User where
  id : UserId
  userName : String
  email : Option AppFrame.Primitives.EmailAddress := none
  displayName : Option String := none
  deriving DbTable, DbQueryable, DbKeys, DbInsertable, DbPatchable, DbMergeable, DbDeleteable

end AppFrame.UserService
