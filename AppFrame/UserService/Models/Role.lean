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

public structure RoleId where
  value : AppFrame.Primitives.UuidV7
  deriving DbColumn

@[db_order (name),
  db_query_ops {
    id : (eq, any),
    name : (eq, iLike)
  }]
public structure Role where
  id : RoleId
  name : String
  deriving DbTable, DbQueryable, DbKeys, DbInsertable, DbPatchable, DbMergeable, DbDeleteable

end AppFrame.UserService
