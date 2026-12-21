module

-- Deliberately imports ONLY `AppFrame` (never `AppFrame.Postgres`, `AppFrame.Sqlite`, or `AppFrame.SQLx`).
public import AppFrame

namespace AppFrameTests.ModelIsolation

open AppFrame
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Mergeable
open AppFrame.Repository.Deleteable

public structure IsolatedId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq, Repr

@[db_order (title),
  db_query_ops {
    id : (eq, any),
    title : (eq, startsWith, contains)
  }]
public structure IsolatedNote where
  id : IsolatedId
  title : String
  tags : List String := []
  createdAt : Primitives.CreatedAt
  updatedAt : Primitives.UpdatedAt
  version : Primitives.Version := {}
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbMergeable, DbDeleteable, BEq, Repr

end AppFrameTests.ModelIsolation
