module

public import AppFrame

namespace ExampleCustomRepositoryPermissions

open AppFrame
open AppFrame.Postgres
open AppFrame.Repository
open AppFrame.Repository.Queryable
open AppFrame.Repository.Insertable
open AppFrame.Repository.Patchable
open AppFrame.Repository.Deleteable

public structure EstateId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq, Repr

public structure BuildingId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq, Repr

public structure UserId where
  value : Primitives.UuidV7
  deriving DbColumn, BEq, DecidableEq, Repr

@[db_query_ops id (eq, any)]
public structure Estate where
  id : EstateId
  name : String
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbDeleteable, BEq, Repr

@[db_query_ops id (eq, any), db_query_ops estateId (eq, any)]
public structure Building where
  id : BuildingId
  estateId : EstateId
  name : String
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbDeleteable, BEq, Repr

public structure EstateMember where
  estateId : EstateId
  userId : UserId
  deriving DbTable, DbKeys, DbInsertable

public structure BuildingMember where
  buildingId : BuildingId
  userId : UserId
  deriving DbTable, DbKeys, DbInsertable

public def postgresSchema : List Postgres.TableSchema := [
  Postgres.Table.schema Estate,
  Postgres.Table.schema Building,
  Postgres.Table.schema EstateMember,
  Postgres.Table.schema BuildingMember
]

end ExampleCustomRepositoryPermissions