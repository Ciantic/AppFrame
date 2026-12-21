module

public import AppFrame
public import AppFrame.Postgres

namespace ExampleCustomRepositoryPermissions

open AppFrame
open AppFrame.Sql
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

@[db_query_ops { id : (eq, any) }]
public structure Estate where
  id : EstateId
  name : String
  deriving DbTable, DbKeys, DbQueryable, DbInsertable, DbPatchable, DbDeleteable, BEq, Repr

@[db_query_ops { id, estateId : (eq, any) }]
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

public def tables : List Sql.TableSchema := [
  Sql.Table.schema (b := .postgres) Estate,
  Sql.Table.schema (b := .postgres) Building,
  Sql.Table.schema (b := .postgres) EstateMember,
  Sql.Table.schema (b := .postgres) BuildingMember
]

end ExampleCustomRepositoryPermissions