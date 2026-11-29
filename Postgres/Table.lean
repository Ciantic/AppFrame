import Postgres.Column

namespace Postgres

/-- Referential action for foreign keys. -/
inductive OnDeleteAction where
  | noAction
  | restrict
  | cascade
  | setNull
  | setDefault
  deriving Repr, BEq, DecidableEq

namespace OnDeleteAction

def toSql : OnDeleteAction → String
  | .noAction => "NO ACTION"
  | .restrict => "RESTRICT"
  | .cascade => "CASCADE"
  | .setNull => "SET NULL"
  | .setDefault => "SET DEFAULT"

instance : ToString OnDeleteAction where
  toString := toSql

end OnDeleteAction

/-- Foreign key constraint on a PostgreSQL table. -/
structure ForeignKey where
  columns : List String
  refTable : String
  refColumns : List String
  onDelete : OnDeleteAction := .noAction
  name : Option String := none
  deriving Repr, BEq

/-- Index definition on a PostgreSQL table. -/
structure Index where
  columns : List String
  unique : Bool := false
  name : Option String := none
  whereSql : Option String := none
  deriving Repr, BEq

/-- Schema definition for a PostgreSQL table. -/
structure TableSchema where
  name : String
  schemaName : String := "public"
  columns : List Column := []
  primaryKey : List String := []
  ownerTenantColumn : Option String := none
  rlsEnabled : Bool := false
  uniqueConstraints : List (List String) := []
  indexes : List Index := []
  foreignKeys : List ForeignKey := []
  deriving Repr, BEq

/-- Typeclass associating a Lean model type with its PostgreSQL `TableSchema`. -/
class Table (α : Type) where
  schema : TableSchema

end Postgres
