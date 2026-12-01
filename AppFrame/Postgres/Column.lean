module

public import AppFrame.Postgres.PgType

namespace AppFrame.Postgres

/-- Schema definition for a PostgreSQL table column. -/
public structure Column where
  name : String
  pgType : PgTypeKind
  nullable : Bool := false
  primaryKey : Bool := false
  unique : Bool := false
  isOwnerTenant : Bool := false
  defaultSql : Option String := none
  generatedSql : Option String := none
  deriving Repr, BEq

namespace Column

/-- Construct a `Column` by resolving `PgType` and nullability from Lean type `α`. -/
public def of (α : Type) [PgType α] (name : String)
    (primaryKey : Bool := false)
    (unique : Bool := false)
    (isOwnerTenant : Bool := false)
    (defaultSql : Option String := none)
    (generatedSql : Option String := none) : Column where
  name := name
  pgType := PgType.pgType α
  nullable := PgType.nullable α
  primaryKey := primaryKey
  unique := unique
  isOwnerTenant := isOwnerTenant
  defaultSql := defaultSql
  generatedSql := generatedSql

end Column

end AppFrame.Postgres
