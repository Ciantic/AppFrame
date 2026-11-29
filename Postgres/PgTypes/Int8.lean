namespace Postgres.PgTypes

/-- PostgreSQL `int8` (alias `bigint`). -/
structure Int8 where
  value : Int64
  deriving Repr, BEq

end Postgres.PgTypes
