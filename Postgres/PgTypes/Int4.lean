namespace Postgres.PgTypes

/-- PostgreSQL `int4` (alias `integer`). -/
structure Int4 where
  value : Int32
  deriving Repr, BEq

end Postgres.PgTypes
