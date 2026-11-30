namespace Postgres.PgTypes

/-- PostgreSQL `float8` (alias `double precision`). -/
structure Float8 where
  value : Float
  deriving Repr, BEq

end Postgres.PgTypes
