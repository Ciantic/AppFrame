module

namespace Postgres.PgTypes

/-- PostgreSQL `int8` (alias `bigint`). -/
public structure Int8 where
  value : Int64
  deriving Repr, BEq

end Postgres.PgTypes
