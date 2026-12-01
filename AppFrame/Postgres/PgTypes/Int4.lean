module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `int4` (alias `integer`). -/
public structure Int4 where
  value : Int32
  deriving Repr, BEq

end AppFrame.Postgres.PgTypes
