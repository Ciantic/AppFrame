module

namespace Postgres.PgTypes

/-- PostgreSQL `int2` (alias `smallint`). -/
public structure Int2 where
  value : Int16
  deriving Repr, BEq

end Postgres.PgTypes
