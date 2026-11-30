module

namespace Postgres.PgTypes

/-- PostgreSQL `text`. -/
public structure Text where
  value : String
  deriving Repr, BEq

end Postgres.PgTypes
