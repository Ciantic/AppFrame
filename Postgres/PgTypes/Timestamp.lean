import Std.Time

namespace Postgres.PgTypes

/-- PostgreSQL `timestamp`. -/
structure Timestamp where
  value : Std.Time.PlainDateTime
  deriving Repr, BEq

end Postgres.PgTypes
