import Std.Time

namespace Postgres.PgTypes

/-- PostgreSQL `timestamptz`. -/
structure Timestamptz where
  value : Std.Time.Timestamp
  deriving Repr, BEq

end Postgres.PgTypes
