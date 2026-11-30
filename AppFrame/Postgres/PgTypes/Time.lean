import Std.Time

namespace Postgres.PgTypes

/-- PostgreSQL `time`. -/
structure Time where
  value : Std.Time.PlainTime
  deriving Repr, BEq

end Postgres.PgTypes
