import Std.Time

namespace Postgres.PgTypes

/-- PostgreSQL `date`. -/
structure Date where
  value : Std.Time.PlainDate
  deriving Repr, BEq

end Postgres.PgTypes
