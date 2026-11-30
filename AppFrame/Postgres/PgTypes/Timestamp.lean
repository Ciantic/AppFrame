module

public import Std.Time

namespace Postgres.PgTypes

/-- PostgreSQL `timestamp`. -/
public structure Timestamp where
  value : Std.Time.PlainDateTime
  deriving Repr, BEq

end Postgres.PgTypes
