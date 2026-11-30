module

public import Std.Time

namespace Postgres.PgTypes

/-- PostgreSQL `date`. -/
public structure Date where
  value : Std.Time.PlainDate
  deriving Repr, BEq

end Postgres.PgTypes
