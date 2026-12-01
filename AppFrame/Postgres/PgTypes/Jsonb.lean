module

public import Lean.Data.Json

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `jsonb`. -/
public structure Jsonb where
  value : Lean.Json
  deriving BEq

public instance : Repr Jsonb where
  reprPrec v _ := f!"Jsonb.mk {repr v.value.compress}"

end AppFrame.Postgres.PgTypes
