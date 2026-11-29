import Lean.Data.Json

namespace Postgres.PgTypes

/-- PostgreSQL `jsonb`. -/
structure Jsonb where
  value : Lean.Json
  deriving BEq

instance : Repr Jsonb where
  reprPrec v _ := f!"Jsonb.mk {repr v.value.compress}"

end Postgres.PgTypes
