module

namespace Postgres.PgTypes

/-- PostgreSQL `float4` (alias `real`). -/
public structure Float4 where
  value : Float32
  deriving Repr, BEq

end Postgres.PgTypes
