namespace Postgres.PgTypes

/-- PostgreSQL `float4` (alias `real`). -/
structure Float4 where
  value : Float32
  deriving Repr, BEq

end Postgres.PgTypes
