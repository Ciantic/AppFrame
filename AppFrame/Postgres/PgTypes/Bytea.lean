namespace Postgres.PgTypes

/-- PostgreSQL `bytea`. -/
structure Bytea where
  value : ByteArray
  deriving BEq

instance : Repr Bytea where
  reprPrec v _ := f!"Bytea.mk {repr v.value.toList}"

end Postgres.PgTypes
