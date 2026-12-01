module

namespace AppFrame.Postgres.PgTypes

/-- PostgreSQL `bytea`. -/
public structure Bytea where
  value : ByteArray
  deriving BEq

public instance : Repr Bytea where
  reprPrec v _ := f!"Bytea.mk {repr v.value.toList}"

end AppFrame.Postgres.PgTypes
