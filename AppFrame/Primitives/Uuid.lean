module

public import AppFrame.Validation
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure Uuid where
  value : String
  deriving Primitive

public instance (priority := high) : AppFrame.Postgres.PgType Uuid where
  pgType := .uuid

public instance (priority := high) : AppFrame.Postgres.ToSqlValue Uuid where
  toSqlValue u := .uuid u.value

public instance (priority := high) : AppFrame.Postgres.FromSqlValue Uuid where
  fromSqlValue
    | .uuid s => .ok ⟨s⟩
    | v => .error s!"expected uuid, got {v.kindName}"

public instance : AppFrame.Validation.Validatable Uuid where
  validate u := (fun v => ⟨v⟩) <$> AppFrame.Validation.uuid "invalid_uuid" "must be a valid UUID" u.value

public instance : AppFrame.Zod.ZodSchema Uuid where
  schema := .uuid

namespace Uuid

public def validate (u : Uuid) : AppFrame.Validation.Validate Uuid :=
  AppFrame.Validation.validate u

public def parse (s : String) : AppFrame.Validation.Validate Uuid :=
  AppFrame.Validation.validate ({ value := s } : Uuid)

end Uuid

end AppFrame.Primitives