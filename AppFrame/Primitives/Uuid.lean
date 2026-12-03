module

public import AppFrame.Validation
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure Uuid where
  value : String
  deriving Primitive

public instance (priority := high) : AppFrame.Postgres.PgType Uuid where
  pgType := .uuid

public instance (priority := high) : AppFrame.Postgres.ToSqlParam Uuid where
  toSqlParam u := .uuid u.value

public instance (priority := high) : AppFrame.Postgres.FromSqlValue Uuid where
  fromSqlValue
    | .uuid s => .ok ⟨s⟩
    | v => .error s!"expected uuid, got {v.kindName}"

public instance : AppFrame.Zod.HasZodSpec Uuid where
  spec := AppFrame.Zod.ZodSpec.uuid |>.wrap (·.value) (fun v => ⟨v⟩)

namespace Uuid

public def validate (u : Uuid) : AppFrame.Validation.Validate Uuid :=
  AppFrame.Validation.validate u

public def parse (s : String) : AppFrame.Validation.Validate Uuid :=
  AppFrame.Validation.validate ({ value := s } : Uuid)

end Uuid

end AppFrame.Primitives