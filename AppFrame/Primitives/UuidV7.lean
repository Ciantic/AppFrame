module

public import AppFrame.Validation
public import AppFrame.Transparent
public import AppFrame.Postgres

namespace AppFrame.Primitives
@[db_default "uuidv7()"]
public structure UuidV7 where
  value : String
  deriving Transparent

public instance : AppFrame.Postgres.PgType UuidV7 where
  pgType := .uuid

public instance : AppFrame.Postgres.ToSqlValue UuidV7 where
  toSqlValue u := .uuid u.value

public instance : AppFrame.Postgres.FromSqlValue UuidV7 where
  fromSqlValue
    | .uuid s => .ok ⟨s⟩
    | v => .error s!"expected uuid, got {v.kindName}"

public instance : AppFrame.Validation.Validatable UuidV7 where
  validate u := (fun v => ⟨v⟩) <$> AppFrame.Validation.uuidv7 "invalid_uuidv7" "must be a valid UUIDv7" u.value

public instance : AppFrame.Schema.Schema UuidV7 where
  schema := .uuidv7

namespace UuidV7

public def validate (u : UuidV7) : AppFrame.Validation.Validate UuidV7 :=
  AppFrame.Validation.validate u

public def parse (s : String) : AppFrame.Validation.Validate UuidV7 :=
  AppFrame.Validation.validate ({ value := s } : UuidV7)

end UuidV7

end AppFrame.Primitives
