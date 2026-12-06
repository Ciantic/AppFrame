module

public import AppFrame.Validation
public import AppFrame.DbDeriving

namespace AppFrame.Primitives
public structure EmailAddress where
  value : String
  deriving DbColumn

namespace EmailAddress

public def validate (email : EmailAddress) : AppFrame.Validation.Validate EmailAddress :=
  (fun v => ⟨v⟩) <$> AppFrame.Validation.email "invalid_email" "must be a valid email address" email.value

public instance : AppFrame.Validation.Validatable EmailAddress where
  validate := validate

public instance : AppFrame.Schema.Schema EmailAddress where
  schema := AppFrame.Schema.SchemaExpr.email |>.branded "EmailAddress" (some "E-mail address value object.")

public def parse (s : String) : AppFrame.Validation.Validate EmailAddress :=
  validate ({ value := s } : EmailAddress)

end EmailAddress

end AppFrame.Primitives