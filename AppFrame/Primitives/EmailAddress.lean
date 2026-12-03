module

public import AppFrame.Validation
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure EmailAddress where
  value : String
  deriving Primitive

public instance : AppFrame.Validation.Validatable EmailAddress where
  validate e := (fun v => ⟨v⟩) <$> AppFrame.Validation.email "invalid_email" "must be a valid email address" e.value

public instance : AppFrame.Zod.ZodSchema EmailAddress where
  schema := AppFrame.Zod.ZodExpr.email |>.branded "EmailAddress" (some "E-mail address value object.")

namespace EmailAddress

public def validate (email : EmailAddress) : AppFrame.Validation.Validate EmailAddress :=
  AppFrame.Validation.validate email

public def parse (s : String) : AppFrame.Validation.Validate EmailAddress :=
  AppFrame.Validation.validate ({ value := s } : EmailAddress)

end EmailAddress

end AppFrame.Primitives