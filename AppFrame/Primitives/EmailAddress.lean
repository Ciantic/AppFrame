module

public import AppFrame.Validation
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure EmailAddress where
  value : String
  deriving Primitive

public instance : AppFrame.Zod.HasZodSpec EmailAddress where
  spec := AppFrame.Zod.ZodSpec.email
    |>.brand "EmailAddress" (some "E-mail address value object.")
    |>.wrap (·.value) (fun v => ⟨v⟩)

namespace EmailAddress

public def validate (email : EmailAddress) : AppFrame.Validation.Validate EmailAddress :=
  AppFrame.Validation.validate email

public def parse (s : String) : AppFrame.Validation.Validate EmailAddress :=
  AppFrame.Validation.validate ({ value := s } : EmailAddress)

end EmailAddress

end AppFrame.Primitives