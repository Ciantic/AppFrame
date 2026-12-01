module

public import AppFrame.Common.Validation
public import AppFrame.Common.Deriving

namespace AppFrame.Common

public structure EmailAddress where
  value : String
  deriving Primitive

namespace EmailAddress

private def isValidEmailFormat (s : String) : Bool :=
  !s.isEmpty &&
  s.length <= 254 &&
  !s.any Char.isWhitespace &&
  match s.splitOn "@" with
  | [localPart, domain] =>
    !localPart.isEmpty &&
    !domain.isEmpty &&
    domain.contains '.' &&
    !(domain.splitOn "." |>.any String.isEmpty)
  | _ => false

public def validate (email : EmailAddress) : AppFrame.Common.Validation.Validate EmailAddress :=
  AppFrame.Common.Validation.check (isValidEmailFormat email.value)
    "invalid_email" "must be a valid email address" email

public instance : AppFrame.Common.Validation.Validatable EmailAddress where
  validate := EmailAddress.validate

public def parse (s : String) : AppFrame.Common.Validation.Validate EmailAddress :=
  EmailAddress.validate { value := s }

end EmailAddress

end AppFrame.Common
