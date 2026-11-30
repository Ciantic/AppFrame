import AppFrame.Common.Validation
import AppFrame.Common.Deriving

namespace Common

structure EmailAddress where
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
    !(domain.splitOn ".").any String.isEmpty
  | _ => false

def validate (email : EmailAddress) : Common.Validation.Validate EmailAddress :=
  Common.Validation.check (isValidEmailFormat email.value)
    "invalid_email" "must be a valid email address" email

instance : Common.Validation.Validatable EmailAddress where
  validate := EmailAddress.validate

def parse (s : String) : Common.Validation.Validate EmailAddress :=
  EmailAddress.validate { value := s }

end EmailAddress

end Common
