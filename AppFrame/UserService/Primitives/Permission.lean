module

public import AppFrame.Common

namespace UserService

/-- A permission identifier in `{scope}:{action}` format (e.g. `"invoice:patch"`). -/
public structure Permission where
  value : String
  deriving Common.Primitive

namespace Permission

/-- Construct a `{scope}:{action}` permission. -/
public def of (scope action : String) : Permission :=
  { value := s!"{scope}:{action}" }

public instance : Common.Validation.Validatable Permission where
  validate p :=
    let ok :=
      !p.value.any Char.isWhitespace &&
      p.value == p.value.toLower &&
      match p.value.splitOn ":" with
      | [scope, action] => !scope.isEmpty && !action.isEmpty
      | _ => false
    Common.Validation.check ok
      "invalid_permission" "must be lowercase 'scope:action' with no whitespace" p

/-- Parse and validate a `Permission` from a raw string. -/
public def parse (s : String) : Common.Validation.Validate Permission :=
  Common.Validation.validate ({ value := s } : Permission)

public instance : ToString Permission where
  toString p := p.value

end Permission

end UserService
