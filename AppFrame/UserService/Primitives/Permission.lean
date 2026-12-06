module

public import AppFrame

namespace AppFrame.UserService

/-- A permission identifier in `{scope}:{action}` format (e.g. `"invoice:patch"`). -/
public structure Permission where
  value : String
  deriving AppFrame.DbColumn

namespace Permission

/-- Construct a `{scope}:{action}` permission. -/
public def of (scope action : String) : Permission :=
  { value := s!"{scope}:{action}" }

public instance : AppFrame.Validation.Validatable Permission where
  validate p := (fun v => ⟨v⟩) <$> AppFrame.Validation.pattern "^[^\\sA-Z:]+:[^\\sA-Z:]+$"
    "invalid_permission" "must be lowercase 'scope:action' with no whitespace" "" p.value

public instance : AppFrame.Schema.Schema Permission where
  schema := AppFrame.Schema.SchemaExpr.regex .string "^[^\\sA-Z:]+:[^\\sA-Z:]+$"
    |>.branded "Permission"

/-- Parse and validate a `Permission` from a raw string. -/
public def parse (s : String) : AppFrame.Validation.Validate Permission :=
  AppFrame.Validation.validate ({ value := s } : Permission)

end Permission

end AppFrame.UserService
