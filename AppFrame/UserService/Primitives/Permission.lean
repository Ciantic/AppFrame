module

public import AppFrame

namespace AppFrame.UserService

/-- A permission identifier in `{scope}:{action}` format (e.g. `"invoice:patch"`). -/
public structure Permission where
  value : String
  deriving AppFrame.Primitive

namespace Permission

/-- Construct a `{scope}:{action}` permission. -/
public def of (scope action : String) : Permission :=
  { value := s!"{scope}:{action}" }

public instance : AppFrame.Zod.HasZodSpec Permission where
  spec := AppFrame.Zod.ZodSpec.string
    |>.pattern "^[^\\sA-Z:]+:[^\\sA-Z:]+$"
        "invalid_permission" "must be lowercase 'scope:action' with no whitespace"
    |>.brand "Permission"
    |>.wrap (·.value) (fun v => ⟨v⟩)

/-- Parse and validate a `Permission` from a raw string. -/
public def parse (s : String) : AppFrame.Validation.Validate Permission :=
  AppFrame.Validation.validate ({ value := s } : Permission)

end Permission

end AppFrame.UserService
