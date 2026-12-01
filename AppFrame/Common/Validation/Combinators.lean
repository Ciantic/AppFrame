module

public import AppFrame.Common.Validation.Core

namespace AppFrame.Common.Validation

public def check (cond : Bool) (code message : String) (x : α) : Validate α :=
  if cond then .ok x else Validate.error code message

public def field (name : String) (v : Validate α) : Validate α :=
  v.withField name

public def nonEmpty (s : String) : Validate String :=
  check (!s.isEmpty) "required" "must not be empty" s

public def trimmedNonEmpty (s : String) : Validate String :=
  check (!s.trimAscii.isEmpty) "required" "must not be blank" s

public def minLength (n : Nat) (s : String) : Validate String :=
  check (s.length >= n) "min_length" s!"must be at least {n} characters" s

public def maxLength (n : Nat) (s : String) : Validate String :=
  check (s.length <= n) "max_length" s!"must be at most {n} characters" s

public def optional (v : α → Validate β) : Option α → Validate (Option β)
  | none => .ok none
  | some x => some <$> v x

public def each (v : α → Validate β) (xs : Array α) : Validate (Array β) :=
  Id.run do
    let mut vals : Array β := #[]
    let mut errs : Array ValidationError := #[]
    let mut idx := 0
    for x in xs do
      match (v x).withField s!"[{idx}]" with
      | .ok val => vals := vals.push val
      | .errors es => errs := errs ++ es
      idx := idx + 1
    if errs.isEmpty then
      return .ok vals
    else
      return .errors errs

public instance [Validatable α] : Validatable (Option α) where
  validate := optional Validatable.validate

public instance [Validatable α] : Validatable (Array α) where
  validate := each Validatable.validate

end AppFrame.Common.Validation
