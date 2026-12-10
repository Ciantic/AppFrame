module

public import AppFrame.Validation.Core
public import AppFrame.FFI.RegEx

namespace AppFrame.Validation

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

/-- Run two validators on the same value, accumulating errors from both. -/
public def andBoth (v1 v2 : α → Validate α) (x : α) : Validate α :=
  (fun _ _ => x) <$> v1 x <*> v2 x

public def pattern (regex code message : String) (flags : String := "")
    (x : String) : Validate String :=
  match AppFrame.FFI.RegEx.compile regex flags with
  | .ok re => check (re.isMatch x) code message x
  | .error err => Validate.error "invalid_regex" s!"invalid regex '{regex}': {err}"

private def emailRegex : String :=
  "^(?!\\.)(?!.*\\.\\.)([a-z0-9_'+\\-\\.]*)[a-z0-9_+-]@([a-z0-9][a-z0-9\\-]*\\.)+[a-z]{2,}$"

public def email (code : String := "invalid_email")
    (message : String := "must be a valid email address") (x : String) : Validate String :=
  pattern emailRegex code message "i" x

private def uuidRegex : String :=
  "^([0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[1-8][0-9a-fA-F]{3}-[89abAB][0-9a-fA-F]{3}-[0-9a-fA-F]{12}|00000000-0000-0000-0000-000000000000|ffffffff-ffff-ffff-ffff-ffffffffffff)$"

public def uuid (code : String := "invalid_uuid")
    (message : String := "must be a valid UUID") (x : String) : Validate String :=
  pattern uuidRegex code message "" x

private def uuidv7Regex : String :=
  "^([0-9a-fA-F]{8}-[0-9a-fA-F]{4}-7[0-9a-fA-F]{3}-[89abAB][0-9a-fA-F]{3}-[0-9a-fA-F]{12})$"

public def uuidv7 (code : String := "invalid_uuidv7")
    (message : String := "must be a valid UUIDv7") (x : String) : Validate String :=
  pattern uuidv7Regex code message "" x

public def finite (code : String := "invalid_number")
    (message : String := "must be a finite number") (x : Float) : Validate Float :=
  check (!x.isNaN && !x.isInf) code message x

public def minFloat (n : Float) (code : String := "min")
    (message : String := s!"must be at least {n}") (x : Float) : Validate Float :=
  check (x >= n) code message x

public def minInt64 (n : Int64) (code : String := "min")
    (message : String := s!"must be at least {n}") (x : Int64) : Validate Int64 :=
  check (x >= n) code message x

public def maxInt64 (n : Int64) (code : String := "max")
    (message : String := s!"must be at most {n}") (x : Int64) : Validate Int64 :=
  check (x <= n) code message x

public def minNat (n : Nat) (code : String := "min")
    (message : String := s!"must be at least {n}") (x : Nat) : Validate Nat :=
  check (x >= n) code message x

public def maxNat (n : Nat) (code : String := "max")
    (message : String := s!"must be at most {n}") (x : Nat) : Validate Nat :=
  check (x <= n) code message x

public def minInt (n : Int) (code : String := "min")
    (message : String := s!"must be at least {n}") (x : Int) : Validate Int :=
  check (x >= n) code message x

public def maxInt (n : Int) (code : String := "max")
    (message : String := s!"must be at most {n}") (x : Int) : Validate Int :=
  check (x <= n) code message x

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

end AppFrame.Validation
