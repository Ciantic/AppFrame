import Lean.Data.Json

namespace Common.Validation

structure ValidationError where
  field : Option String := none
  code : String
  message : String
  deriving Repr, BEq, DecidableEq, Inhabited, Lean.ToJson, Lean.FromJson

inductive Validate (α : Type) where
  | ok (value : α)
  | errors (errs : Array ValidationError)
  deriving Repr, BEq

namespace Validate

def error (code message : String) (field : Option String := none) : Validate α :=
  .errors #[{ field, code, message }]

def isOk : Validate α → Bool
  | .ok _ => true
  | .errors _ => false

def toExcept : Validate α → Except (Array ValidationError) α
  | .ok a => .ok a
  | .errors errs => .error errs

def toOption : Validate α → Option α
  | .ok a => some a
  | .errors _ => none

def mapErrors (f : ValidationError → ValidationError) : Validate α → Validate α
  | .ok a => .ok a
  | .errors errs => .errors (errs.map f)

def withField (name : String) : Validate α → Validate α :=
  mapErrors fun err =>
    let fullField := match err.field with
      | none => name
      | some sub => s!"{name}.{sub}"
    { err with field := some fullField }

def andThen (v : Validate α) (f : α → Validate β) : Validate β :=
  match v with
  | .ok a => f a
  | .errors errs => .errors errs

end Validate

instance : Functor Validate where
  map f
    | .ok a => .ok (f a)
    | .errors errs => .errors errs

instance : Applicative Validate where
  pure := .ok
  seq f x :=
    match f, x () with
    | .ok g, .ok a => .ok (g a)
    | .ok _, .errors errs => .errors errs
    | .errors errs, .ok _ => .errors errs
    | .errors errs1, .errors errs2 => .errors (errs1 ++ errs2)

class Validatable (α : Type) where
  validate : α → Validate α

def validate [Validatable α] (x : α) : Validate α :=
  Validatable.validate x

class ValidateFields (α : Type) where
  validateFields : α → Validate α

def validateFields [ValidateFields α] (x : α) : Validate α :=
  ValidateFields.validateFields x

instance (priority := low) [ValidateFields α] : Validatable α where
  validate := ValidateFields.validateFields

end Common.Validation
