module

public import Lean.Data.Json
public import AppFrame.Schema.Core

namespace AppFrame.Validation

public structure ValidationError where
  field : Option String := none
  code : String
  message : String
  deriving Repr, BEq, DecidableEq, Inhabited, Lean.ToJson, Lean.FromJson

public instance : AppFrame.Schema.Schema ValidationError where
  schema := .named "ValidationError" <| .object #[
    ("field", AppFrame.Schema.Schema.schema (Option String), false),
    ("code", .string, false),
    ("message", .string, false)
  ] none

public inductive Validate (α : Type) where
  | ok (value : α)
  | errors (errs : Array ValidationError)
  deriving Repr, BEq

namespace Validate

public def error (code message : String) (field : Option String := none) : Validate α :=
  .errors #[{ field, code, message }]

public def isOk : Validate α → Bool
  | .ok _ => true
  | .errors _ => false

public def toExcept : Validate α → Except (Array ValidationError) α
  | .ok a => .ok a
  | .errors errs => .error errs

public def toOption : Validate α → Option α
  | .ok a => some a
  | .errors _ => none

public def toIO (v : Validate α) : IO α :=
  match v with
  | .ok a => pure a
  | .errors errs => throw <| IO.userError (Lean.toJson errs |>.compress)

public def get! [Inhabited α] : Validate α → α
  | .ok a => a
  | .errors errs => panic! s!"Validation failed: {Lean.toJson errs |>.compress}"

public def mapErrors (f : ValidationError → ValidationError) : Validate α → Validate α
  | .ok a => .ok a
  | .errors errs => errs.map f |> .errors

public def withField (name : String) : Validate α → Validate α :=
  mapErrors fun err =>
    let fullField := match err.field with
      | none => name
      | some sub => s!"{name}.{sub}"
    { err with field := some fullField }

public def andThen (v : Validate α) (f : α → Validate β) : Validate β :=
  match v with
  | .ok a => f a
  | .errors errs => .errors errs

end Validate

public instance : Functor Validate where
  map f
    | .ok a => .ok (f a)
    | .errors errs => .errors errs

public instance : Applicative Validate where
  pure := .ok
  seq f x :=
    match f, x () with
    | .ok g, .ok a => .ok (g a)
    | .ok _, .errors errs => .errors errs
    | .errors errs, .ok _ => .errors errs
    | .errors errs1, .errors errs2 => .errors (errs1 ++ errs2)

public instance : LawfulFunctor Validate where
  map_const := rfl
  id_map x := by cases x <;> rfl
  comp_map g h x := by cases x <;> rfl

public instance : LawfulApplicative Validate where
  seqLeft_eq x y := by cases x <;> cases y <;> rfl
  seqRight_eq x y := by cases x <;> cases y <;> rfl
  pure_seq g x := by cases x <;> rfl
  map_pure g x := rfl
  seq_pure g x := by cases g <;> rfl
  seq_assoc x g h := by
    cases x <;> cases g <;> cases h <;> simp [Seq.seq, Functor.map, Array.append_assoc]

public class Validatable (α : Type) where
  validate : α → Validate α

public def validate [Validatable α] (x : α) : Validate α :=
  Validatable.validate x

public class ValidateFields (α : Type) where
  validateFields : α → Validate α

public def validateFields [ValidateFields α] (x : α) : Validate α :=
  ValidateFields.validateFields x

public instance (priority := low) [ValidateFields α] : Validatable α where
  validate := ValidateFields.validateFields

end AppFrame.Validation
