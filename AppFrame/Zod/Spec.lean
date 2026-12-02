module

public import Std.Time
public import AppFrame.Zod.Core
public import AppFrame.Runner.RegEx
public import AppFrame.Validation.Core
public import AppFrame.Validation.Combinators

namespace AppFrame.Zod

/-- A typed schema pairing a Zod v4 expression with a matching Lean validator. -/
public structure ZodSpec (α : Type) where
  schema : ZodExpr
  validate : α → AppFrame.Validation.Validate α

/-- Typeclass providing a unified `ZodSpec` that drives both `ZodSchema` and `Validatable`. -/
public class HasZodSpec (α : Type) where
  spec : ZodSpec α

public instance {α : Type} [HasZodSpec α] : ZodSchema α where
  schema := (HasZodSpec.spec (α := α)).schema

public instance {α : Type} [HasZodSpec α] : AppFrame.Validation.Validatable α where
  validate := (HasZodSpec.spec (α := α)).validate

private def validateRegex (regex code message : String) (flags : String := "")
    (x : String) : AppFrame.Validation.Validate String :=
  match AppFrame.Runner.RegEx.compile regex flags with
  | .ok re => AppFrame.Validation.check (re.isMatch x) code message x
  | .error err =>
    AppFrame.Validation.Validate.error "invalid_regex" s!"invalid regex '{regex}': {err}"

namespace ZodSpec

public def string : ZodSpec String :=
  { schema := .string, validate := pure }

private def emailRegex : String :=
  "^(?!\\.)(?!.*\\.\\.)([a-z0-9_'+\\-\\.]*)[a-z0-9_+-]@([a-z0-9][a-z0-9\\-]*\\.)+[a-z]{2,}$"

public def email (code : String := "invalid_email")
    (message : String := "must be a valid email address") : ZodSpec String :=
  { schema := .email
    validate := validateRegex emailRegex code message "i" }

private def uuidRegex : String :=
  "^([0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[1-8][0-9a-fA-F]{3}-[89abAB][0-9a-fA-F]{3}-[0-9a-fA-F]{12}|00000000-0000-0000-0000-000000000000|ffffffff-ffff-ffff-ffff-ffffffffffff)$"

public def uuid (code : String := "invalid_uuid")
    (message : String := "must be a valid UUID") : ZodSpec String :=
  { schema := .uuid
    validate := validateRegex uuidRegex code message }

public def int64 : ZodSpec Int64 :=
  { schema := .int, validate := pure }

public def int : ZodSpec Int :=
  { schema := .int, validate := pure }

public def nat : ZodSpec Nat :=
  { schema := .min .int 0, validate := pure }

public def float : ZodSpec Float :=
  { schema := .number, validate := pure }

public def bool : ZodSpec Bool :=
  { schema := .boolean, validate := pure }

public def timestamp : ZodSpec Std.Time.Timestamp :=
  { schema := .isoDatetime true, validate := pure }

public def plainDate : ZodSpec Std.Time.PlainDate :=
  { schema := .isoDate, validate := pure }

public def ofType (α : Type) [ZodSchema α] : ZodSpec α :=
  { schema := ZodSchema.schema α, validate := pure }

/-- Add a Lean validation check while keeping the existing Zod schema. -/
public def refine (s : ZodSpec α) (pred : α → Bool) (code message : String) : ZodSpec α :=
  { schema := s.schema
    validate := fun x =>
      (fun _ _ => x) <$> s.validate x <*> AppFrame.Validation.check (pred x) code message x }

public def minLen (s : ZodSpec String) (n : Nat) (code : String := "min_length")
    (message : String := s!"must be at least {n} characters") : ZodSpec String :=
  { schema := .min s.schema n
    validate := fun x =>
      (fun _ _ => x) <$> s.validate x <*> AppFrame.Validation.check (x.length >= n) code message x }

public def maxLen (s : ZodSpec String) (n : Nat) (code : String := "max_length")
    (message : String := s!"must be at most {n} characters") : ZodSpec String :=
  { schema := .max s.schema n
    validate := fun x =>
      (fun _ _ => x) <$> s.validate x <*> AppFrame.Validation.check (x.length <= n) code message x }

public def nonEmpty (s : ZodSpec String) (code : String := "required")
    (message : String := "must not be empty") : ZodSpec String :=
  s.minLen 1 code message

public def pattern (s : ZodSpec String) (regex : String)
    (code message : String) (flags : String := "") : ZodSpec String :=
  { schema := .regex s.schema regex flags
    validate := fun x =>
      (fun _ _ => x) <$> s.validate x <*> validateRegex regex code message flags x }

public def minInt64 (s : ZodSpec Int64) (n : Int64) (code : String := "min")
    (message : String := s!"must be at least {n}") : ZodSpec Int64 :=
  { schema := .min s.schema n.toInt
    validate := fun x =>
      (fun _ _ => x) <$> s.validate x <*> AppFrame.Validation.check (x >= n) code message x }

public def maxInt64 (s : ZodSpec Int64) (n : Int64) (code : String := "max")
    (message : String := s!"must be at most {n}") : ZodSpec Int64 :=
  { schema := .max s.schema n.toInt
    validate := fun x =>
      (fun _ _ => x) <$> s.validate x <*> AppFrame.Validation.check (x <= n) code message x }

public def finite (s : ZodSpec Float) (code : String := "invalid_number")
    (message : String := "must be a finite number") : ZodSpec Float :=
  s.refine (fun x => !x.isNaN && !x.isInf) code message

public def minFloat (s : ZodSpec Float) (n : Int) (code : String := "min")
    (message : String := s!"must be at least {n}") : ZodSpec Float :=
  { schema := .min s.schema n
    validate := fun x =>
      (fun _ _ => x) <$> s.validate x <*> AppFrame.Validation.check (x >= Float.ofInt n) code message x }

public def brand (s : ZodSpec α) (name : String) (description : Option String := none) : ZodSpec α :=
  { schema := .named name (.brand (ZodExpr.unwrapNominal s.schema) name) description
    validate := s.validate }

public def wrap {α β : Type} (s : ZodSpec α) (unwrap : β → α) (rewrap : α → β) : ZodSpec β :=
  { schema := s.schema
    validate := fun b => rewrap <$> s.validate (unwrap b) }

end ZodSpec

end AppFrame.Zod
