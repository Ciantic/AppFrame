module

public import AppFrame.Validation
public import AppFrame.Postgres
public import AppFrame.Json
public import AppFrame.Schema

namespace AppFrame.Primitives

/-- Decimal string wrapper matching PostgreSQL `NUMERIC(precision, scale)`. -/
public structure Decimal (precision : Nat) (scale : Nat) where
  value : String
  deriving Repr, BEq, DecidableEq, Inhabited, Hashable

namespace Decimal

private def isAllDigits (s : String) : Bool :=
  !s.isEmpty && s.toList.all Char.isDigit

/-- Check whether `s` is a valid decimal string for `NUMERIC(precision, scale)`. -/
public def isValid (precision scale : Nat) (s : String) : Bool :=
  if s.isEmpty || precision == 0 || scale > precision then
    false
  else
    let body := if s.startsWith "-" then (s.drop 1).toString else s
    let intLimit := precision - scale
    match body.splitOn "." with
    | [intStr] =>
      isAllDigits intStr && intStr.length <= intLimit
    | [intStr, fracStr] =>
      scale > 0 && isAllDigits intStr && isAllDigits fracStr &&
        intStr.length <= intLimit && fracStr.length <= scale
    | _ => false

end Decimal

public instance {p s : Nat} : ToString (Decimal p s) where
  toString d := d.value

public instance {p s : Nat} : AppFrame.Postgres.PgType (Decimal p s) where
  pgType := .numeric (precision := some p) (scale := some (s : Int))

public instance {p s : Nat} : AppFrame.Postgres.ToSqlValue (Decimal p s) where
  toSqlValue d := .decimal d.value

public instance {p s : Nat} : AppFrame.Postgres.FromSqlValue (Decimal p s) where
  fromSqlValue
    | .decimal str => .ok ⟨str⟩
    | v => .error s!"expected decimal, got {v.kindName}"

public instance {p s : Nat} : Lean.ToJson (Decimal p s) where
  toJson d := Lean.Json.str d.value

public instance {p s : Nat} : Lean.FromJson (Decimal p s) where
  fromJson?
    | .str str => .ok ⟨str⟩
    | _ => .error "expected decimal string"

public instance {p s : Nat} : AppFrame.Validation.Validatable (Decimal p s) where
  validate d :=
    if p == 0 then
      AppFrame.Validation.Validate.error "invalid_decimal_precision" "decimal precision must be greater than 0"
    else if s > p then
      AppFrame.Validation.Validate.error "invalid_decimal_scale" s!"decimal scale ({s}) cannot exceed precision ({p})"
    else if Decimal.isValid p s d.value then
      .ok d
    else
      AppFrame.Validation.Validate.error "invalid_decimal" s!"expected decimal matching NUMERIC({p}, {s})"

public instance {p s : Nat} : AppFrame.Schema.Schema (Decimal p s) where
  schema :=
    let pattern :=
      if s == 0 then
        s!"^-?\\d\{1,{p}}$"
      else
        let intDigits := p - s
        if intDigits == 0 then
          s!"^-?0(\\.\\d\{1,{s}})?$"
        else
          s!"^-?\\d\{1,{intDigits}}(\\.\\d\{1,{s}})?$"
    AppFrame.Schema.SchemaExpr.regex .string pattern |>.branded s!"Decimal_{p}_{s}"

namespace Decimal

/-- Validate and parse a `Decimal` from a string. -/
public def parse {p s : Nat} (str : String) : AppFrame.Validation.Validate (Decimal p s) :=
  AppFrame.Validation.validate ({ value := str } : Decimal p s)

end Decimal

end AppFrame.Primitives
