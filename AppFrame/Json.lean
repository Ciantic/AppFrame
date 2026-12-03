module

public import Lean.Data.Json
public import Std.Time

namespace AppFrame.Json

public instance : Lean.ToJson Int64 where
  toJson n := Lean.toJson n.toInt

public instance : Lean.FromJson Int64 where
  fromJson? j := do
    let n : Int ← Lean.fromJson? j
    if n < Int64.minValue.toInt || n > Int64.maxValue.toInt then
      throw s!"Int64 out of range: {n}"
    return Int64.ofInt n

public instance : Lean.ToJson Std.Time.Timestamp where
  toJson ts :=
    let dt := Std.Time.DateTime.ofTimestampWithZone ts .UTC
    Lean.toJson dt.toISO8601String

public instance : Lean.FromJson Std.Time.Timestamp where
  fromJson? j := do
    let s : String ← Lean.fromJson? j
    match Std.Time.DateTime.fromISO8601String s with
    | .ok dt => return dt.toTimestamp
    | .error err => throw s!"invalid ISO-8601 timestamp '{s}': {err}"

public instance : Lean.ToJson Std.Time.PlainDate where
  toJson d := Lean.toJson d.toLeanDateString

public instance : Lean.FromJson Std.Time.PlainDate where
  fromJson? j := do
    let s : String ← Lean.fromJson? j
    match Std.Time.PlainDate.fromLeanDateString s with
    | .ok d => return d
    | .error err => throw s!"invalid ISO-8601 date '{s}': {err}"

private def isAsciiDigits (s : String) : Bool :=
  !s.isEmpty && s.toList.all fun c => '0' ≤ c && c ≤ '9'

private def parseNatStr (s : String) : Except String Nat := do
  if !isAsciiDigits s then
    throw s!"expected non-negative integer string, got '{s}'"
  match s.toNat? with
  | some n => return n
  | none => throw s!"invalid integer string '{s}'"

private def parseIntStr (s : String) : Except String Int := do
  if s.startsWith "-" then
    let rest := s.drop 1 |>.toString
    let n ← parseNatStr rest
    return -(Int.ofNat n)
  else
    let n ← parseNatStr s
    return Int.ofNat n

private def parseInt64Str (s : String) : Except String Int64 := do
  let n ← parseIntStr s
  if n < Int64.minValue.toInt || n > Int64.maxValue.toInt then
    throw s!"Int64 out of range: {n}"
  return Int64.ofInt n

public def natAsStringToJson (n : Nat) : Lean.Json :=
  Lean.Json.str (toString n)

public def natAsStringFromJson? (j : Lean.Json) : Except String Nat := do
  let s : String ← Lean.fromJson? j
  parseNatStr s

public def intAsStringToJson (n : Int) : Lean.Json :=
  Lean.Json.str (toString n)

public def intAsStringFromJson? (j : Lean.Json) : Except String Int := do
  let s : String ← Lean.fromJson? j
  parseIntStr s

public def int64AsStringToJson (n : Int64) : Lean.Json :=
  Lean.Json.str (toString n.toInt)

public def int64AsStringFromJson? (j : Lean.Json) : Except String Int64 := do
  let s : String ← Lean.fromJson? j
  parseInt64Str s

end AppFrame.Json
