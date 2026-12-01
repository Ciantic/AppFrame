module

public import Lean.Data.Json
public import Std.Time

namespace AppFrame.Common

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

end AppFrame.Common
