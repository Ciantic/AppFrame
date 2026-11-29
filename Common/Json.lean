import Lean.Data.Json
import Std.Time

namespace Common

instance : Lean.ToJson Int64 where
  toJson n := Lean.toJson n.toInt

instance : Lean.FromJson Int64 where
  fromJson? j := do
    let n : Int ← Lean.fromJson? j
    if n < Int64.minValue.toInt || n > Int64.maxValue.toInt then
      throw s!"Int64 out of range: {n}"
    return Int64.ofInt n

instance : Lean.ToJson Std.Time.Timestamp where
  toJson ts :=
    let dt := Std.Time.DateTime.ofTimestampWithZone ts .UTC
    Lean.toJson dt.toISO8601String

instance : Lean.FromJson Std.Time.Timestamp where
  fromJson? j := do
    let s : String ← Lean.fromJson? j
    match Std.Time.DateTime.fromISO8601String s with
    | .ok dt => return dt.toTimestamp
    | .error err => throw s!"invalid ISO-8601 timestamp '{s}': {err}"

instance : Lean.ToJson Std.Time.PlainDate where
  toJson d := Lean.toJson d.toLeanDateString

instance : Lean.FromJson Std.Time.PlainDate where
  fromJson? j := do
    let s : String ← Lean.fromJson? j
    match Std.Time.PlainDate.fromLeanDateString s with
    | .ok d => return d
    | .error err => throw s!"invalid ISO-8601 date '{s}': {err}"

end Common
