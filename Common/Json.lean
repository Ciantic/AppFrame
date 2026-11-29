import Lean
import Lean.Data.Json
import Lean.Elab.Deriving.Basic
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

abbrev ToJsonTransparent := Lean.ToJson
abbrev FromJsonTransparent := Lean.FromJson

private def mkToJsonTransparent (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  if fields.size != 1 then
    throwError "ToJsonTransparent only supports single-field structures"
  let fieldId := Lean.mkIdent fields[0]!
  let declId := Lean.mkIdent declName
  let cmd ← `(
    instance : Lean.ToJson $declId where
      toJson x := Lean.toJson x.$fieldId
  )
  Lean.Elab.Command.elabCommand cmd
  return true

private def mkFromJsonTransparent (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  if fields.size != 1 then
    throwError "FromJsonTransparent only supports single-field structures"
  let declId := Lean.mkIdent declName
  let cmd ← `(
    instance : Lean.FromJson $declId where
      fromJson? j := do
        let v ← Lean.fromJson? j
        return ⟨v⟩
  )
  Lean.Elab.Command.elabCommand cmd
  return true

initialize
  Lean.Elab.registerDerivingHandler ``ToJsonTransparent mkToJsonTransparent
  Lean.Elab.registerDerivingHandler ``FromJsonTransparent mkFromJsonTransparent

end Common
