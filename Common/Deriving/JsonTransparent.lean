import Lean
import Lean.Data.Json
import Lean.Elab.Deriving.Basic

namespace Common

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
