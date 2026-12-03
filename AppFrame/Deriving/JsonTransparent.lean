module

public meta import Lean
public import Lean.Data.Json
public meta import Lean.Elab.Deriving.Basic

namespace AppFrame.Deriving

public abbrev ToJsonTransparent := Lean.ToJson
public abbrev FromJsonTransparent := Lean.FromJson

private meta def mkToJsonTransparent (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  if fields.size != 1 then
    throwError "ToJsonTransparent only supports single-field structures"
  let fieldId := Lean.mkIdent fields[0]!
  let declId := Lean.mkIdent declName
  let cmd ← if Lean.isPrivateName declName then
    `(
      instance (priority := low) : Lean.ToJson $declId where
        toJson x := Lean.toJson x.$fieldId
    )
  else
    `(
      public instance (priority := low) : Lean.ToJson $declId where
        toJson x := Lean.toJson x.$fieldId
    )
  Lean.Elab.Command.elabCommand cmd
  return true

private meta def mkFromJsonTransparent (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  if fields.size != 1 then
    throwError "FromJsonTransparent only supports single-field structures"
  let declId := Lean.mkIdent declName
  let cmd ← if Lean.isPrivateName declName then
    `(
      instance (priority := low) : Lean.FromJson $declId where
        fromJson? j := do
          let v ← Lean.fromJson? j
          return ⟨v⟩
    )
  else
    let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_fromJsonTransparent)
    `(
      public def $helperId (j : Lean.Json) : Except String $declId := do
        let v ← Lean.fromJson? j
        return ⟨v⟩

      public instance (priority := low) : Lean.FromJson $declId where
        fromJson? := $helperId
    )
  Lean.Elab.Command.elabCommand cmd
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``ToJsonTransparent mkToJsonTransparent
  Lean.Elab.registerDerivingHandler ``FromJsonTransparent mkFromJsonTransparent

end AppFrame.Deriving
