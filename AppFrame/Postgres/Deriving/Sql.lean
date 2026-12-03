module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.Postgres.SqlParam
public import AppFrame.Postgres.SqlValue

namespace AppFrame.Postgres

private meta def mkToSqlParam (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  if fields.size != 1 then
    throwError "AppFrame.Postgres.ToSqlParam deriving only supports single-field structures"
  let fieldId := Lean.mkIdent fields[0]!
  let declId := Lean.mkIdent declName
  let cmd ← if Lean.isPrivateName declName then
    `(
      instance : AppFrame.Postgres.ToSqlParam $declId where
        toSqlParam x := AppFrame.Postgres.toSqlParam x.$fieldId
    )
  else
    `(
      public instance : AppFrame.Postgres.ToSqlParam $declId where
        toSqlParam x := AppFrame.Postgres.toSqlParam x.$fieldId
    )
  Lean.Elab.Command.elabCommand cmd
  return true

private meta def mkFromSqlValue (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  if fields.size != 1 then
    throwError "AppFrame.Postgres.FromSqlValue deriving only supports single-field structures"
  let declId := Lean.mkIdent declName
  let cmd ← if Lean.isPrivateName declName then
    `(
      instance : AppFrame.Postgres.FromSqlValue $declId where
        fromSqlValue v := do
          let inner ← AppFrame.Postgres.fromSqlValue v
          return ⟨inner⟩
    )
  else
    let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_fromSqlValue)
    `(
      public def $helperId (v : AppFrame.Postgres.SqlValue) : Except String $declId := do
        let inner ← AppFrame.Postgres.fromSqlValue v
        return ⟨inner⟩

      public instance : AppFrame.Postgres.FromSqlValue $declId where
        fromSqlValue := $helperId
    )
  Lean.Elab.Command.elabCommand cmd
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``ToSqlParam mkToSqlParam
  Lean.Elab.registerDerivingHandler ``FromSqlValue mkFromSqlValue

end AppFrame.Postgres
