module

public import Lean.Data.Json
public import AppFrame.Json
public import AppFrame.Schema
public import AppFrame.Deriving.JsonTagged
public meta import AppFrame.Deriving.Basic
public meta import AppFrame.Validation.Deriving
public meta import AppFrame.Schema.Deriving

namespace AppFrame

/-- Marker for deriving value/wire payload instances:
- For structures (single- or multi-field): `Repr`, `BEq`, `Lean.ToJson`, `Lean.FromJson`,
  `AppFrame.Validation.ValidateFields`, `AppFrame.Schema.Schema`, and `DecidableEq`/`Hashable` when supported.
- For inductives (nullary enums and tagged unions): `Repr`, `BEq`, `Lean.ToJson`, `Lean.FromJson`,
  `AppFrame.Schema.Schema` (always for nullary enums; via `tryDerive` for tagged unions),
  `AppFrame.Validation.Validatable` (when any constructor field is validatable),
  and `DecidableEq`/`Hashable` when supported. -/
public def Payload : Unit := ()

private meta def isNullaryInductive (env : Lean.Environment) (declName : Lean.Name) : Bool :=
  match env.find? declName with
  | some (.inductInfo indInfo) =>
    !indInfo.ctors.isEmpty && indInfo.ctors.all fun ctorName =>
      match env.find? ctorName with
      | some (.ctorInfo ctorInfo) => ctorInfo.numFields == 0
      | _ => false
  | _ => false

private meta def mkPayload (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  let env ← Lean.getEnv
  for declName in declNames do
    let declId := Lean.mkIdent declName
    if Lean.isStructure env declName then
      Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, Lean.ToJson, Lean.FromJson, AppFrame.Validation.ValidateFields, AppFrame.Schema.Schema for $declId))
    else
      Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, AppFrame.Deriving.ToJsonTagged, AppFrame.Deriving.FromJsonTagged for $declId))
      if isNullaryInductive env declName then
        Lean.Elab.Command.elabCommand (← `(deriving instance AppFrame.Schema.Schema for $declId))
      else
        Deriving.tryDerive ``AppFrame.Schema.Schema declId
      Validation.Deriving.tryDeriveForwardValidatable declName
    Deriving.tryDerive ``DecidableEq declId
    Deriving.tryDerive ``Hashable declId
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``Payload mkPayload

end AppFrame
