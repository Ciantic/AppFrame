module

public import Lean.Data.Json
public import AppFrame.Zod
public meta import AppFrame.Deriving.Basic
public meta import AppFrame.Validation.Deriving
public meta import AppFrame.Zod.Deriving

namespace AppFrame

/-- Marker for deriving `Repr`, `BEq`, `Lean.ToJson`, `Lean.FromJson`,
`AppFrame.Validation.ValidateFields`, `AppFrame.Zod.ZodSchema`, and `DecidableEq` / `Hashable` when supported. -/
public def Model : Unit := ()

private meta def mkModel (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  for declName in declNames do
    let declId := Lean.mkIdent declName
    Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, Lean.ToJson, Lean.FromJson, AppFrame.Validation.ValidateFields, AppFrame.Zod.ZodSchema for $declId))
    Deriving.tryDerive ``DecidableEq declId
    Deriving.tryDerive ``Hashable declId
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``Model mkModel

end AppFrame
