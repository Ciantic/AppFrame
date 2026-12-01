module

public import Lean.Data.Json
public meta import AppFrame.Common.Deriving.Basic
public meta import AppFrame.Common.Deriving.Validatable

namespace AppFrame.Common

/-- Marker for deriving `Repr`, `BEq`, `Lean.ToJson`, `Lean.FromJson`,
`AppFrame.Common.Validation.ValidateFields`, and `DecidableEq` / `Hashable` when supported. -/
public def Model : Unit := ()

private meta def mkModel (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  for declName in declNames do
    let declId := Lean.mkIdent declName
    Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, Lean.ToJson, Lean.FromJson, AppFrame.Common.Validation.ValidateFields for $declId))
    Deriving.tryDerive ``DecidableEq declId
    Deriving.tryDerive ``Hashable declId
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``Model mkModel

end AppFrame.Common
