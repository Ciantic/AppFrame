import Lean.Data.Json
import AppFrame.Common.Deriving.Basic
import AppFrame.Common.Deriving.Validatable

namespace Common

/-- Marker for deriving `Repr`, `BEq`, `Lean.ToJson`, `Lean.FromJson`,
`Common.Validation.ValidateFields`, and `DecidableEq` when supported. -/
def Model : Unit := ()

private def mkModel (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  for declName in declNames do
    let declId := Lean.mkIdent declName
    Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, Lean.ToJson, Lean.FromJson, Common.Validation.ValidateFields for $declId))
    Deriving.tryDeriveDecidableEq declId
  return true

initialize
  Lean.Elab.registerDerivingHandler ``Model mkModel

end Common
