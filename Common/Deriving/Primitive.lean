import Postgres
import Common.Deriving.Basic
import Common.Deriving.JsonTransparent

namespace Common

/-- Marker for deriving `Repr`, `BEq`, transparent JSON (`ToJsonTransparent`, `FromJsonTransparent`),
`Postgres.PgType`, and `DecidableEq` when supported. -/
def Primitive : Unit := ()

private def mkPrimitive (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  for declName in declNames do
    let declId := Lean.mkIdent declName
    Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, ToJsonTransparent, FromJsonTransparent, Postgres.PgType for $declId))
    Deriving.tryDeriveDecidableEq declId
  return true

initialize
  Lean.Elab.registerDerivingHandler ``Primitive mkPrimitive

end Common
