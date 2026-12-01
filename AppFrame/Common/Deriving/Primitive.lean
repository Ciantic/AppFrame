module

public import AppFrame.Postgres
public meta import AppFrame.Common.Deriving.Basic
public import AppFrame.Common.Deriving.JsonTransparent
public meta import AppFrame.Common.Deriving.Validatable

namespace Common

/-- Marker for deriving `Repr`, `BEq`, transparent JSON (`ToJsonTransparent`, `FromJsonTransparent`),
`Postgres.PgType`, `Common.Validation.Validatable` (when the inner field is validatable),
`ToString` (when the inner field has `ToString`), and `DecidableEq` / `Hashable` when supported. -/
public def Primitive : Unit := ()

private meta def mkPrimitive (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  for declName in declNames do
    let declId := Lean.mkIdent declName
    Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, ToJsonTransparent, FromJsonTransparent, Postgres.PgType for $declId))
    Deriving.tryDeriveForwardValidatable declName
    Deriving.tryDeriveForwardToString declName
    Deriving.tryDerive ``DecidableEq declId
    Deriving.tryDerive ``Hashable declId
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``Primitive mkPrimitive

end Common
