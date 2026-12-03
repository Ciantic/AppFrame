module

public import AppFrame.Postgres
public import AppFrame.Json
public import AppFrame.Zod
public meta import AppFrame.Deriving.Basic
public import AppFrame.Deriving.JsonTransparent
public meta import AppFrame.Validation.Deriving
public meta import AppFrame.Zod.Deriving

namespace AppFrame

/-- Marker for deriving `Repr`, `BEq`, transparent JSON (`ToJsonTransparent`, `FromJsonTransparent`),
`AppFrame.Postgres.PgType`, `AppFrame.Postgres.ToSqlParam`, `AppFrame.Postgres.FromSqlValue`,
`AppFrame.Zod.ZodSchema`, `AppFrame.Validation.Validatable` (when the inner field is validatable),
`ToString` (when the inner field has `ToString`), and `DecidableEq` / `Hashable` when supported. -/
public def Primitive : Unit := ()

private meta def mkPrimitive (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  for declName in declNames do
    let declId := Lean.mkIdent declName
    Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, AppFrame.Deriving.ToJsonTransparent, AppFrame.Deriving.FromJsonTransparent, AppFrame.Postgres.PgType, AppFrame.Postgres.ToSqlParam, AppFrame.Postgres.FromSqlValue, AppFrame.Zod.ZodSchema for $declId))
    Validation.Deriving.tryDeriveForwardValidatable declName
    Deriving.tryDeriveForwardToString declName
    Deriving.tryDerive ``DecidableEq declId
    Deriving.tryDerive ``Hashable declId
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``Primitive mkPrimitive

end AppFrame
