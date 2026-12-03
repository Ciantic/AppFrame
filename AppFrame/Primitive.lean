module

public import AppFrame.Postgres
public import AppFrame.Json
public import AppFrame.Zod
public meta import AppFrame.Deriving.Basic
public import AppFrame.Deriving.JsonTransparent
public meta import AppFrame.Validation.Deriving
public meta import AppFrame.Zod.Deriving

namespace AppFrame

/-- Marker for deriving `Repr`, `BEq`, JSON serialization (`ToJsonTransparent`/`FromJsonTransparent` for
single-field structures; built-in `Lean.ToJson`/`Lean.FromJson` for inductives),
`AppFrame.Postgres.PgType`, `AppFrame.Postgres.ToSqlParam`, `AppFrame.Postgres.FromSqlValue`
(forwarded for single-field structures; `.text` for nullary enums; `.jsonb` for tagged unions at `low` priority),
`AppFrame.Zod.ZodSchema` (branded for single-field structures; `z.enum` for nullary enums; `z.union` for
non-recursive tagged unions when all payload types have `ZodSchema`),
`AppFrame.Validation.Validatable` (when a single-field structure's inner field or any tagged union constructor field is validatable),
`ToString` (for single-field structures when the inner field has `ToString`), and `DecidableEq` / `Hashable` when supported. -/
public def Primitive : Unit := ()

private meta def isNullaryInductive (env : Lean.Environment) (declName : Lean.Name) : Bool :=
  match env.find? declName with
  | some (.inductInfo indInfo) =>
    !indInfo.ctors.isEmpty && indInfo.ctors.all fun ctorName =>
      match env.find? ctorName with
      | some (.ctorInfo ctorInfo) => ctorInfo.numFields == 0
      | _ => false
  | _ => false

private meta def mkPrimitive (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  let env ← Lean.getEnv
  for declName in declNames do
    let declId := Lean.mkIdent declName
    if Lean.isStructure env declName then
      Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, AppFrame.Deriving.ToJsonTransparent, AppFrame.Deriving.FromJsonTransparent, AppFrame.Postgres.PgType, AppFrame.Postgres.ToSqlParam, AppFrame.Postgres.FromSqlValue, AppFrame.Zod.ZodSchema for $declId))
      Validation.Deriving.tryDeriveForwardValidatable declName
      Deriving.tryDeriveForwardToString declName
    else
      Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, Lean.ToJson, Lean.FromJson for $declId))
      Lean.Elab.Command.elabCommand (← `(deriving instance AppFrame.Postgres.PgType, AppFrame.Postgres.ToSqlParam, AppFrame.Postgres.FromSqlValue for $declId))
      if isNullaryInductive env declName then
        Lean.Elab.Command.elabCommand (← `(deriving instance AppFrame.Zod.ZodSchema for $declId))
      else
        Deriving.tryDerive ``AppFrame.Zod.ZodSchema declId
      Validation.Deriving.tryDeriveForwardValidatable declName
    Deriving.tryDerive ``DecidableEq declId
    Deriving.tryDerive ``Hashable declId
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``Primitive mkPrimitive

end AppFrame
