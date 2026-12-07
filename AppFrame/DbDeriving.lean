module

public import AppFrame.Payload
public import AppFrame.Transparent
public import AppFrame.Postgres
public import AppFrame.Repository.Queryable.Attributes
public import AppFrame.Repository.Queryable.Deriving
public import AppFrame.Repository.Insertable.Deriving

namespace AppFrame

/-- Shorthand deriving `AppFrame.Payload` and `AppFrame.Postgres.Table`. -/
public def DbTable : Unit := ()

/-- Shorthand deriving PostgreSQL column and value/wire instances by type shape:
- Single-field `structure`: `AppFrame.Transparent` + `AppFrame.Postgres.Column`
- `inductive` or multi-field `structure`: `AppFrame.Payload` + `AppFrame.Postgres.Column`

For a single-field non-transparent JSONB object, derive `AppFrame.Payload, AppFrame.Postgres.Column` explicitly. -/
public def DbColumn : Unit := ()

private meta def mkDbTable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  for declName in declNames do
    let declId := Lean.mkIdent declName
    Lean.Elab.Command.elabCommand (← `(deriving instance AppFrame.Payload, AppFrame.Postgres.Table for $declId))
  return true

private meta def mkDbColumn (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  let env ← Lean.getEnv
  for declName in declNames do
    let declId := Lean.mkIdent declName
    if Lean.isStructure env declName && (Lean.getStructureFields env declName).size == 1 then
      Lean.Elab.Command.elabCommand (← `(deriving instance AppFrame.Transparent, AppFrame.Postgres.Column for $declId))
    else
      Lean.Elab.Command.elabCommand (← `(deriving instance AppFrame.Payload, AppFrame.Postgres.Column for $declId))
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``DbTable mkDbTable
  Lean.Elab.registerDerivingHandler ``DbColumn mkDbColumn

end AppFrame
