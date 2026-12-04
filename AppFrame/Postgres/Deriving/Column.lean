module

public meta import Lean
public import AppFrame.Postgres.Deriving.PgType
public import AppFrame.Postgres.Deriving.Sql

namespace AppFrame.Postgres

/-- Marker for deriving `AppFrame.Postgres.PgType`, `AppFrame.Postgres.ToSqlValue`,
and `AppFrame.Postgres.FromSqlValue` at `low` priority. -/
public def Column : Unit := ()

private meta def mkColumn (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  for declName in declNames do
    let declId := Lean.mkIdent declName
    Lean.Elab.Command.elabCommand (← `(deriving instance AppFrame.Postgres.PgType, AppFrame.Postgres.ToSqlValue, AppFrame.Postgres.FromSqlValue for $declId))
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``Column mkColumn

end AppFrame.Postgres
