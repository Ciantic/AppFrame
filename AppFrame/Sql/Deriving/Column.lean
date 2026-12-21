module

public meta import Lean
public import AppFrame.Sql.Deriving.SqlType
public import AppFrame.Sql.Deriving.SqlValue

namespace AppFrame.Sql

/-- Marker for deriving `AppFrame.Sql.SqlType`, `AppFrame.Sql.ToSqlValue`,
and `AppFrame.Sql.FromSqlValue` at `low` priority. -/
public def Column : Unit := ()

private meta def mkColumn (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  for declName in declNames do
    let declId := Lean.mkIdent declName
    Lean.Elab.Command.elabCommand (← `(deriving instance AppFrame.Sql.SqlType, AppFrame.Sql.ToSqlValue, AppFrame.Sql.FromSqlValue for $declId))
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``Column mkColumn

end AppFrame.Sql
