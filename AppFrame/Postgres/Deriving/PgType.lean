module

public meta import Lean
public import AppFrame.Postgres.PgType

namespace AppFrame.Postgres

private meta def mkPgType (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  if fields.size != 1 then
    throwError "AppFrame.Postgres.PgType deriving only supports single-field structures"
  let projName := declName ++ fields[0]!
  let some cinfo := env.find? projName
    | throwError "Could not find projection {projName}"
  let fieldTyStx ← Lean.Elab.Command.liftTermElabM do
    Lean.Meta.forallTelescopeReducing cinfo.type fun _ body =>
      Lean.PrettyPrinter.delab body
  let declId := Lean.mkIdent declName
  let cmd ← if Lean.isPrivateName declName then
    `(
      instance : AppFrame.Postgres.PgType $declId where
        pgType := AppFrame.Postgres.PgType.pgType $fieldTyStx
        nullable := AppFrame.Postgres.PgType.nullable $fieldTyStx
    )
  else
    `(
      public instance : AppFrame.Postgres.PgType $declId where
        pgType := AppFrame.Postgres.PgType.pgType $fieldTyStx
        nullable := AppFrame.Postgres.PgType.nullable $fieldTyStx
    )
  Lean.Elab.Command.elabCommand cmd
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``PgType mkPgType

end AppFrame.Postgres
