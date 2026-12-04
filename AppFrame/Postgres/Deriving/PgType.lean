module

public meta import Lean
public import AppFrame.Postgres.PgType

namespace AppFrame.Postgres

private meta def isNullaryInductive (env : Lean.Environment) (indInfo : Lean.InductiveVal) : Bool :=
  indInfo.ctors.all fun ctorName =>
    match env.find? ctorName with
    | some (.ctorInfo ctorInfo) => ctorInfo.numFields == 0
    | _ => false

private meta def isTransparentType (env : Lean.Environment) (declName : Lean.Name) :
    Lean.Elab.Command.CommandElabM Bool := do
  if !env.contains `AppFrame.IsTransparent then
    return false
  Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM `AppFrame.IsTransparent #[Lean.mkConst declName])
    return inst.isSome

private meta def hasToJsonInstance (declName : Lean.Name) :
    Lean.Elab.Command.CommandElabM Bool := do
  Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``Lean.ToJson #[Lean.mkConst declName])
    return inst.isSome

private meta def mkPgType (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  let declId := Lean.mkIdent declName
  let isPriv := Lean.isPrivateName declName
  if Lean.isStructure env declName then
    let fields := Lean.getStructureFields env declName
    if fields.size == 1 && ((← isTransparentType env declName) || !(← hasToJsonInstance declName)) then
      let projName := declName ++ fields[0]!
      let some cinfo := env.find? projName
        | throwError "Could not find projection {projName}"
      let fieldTyStx ← Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing cinfo.type fun _ body =>
          Lean.PrettyPrinter.delab body
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Postgres.PgType $declId where
            pgType := AppFrame.Postgres.PgType.pgType $fieldTyStx
            nullable := AppFrame.Postgres.PgType.nullable $fieldTyStx
        )
      else
        `(
          public instance (priority := low) : AppFrame.Postgres.PgType $declId where
            pgType := AppFrame.Postgres.PgType.pgType $fieldTyStx
            nullable := AppFrame.Postgres.PgType.nullable $fieldTyStx
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Postgres.PgType $declId where
            pgType := AppFrame.Postgres.PgTypeKind.jsonb
        )
      else
        `(
          public instance (priority := low) : AppFrame.Postgres.PgType $declId where
            pgType := AppFrame.Postgres.PgTypeKind.jsonb
        )
      Lean.Elab.Command.elabCommand cmd
      return true

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
      return false
    let pgKind ←
      if isNullaryInductive env indInfo then
        `(AppFrame.Postgres.PgTypeKind.text)
      else
        `(AppFrame.Postgres.PgTypeKind.jsonb)
    let cmd ← if isPriv then
      `(
        instance (priority := low) : AppFrame.Postgres.PgType $declId where
          pgType := $pgKind
      )
    else
      `(
        public instance (priority := low) : AppFrame.Postgres.PgType $declId where
          pgType := $pgKind
      )
    Lean.Elab.Command.elabCommand cmd
    return true
  | _ => return false

meta initialize
  Lean.Elab.registerDerivingHandler ``PgType mkPgType

end AppFrame.Postgres
