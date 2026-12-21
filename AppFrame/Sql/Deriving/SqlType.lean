module

public meta import Lean
public import AppFrame.Sql.Type

namespace AppFrame.Sql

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

private meta def mkSqlType (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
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
          instance (priority := low) : AppFrame.Sql.SqlType $declId where
            sqlType := AppFrame.Sql.SqlType.sqlType $fieldTyStx
            nullable := AppFrame.Sql.SqlType.nullable $fieldTyStx
        )
      else
        `(
          public instance (priority := low) : AppFrame.Sql.SqlType $declId where
            sqlType := AppFrame.Sql.SqlType.sqlType $fieldTyStx
            nullable := AppFrame.Sql.SqlType.nullable $fieldTyStx
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Sql.SqlType $declId where
            sqlType := AppFrame.Sql.SqlTypeKind.jsonb
        )
      else
        `(
          public instance (priority := low) : AppFrame.Sql.SqlType $declId where
            sqlType := AppFrame.Sql.SqlTypeKind.jsonb
        )
      Lean.Elab.Command.elabCommand cmd
      return true

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
      return false
    let sqlKind ←
      if isNullaryInductive env indInfo then
        `(AppFrame.Sql.SqlTypeKind.text)
      else
        `(AppFrame.Sql.SqlTypeKind.jsonb)
    let cmd ← if isPriv then
      `(
        instance (priority := low) : AppFrame.Sql.SqlType $declId where
          sqlType := $sqlKind
      )
    else
      `(
        public instance (priority := low) : AppFrame.Sql.SqlType $declId where
          sqlType := $sqlKind
      )
    Lean.Elab.Command.elabCommand cmd
    return true
  | _ => return false

meta initialize
  Lean.Elab.registerDerivingHandler ``SqlType mkSqlType

end AppFrame.Sql
