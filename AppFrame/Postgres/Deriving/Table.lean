module

public meta import Lean
public meta import AppFrame.Postgres.Table
public meta import AppFrame.Postgres.Attributes

namespace AppFrame.Postgres

meta section

private def unwrapOption (ty : Lean.Expr) : Lean.Expr × Bool :=
  if ty.isAppOfArity ``Option 1 then
    (ty.appArg!, true)
  else
    (ty, false)

private def isIdTypeName (n : Lean.Name) : Bool :=
  let s := n.getString!
  s.endsWith "Id" && s.length > 2

private def stripIdSuffix (s : String) : String :=
  if s.endsWith "Id" && s.length > 2 then
    s.toList.take (s.length - 2) |> String.ofList
  else
    s

private def mkTable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  let naming : SchemaNaming := {}
  let tableName := SchemaNaming.formatTableName naming declName.getString!
  let pkOverride? := AppFrame.Postgres.getDbPrimaryKeyFields env declName

  let mut colStxs : Array (Lean.TSyntax `term) := #[]
  let mut hasId := false
  let mut ownerTenantCol : Option String := none
  let mut idCols : Array String := #[]
  let mut fkInfos : Array (String × Lean.Name × Bool) := #[]

  for fieldName in fields do
    let projName := declName ++ fieldName
    let some cinfo := env.find? projName
      | throwError "Could not find projection {projName}"
    let (fieldTyStx, innerTy, isTenantKey) ← Lean.Elab.Command.liftTermElabM do
      Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
        let stx ← Lean.PrettyPrinter.delab body
        let (inner, _) := unwrapOption body
        let tenantInst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``PgTenantKey #[inner])
        return (stx, inner, tenantInst.isSome)

    let rawName := fieldName.toString
    let colName := SchemaNaming.formatColumnName naming rawName
    let isId := rawName == "id"
    let isPkCol := match pkOverride? with
      | some pkFields => pkFields.contains fieldName
      | none => isId
    let isOwnerTenant := isTenantKey && (rawName == "tenantId" || rawName == "ownerTenantId")

    if isId then
      hasId := true
    if isOwnerTenant && ownerTenantCol.isNone then
      ownerTenantCol := some colName

    let innerConstName := innerTy.getAppFn.constName?
    let isFkCandidate := match innerConstName with
      | some n => isIdTypeName n
      | none => false

    if isFkCandidate && !isId then
      let some n := innerConstName | unreachable!
      idCols := idCols.push colName
      fkInfos := fkInfos.push (colName, n, isOwnerTenant)

    let defaultSqlStx ← match innerConstName with
      | some n =>
        let short := n.getString!
        if short == "CreatedAt" || short == "UpdatedAt" then
          `(some "now()")
        else if short == "Version" then
          `(some "0")
        else if innerTy.isAppOfArity ``List 1 || innerTy.isAppOfArity ``Array 1 then
          `(match AppFrame.Postgres.PgType.pgType $fieldTyStx with
            | AppFrame.Postgres.PgTypeKind.array elem => some ("'{}'::" ++ elem.toSql ++ "[]")
            | _ => some "'[]'::jsonb")
        else if isId then
          `(if AppFrame.Postgres.PgType.pgType $fieldTyStx == AppFrame.Postgres.PgTypeKind.uuid then some "uuidv7()" else none)
        else
          `(none)
      | none => `(none)

    let colNameLit := Lean.Syntax.mkStrLit colName
    let isPkColIdent := Lean.mkIdent (if isPkCol then ``true else ``false)
    let isOwnerIdent := Lean.mkIdent (if isOwnerTenant then ``true else ``false)

    let colStx ← `(
      { name := $colNameLit
        pgType := AppFrame.Postgres.PgType.pgType $fieldTyStx
        nullable := AppFrame.Postgres.PgType.nullable $fieldTyStx
        primaryKey := $isPkColIdent
        unique := false
        isOwnerTenant := $isOwnerIdent
        defaultSql := $defaultSqlStx
        generatedSql := none }
    )
    colStxs := colStxs.push colStx

  let pkStxs : Array (Lean.TSyntax `term) :=
    match pkOverride? with
    | some pkFields => pkFields.map fun f => Lean.quote (SchemaNaming.formatColumnName naming f.toString)
    | none => if hasId then #[Lean.quote "id"] else idCols.map Lean.quote

  let ownerTenantStx ← match ownerTenantCol with
    | some tc => `(some $(Lean.Syntax.mkStrLit tc))
    | none => `(none)

  let uniqueStxs : Array (Lean.TSyntax `term) ←
    match ownerTenantCol, hasId with
    | some tc, true => do
      let u ← `([$(Lean.Syntax.mkStrLit tc), "id"])
      pure #[u]
    | _, _ => pure #[]

  let mut fkStxs : Array (Lean.TSyntax `term) := #[]
  let mut idxStxs : Array (Lean.TSyntax `term) := #[]

  for (colName, idTypeName, isOwner) in fkInfos do
    let colLit := Lean.Syntax.mkStrLit colName
    let refBase := stripIdSuffix idTypeName.getString!
    let refTableLit := Lean.Syntax.mkStrLit (SchemaNaming.formatTableName naming refBase)
    let targetModelName := idTypeName.getPrefix ++ Lean.Name.mkSimple refBase

    let hasTargetTable ← Lean.Elab.Command.liftTermElabM do
      if env.contains targetModelName then
        let inst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``AppFrame.Postgres.Table #[Lean.mkConst targetModelName])
        pure inst.isSome
      else
        pure false

    let fkStx ←
      match ownerTenantCol, isOwner, hasTargetTable with
      | some tc, false, true =>
        let tcLit := Lean.Syntax.mkStrLit tc
        let targetId := Lean.mkIdent targetModelName
        `(
          match (@AppFrame.Postgres.Table.schema $targetId _).ownerTenantColumn with
          | some refTc =>
            { columns := [$tcLit, $colLit]
              refTable := $refTableLit
              refColumns := [refTc, "id"] }
          | none =>
            { columns := [$colLit]
              refTable := $refTableLit
              refColumns := ["id"] }
        )
      | _, _, _ =>
        `(
          { columns := [$colLit]
            refTable := $refTableLit
            refColumns := ["id"] }
        )
    fkStxs := fkStxs.push fkStx
    let idxStx ← `({ columns := [$colLit] })
    idxStxs := idxStxs.push idxStx

  let tableNameLit := Lean.Syntax.mkStrLit tableName
  let declId := Lean.mkIdent declName
  let cmd ← if Lean.isPrivateName declName then
    `(
      instance : AppFrame.Postgres.Table $declId where
        schema :=
          { name := $tableNameLit
            columns := [$[$colStxs],*]
            primaryKey := [$[$pkStxs],*]
            ownerTenantColumn := $ownerTenantStx
            uniqueConstraints := [$[$uniqueStxs],*]
            indexes := [$[$idxStxs],*]
            foreignKeys := [$[$fkStxs],*] }
    )
  else
    `(
      public instance : AppFrame.Postgres.Table $declId where
        schema :=
          { name := $tableNameLit
            columns := [$[$colStxs],*]
            primaryKey := [$[$pkStxs],*]
            ownerTenantColumn := $ownerTenantStx
            uniqueConstraints := [$[$uniqueStxs],*]
            indexes := [$[$idxStxs],*]
            foreignKeys := [$[$fkStxs],*] }
    )
  Lean.Elab.Command.elabCommand cmd
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``Table mkTable

end AppFrame.Postgres
