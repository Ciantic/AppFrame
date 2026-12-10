module

public meta import Lean
public meta import AppFrame.Postgres.Table
public meta import AppFrame.Postgres.Attributes
public meta import AppFrame.Relations

namespace AppFrame.Postgres

meta section

private def unwrapOption (ty : Lean.Expr) : Lean.Expr × Bool :=
  if ty.isAppOfArity ``Option 1 then
    (ty.appArg!, true)
  else
    (ty, false)

private def colsMatchKey (cols key : List String) : Bool :=
  cols.length == key.length && cols.all (key.contains ·)

private def isCoveredByPrefix (cols : List String) (existing : List (List String)) : Bool :=
  existing.any fun k => cols.length <= k.length && (k.take cols.length == cols)

private def onDeleteToStx (act : AppFrame.Relations.OnDeleteAction) :
    Lean.Elab.Command.CommandElabM (Lean.TSyntax `term) :=
  match act with
  | .noAction => `(AppFrame.Relations.OnDeleteAction.noAction)
  | .restrict => `(AppFrame.Relations.OnDeleteAction.restrict)
  | .cascade => `(AppFrame.Relations.OnDeleteAction.cascade)
  | .setNull => `(AppFrame.Relations.OnDeleteAction.setNull)
  | .setDefault => `(AppFrame.Relations.OnDeleteAction.setDefault)

private def optStringToStx : Option String → Lean.Elab.Command.CommandElabM (Lean.TSyntax `term)
  | some s => `(some $(Lean.Syntax.mkStrLit s))
  | none => `(none)

private def mkTable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  let naming : SchemaNaming := {}
  let tableName := SchemaNaming.formatTableName naming declName.getString!
  let pkOverride? := AppFrame.Postgres.getDbPrimaryKeyFields env declName

  let relEntries := AppFrame.Relations.getDbRelationsFrom env declName
  let fkEntries := relEntries.filter fun e => e.foreignKey.isSome
  let mut fkColNames : Array String := #[]
  for entry in fkEntries do
    for (localCol, _) in entry.joinColumns do
      let formatted := SchemaNaming.formatColumnName naming localCol
      if !fkColNames.contains formatted then
        fkColNames := fkColNames.push formatted

  let mut colStxs : Array (Lean.TSyntax `term) := #[]
  let mut hasId := false
  let mut ownerTenantCol : Option String := none
  let mut idCols : Array String := #[]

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
      idCols := idCols.push colName

    let isFk := fkColNames.contains colName || (isFkCandidate && !isId)

    let defaultSqlStx ←
      match resolveDbDefaultSql env declName fieldName innerConstName (isForeignKey := isFk) with
      | some sql =>
        let sqlLit := Lean.Syntax.mkStrLit sql
        `(some $sqlLit)
      | none =>
        if getDbFieldDefault env declName fieldName == some none then
          `(none)
        else if innerTy.isAppOfArity ``List 1 || innerTy.isAppOfArity ``Array 1 then
          `(match AppFrame.Postgres.PgType.pgType $fieldTyStx with
            | AppFrame.Postgres.PgTypeKind.array elem => some ("'{}'::" ++ elem.toSql ++ "[]")
            | _ => some "'[]'::jsonb")
        else
          `(none)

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

  let pkCols : List String :=
    match pkOverride? with
    | some pkFields => pkFields.toList.map fun f => SchemaNaming.formatColumnName naming f.toString
    | none => if hasId then ["id"] else idCols.toList
  let pkStxs : Array (Lean.TSyntax `term) := pkCols.toArray.map Lean.quote

  let ownerTenantStx ← match ownerTenantCol with
    | some tc => `(some $(Lean.Syntax.mkStrLit tc))
    | none => `(none)

  let uniqueColLists : List (List String) :=
    match ownerTenantCol, hasId with
    | some tc, true => [[tc, "id"]]
    | _, _ => []
  let uniqueStxs : Array (Lean.TSyntax `term) ← uniqueColLists.toArray.mapM fun uq => do
    let lits : Array (Lean.TSyntax `term) := uq.toArray.map Lean.quote
    `([$[$lits],*])

  let selfMeta : AppFrame.Postgres.DbTableMeta :=
    { tableName
      primaryKey := pkCols
      ownerTenantColumn := ownerTenantCol
      uniqueConstraints := uniqueColLists
      fkColumns := fkColNames.toList }

  let mut fkStxs : Array (Lean.TSyntax `term) := #[]
  let mut idxStxs : Array (Lean.TSyntax `term) := #[]
  let mut coveredPrefixes : List (List String) := ([pkCols] ++ uniqueColLists).filter (!·.isEmpty)

  for entry in fkEntries do
    let some fkCfg := entry.foreignKey | unreachable!
    let dstMeta ←
      if entry.dstType == declName then
        pure selfMeta
      else
        match AppFrame.Postgres.getDbTableMeta env entry.dstType with
        | some m => pure m
        | none =>
          throwError "DbTable: foreign key relation `{entry.constName}` on `{declName}` targets `{entry.dstType}`, which does not have a derived `AppFrame.Postgres.Table` instance"

    let localCols := entry.joinColumns.map fun (l, _) => SchemaNaming.formatColumnName naming l
    let refCols := entry.joinColumns.map fun (_, r) => SchemaNaming.formatColumnName naming r

    let validTargets := dstMeta.primaryKey :: dstMeta.uniqueConstraints
    if !validTargets.any (colsMatchKey refCols ·) then
      throwError "DbTable: foreign key relation `{entry.constName}` on `{declName}` references `{refCols}` on `{entry.dstType}` (`{dstMeta.tableName}`), which is neither its primary key (`{dstMeta.primaryKey}`) nor a unique constraint (`{dstMeta.uniqueConstraints}`)"

    if fkCfg.tenantScoped then
      match ownerTenantCol, dstMeta.ownerTenantColumn with
      | some srcTc, some dstTc =>
        let hasTenantPair := entry.joinColumns.any fun (l, r) =>
          SchemaNaming.formatColumnName naming l == srcTc &&
          SchemaNaming.formatColumnName naming r == dstTc
        if !hasTenantPair then
          throwError "DbTable: foreign key relation `{entry.constName}` from tenant-scoped `{declName}` to tenant-scoped `{entry.dstType}` must include `({srcTc}, {dstTc})` in `joinColumns` (or set `tenantScoped := false`)"
      | _, _ => pure ()

    let localColLits : Array (Lean.TSyntax `term) := localCols.toArray.map Lean.quote
    let refTableLit := Lean.Syntax.mkStrLit dstMeta.tableName
    let refColLits : Array (Lean.TSyntax `term) := refCols.toArray.map Lean.quote
    let onDeleteStx ← onDeleteToStx fkCfg.onDelete
    let fkNameStx ← optStringToStx fkCfg.name

    let fkStx ← `(
      { columns := [$[$localColLits],*]
        refTable := $refTableLit
        refColumns := [$[$refColLits],*]
        onDelete := $onDeleteStx
        name := $fkNameStx }
    )
    fkStxs := fkStxs.push fkStx

    if fkCfg.index && !isCoveredByPrefix localCols coveredPrefixes then
      let idxStx ← `({ columns := [$[$localColLits],*] })
      idxStxs := idxStxs.push idxStx
      coveredPrefixes := coveredPrefixes ++ [localCols]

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
  Lean.modifyEnv fun env => AppFrame.Postgres.registerDbTableMeta env declName selfMeta
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``Table mkTable

end AppFrame.Postgres
