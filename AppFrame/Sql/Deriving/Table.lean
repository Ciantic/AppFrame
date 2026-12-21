module

public meta import Lean
public meta import AppFrame.Sql.Table
public meta import AppFrame.Sql.Attributes
public meta import AppFrame.Relations
public import AppFrame.Validation.Core

namespace AppFrame.Sql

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

/-- Reduce a `SqlType.sqlType fieldTy` expression into a concrete `SqlTypeKind` for compile-time checks. -/
private partial def reduceSqlTypeKind (e : Lean.Expr) : Lean.Meta.MetaM (Option SqlTypeKind) := do
  let e ← Lean.Meta.whnf e
  match e.getAppFn.constName? with
  | some ``SqlTypeKind.int16 => return some .int16
  | some ``SqlTypeKind.int32 => return some .int32
  | some ``SqlTypeKind.int64 => return some .int64
  | some ``SqlTypeKind.float32 => return some .float32
  | some ``SqlTypeKind.float64 => return some .float64
  | some ``SqlTypeKind.money => return some .money
  | some ``SqlTypeKind.decimal => return some (.decimal none none)
  | some ``SqlTypeKind.text => return some .text
  | some ``SqlTypeKind.bytea => return some .bytea
  | some ``SqlTypeKind.plainDateTime => return some .plainDateTime
  | some ``SqlTypeKind.timestamp => return some .timestamp
  | some ``SqlTypeKind.plainDate => return some .plainDate
  | some ``SqlTypeKind.plainTime => return some .plainTime
  | some ``SqlTypeKind.timetz => return some .timetz
  | some ``SqlTypeKind.interval => return some .interval
  | some ``SqlTypeKind.boolean => return some .boolean
  | some ``SqlTypeKind.uuid => return some .uuid
  | some ``SqlTypeKind.jsonb => return some .jsonb
  | some ``SqlTypeKind.json => return some .json
  | some ``SqlTypeKind.array =>
    let args := e.getAppArgs
    if h : 0 < args.size then
      let elem? ← reduceSqlTypeKind args[0]
      return elem?.map SqlTypeKind.array
    else
      return none
  | _ => return none

private def validateDefaultValueForKind (label : String) (dv : DefaultValue) (kind : SqlTypeKind) :
    Lean.CoreM Unit := do
  match dv with
  | .text _ =>
    match kind with
    | .text => pure ()
    | _ =>
      throwError "@[db_default] text literal on {label} is incompatible with logical type `{kind}`"
  | .integer n =>
    match kind with
    | .int16 =>
      if n < -32768 || n > 32767 then
        throwError "@[db_default] integer literal {n} on {label} overflows `int16` (-32768..32767)"
    | .int32 =>
      if n < -2147483648 || n > 2147483647 then
        throwError "@[db_default] integer literal {n} on {label} overflows `int32`"
    | .int64 =>
      if n < -9223372036854775808 || n > 9223372036854775807 then
        throwError "@[db_default] integer literal {n} on {label} overflows `int64`"
    | _ =>
      throwError "@[db_default] integer literal on {label} is incompatible with logical type `{kind}`"
  | .boolean _ =>
    match kind with
    | .boolean => pure ()
    | _ =>
      throwError "@[db_default] boolean literal on {label} is incompatible with logical type `{kind}`"
  | .now =>
    match kind with
    | .timestamp => pure ()
    | _ =>
      throwError "@[db_default] `now` on {label} requires an instant (`timestamp`) column, got `{kind}`"
  | .uuidV7 =>
    match kind with
    | .uuid => pure ()
    | _ =>
      throwError "@[db_default] `uuidV7` on {label} requires a `uuid` column, got `{kind}`"
  | .app _ => pure ()

private def validateDefaultSpecForKind (label : String) (spec : DefaultSpec) (kind : SqlTypeKind) :
    Lean.CoreM Unit := do
  match spec with
  | .common dv => validateDefaultValueForKind label dv kind
  | .byBackend branches =>
    for (_, branch) in branches do
      if let .value dv := branch then
        validateDefaultValueForKind label dv kind

/-- Build an `IO SqlValue` action syntax calling `fnName`, wrapping through `wrapperChain`
(outermost to innermost), validating with `Validatable` if available, and encoding with `toSqlValue`. -/
private def mkAppGeneratorActionStx (fnName : Lean.Name) (wrapperChain : Array Lean.Name)
    (innerTy : Lean.Expr) (innerTyStx : Lean.TSyntax `term) :
    Lean.Elab.Command.CommandElabM (Lean.TSyntax `term) := do
  let fnIdent := Lean.mkIdent fnName
  let hasValidatable ← Lean.Elab.Command.liftTermElabM do
    let inst? ← Lean.Meta.synthInstance?
      (← Lean.Meta.mkAppM ``AppFrame.Validation.Validatable #[innerTy])
    return inst?.isSome
  -- Build wrapping expression from innermost to outermost
  let mut wrappedExpr : Lean.TSyntax `term ← `(rawVal)
  for wrapperName in wrapperChain.reverse do
    let wIdent := Lean.mkIdent wrapperName
    wrappedExpr ← `((⟨$wrappedExpr⟩ : $wIdent))
  if hasValidatable then
    `(do
      let rawVal ← ($fnIdent)
      let val : $innerTyStx := $wrappedExpr
      match AppFrame.Validation.Validatable.validate val with
      | .ok normalized => return AppFrame.Sql.toSqlValue normalized
      | .error errs =>
        let msg := errs.toList.map (fun e => e.message) |> String.intercalate "; "
        throw (IO.userError s!"generated default failed validation: {msg}"))
  else
    `(do
      let rawVal ← ($fnIdent)
      let val : $innerTyStx := $wrappedExpr
      return AppFrame.Sql.toSqlValue val)

private def mkTable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  let naming : SchemaNaming := {}
  let tableName := SchemaNaming.formatTableName naming declName.getString!
  let pkOverride? := AppFrame.Sql.getDbPrimaryKeyFields env declName
  let wgFields := AppFrame.Sql.getDbWriteGuardFields env declName

  let relEntries := AppFrame.Relations.getDbRelationsFrom env declName
  let fkEntries := relEntries.filter fun e => e.foreignKey.isSome
  let mut fkColNames : Array String := #[]
  for entry in fkEntries do
    for (localCol, _) in entry.joinColumns do
      let formatted := SchemaNaming.formatColumnName naming localCol
      if !fkColNames.contains formatted then
        fkColNames := fkColNames.push formatted

  let mut colStxs : Array (Lean.TSyntax `term) := #[]
  let mut resolverAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  let mut hasId := false
  let mut writeGuardCols : Array String := #[]
  let mut idCols : Array String := #[]

  for colIdx in [:fields.size] do
    let fieldName := fields[colIdx]!
    let projName := declName ++ fieldName
    let some cinfo := env.find? projName
      | throwError "Could not find projection {projName}"
    let (fieldTyStx, innerTy, innerTyStx, kind?) ← Lean.Elab.Command.liftTermElabM do
      Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
        let stx ← Lean.PrettyPrinter.delab body
        let (inner, _) := unwrapOption body
        let innerStx ← Lean.PrettyPrinter.delab inner
        let sqlTypeInst? ← Lean.Meta.synthInstance?
          (← Lean.Meta.mkAppM ``AppFrame.Sql.SqlType #[body])
        let k? ← match sqlTypeInst? with
          | some inst =>
            let kindExpr ← Lean.Meta.mkAppOptM ``AppFrame.Sql.SqlType.sqlType #[some body, some inst]
            reduceSqlTypeKind kindExpr
          | none => pure none
        return (stx, inner, innerStx, k?)

    let rawName := fieldName.toString
    let colName := SchemaNaming.formatColumnName naming rawName
    let isId := rawName == "id"
    let isPkCol := match pkOverride? with
      | some pkFields => pkFields.contains fieldName
      | none => isId
    let isWriteGuard := wgFields.contains fieldName

    if isId then
      hasId := true
    if isWriteGuard then
      writeGuardCols := writeGuardCols.push colName

    let innerConstName := innerTy.getAppFn.constName?
    let isFkCandidate := match innerConstName with
      | some n => isIdTypeName n
      | none => false
    if isFkCandidate && !isId then
      idCols := idCols.push colName

    let isFk := fkColNames.contains colName || (isFkCandidate && !isId)

    -- Reject explicit field-level defaults on write guards
    if isWriteGuard then
      if let some (some _) := getDbFieldDefault env declName fieldName then
        throwError "DbTable: `@[db_default]` cannot be declared on write-guard field `{declName}.{fieldName}`"

    let resolved? ← match resolveDbDefault env declName fieldName innerConstName
        (isForeignKey := isFk) (isWriteGuard := isWriteGuard) with
      | .ok r => pure r
      | .error err => throwError "DbTable: {err}"

    -- Validate Version initial value = 0
    if innerConstName.map (·.getString!) == some "Version" then
      match resolved? with
      | some { spec := .common (.integer 0), .. } => pure ()
      | some { spec := .byBackend branches, .. } =>
        unless branches.all (·.2 == .value (.integer 0)) do
          throwError "DbTable: Version defaults must all be literal 0"
      | _ =>
        throwError "DbTable: `Version` field `{declName}.{fieldName}` must have initial default `literal 0`"

    if let (some resolved, some kind) := (resolved?, kind?) then
      Lean.Elab.Command.liftCoreM <| validateDefaultSpecForKind s!"`{declName}.{fieldName}`" resolved.spec kind

    -- Collect runtime `app` default resolver arms for this column
    if let some resolved := resolved? then
      let colIdxLit := Lean.Syntax.mkNumLit (toString colIdx)
      match resolved.spec with
      | .common (.app fnName) =>
        let action ← mkAppGeneratorActionStx fnName resolved.wrapperChain innerTy innerTyStx
        resolverAlts := resolverAlts.push (← `(Lean.Parser.Term.matchAltExpr| | _, $colIdxLit => some ($action)))
      | .byBackend branches =>
        for (id, branch) in branches do
          if let .value (.app fnName) := branch then
            let action ← mkAppGeneratorActionStx fnName resolved.wrapperChain innerTy innerTyStx
            let name := Lean.Syntax.mkStrLit id.name
            resolverAlts := resolverAlts.push (← `(Lean.Parser.Term.matchAltExpr| | $name, $colIdxLit => some ($action)))
      | _ => pure ()

    let defaultSpecStx ← match resolved? with
      | some resolved =>
        let specStx ← defaultSpecToStx resolved.spec
        `(some $specStx)
      | none => `(none)

    let implicitEmptyColl :=
      resolved?.isNone &&
      getDbFieldDefault env declName fieldName != some none &&
      (innerTy.isAppOfArity ``List 1 || innerTy.isAppOfArity ``Array 1)

    let colNameLit := Lean.Syntax.mkStrLit colName
    let isPkColIdent := Lean.mkIdent (if isPkCol then ``true else ``false)
    let isWgIdent := Lean.mkIdent (if isWriteGuard then ``true else ``false)
    let implicitEmptyIdent := Lean.mkIdent (if implicitEmptyColl then ``true else ``false)

    let colStx ← `(
      { name := $colNameLit
        sqlType := AppFrame.Sql.SqlType.sqlType $fieldTyStx
        nullable := AppFrame.Sql.SqlType.nullable $fieldTyStx
        primaryKey := $isPkColIdent
        unique := false
        isWriteGuard := $isWgIdent
        defaultSpec := $defaultSpecStx
        implicitEmptyCollectionDefault := $implicitEmptyIdent
        generatedSql := none }
    )
    colStxs := colStxs.push colStx

  let pkCols : List String :=
    match pkOverride? with
    | some pkFields => pkFields.toList.map fun f => SchemaNaming.formatColumnName naming f.toString
    | none => if hasId then ["id"] else idCols.toList
  let pkStxs : Array (Lean.TSyntax `term) := pkCols.toArray.map Lean.quote

  let wgColList : List String := writeGuardCols.toList
  let wgStxs : Array (Lean.TSyntax `term) := writeGuardCols.map Lean.quote

  let uniqueColLists : List (List String) :=
    if hasId && !wgColList.isEmpty then
      let nonPkWgs := wgColList.filter fun c => !pkCols.contains c
      if nonPkWgs.isEmpty then [] else [nonPkWgs ++ ["id"]]
    else
      []
  let uniqueStxs : Array (Lean.TSyntax `term) ← uniqueColLists.toArray.mapM fun uq => do
    let lits : Array (Lean.TSyntax `term) := uq.toArray.map Lean.quote
    `([$[$lits],*])

  let selfMeta : AppFrame.Sql.DbTableMeta :=
    { tableName
      primaryKey := pkCols
      writeGuards := wgColList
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
        match AppFrame.Sql.getDbTableMeta env entry.dstType with
        | some m => pure m
        | none =>
          throwError "DbTable: foreign key relation `{entry.constName}` on `{declName}` targets `{entry.dstType}`, which does not have a derived `AppFrame.Sql.Table` instance"

    let localCols := entry.joinColumns.map fun (l, _) => SchemaNaming.formatColumnName naming l
    let refCols := entry.joinColumns.map fun (_, r) => SchemaNaming.formatColumnName naming r

    let validTargets := dstMeta.primaryKey :: dstMeta.uniqueConstraints
    if !validTargets.any (colsMatchKey refCols ·) then
      throwError "DbTable: foreign key relation `{entry.constName}` on `{declName}` references `{refCols}` on `{entry.dstType}` (`{dstMeta.tableName}`), which is neither its primary key (`{dstMeta.primaryKey}`) nor a unique constraint (`{dstMeta.uniqueConstraints}`)"

    if fkCfg.guardScoped then
      for dstWg in dstMeta.writeGuards do
        if wgColList.contains dstWg then
          let hasWgPair := entry.joinColumns.any fun (l, r) =>
            SchemaNaming.formatColumnName naming l == dstWg &&
            SchemaNaming.formatColumnName naming r == dstWg
          if !hasWgPair then
            throwError "DbTable: foreign key relation `{entry.constName}` from guard-scoped `{declName}` to guard-scoped `{entry.dstType}` must include `({dstWg}, {dstWg})` in `joinColumns` (or set `guardScoped := false`)"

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

  let defaultResolverStx ←
    if resolverAlts.isEmpty then
      `(AppFrame.Sql.emptyDefaultResolver)
    else
      let fallbackAlt ← `(Lean.Parser.Term.matchAltExpr| | _, _ => none)
      let allAlts := resolverAlts.push fallbackAlt
      `(fun backend colIdx => match backend.name, colIdx with $allAlts:matchAlt*)

  let tableNameLit := Lean.Syntax.mkStrLit tableName
  let declId := Lean.mkIdent declName
  let cmd ← if Lean.isPrivateName declName then
    `(
      instance : AppFrame.Sql.Table $declId where
        schema :=
          { name := $tableNameLit
            columns := [$[$colStxs],*]
            primaryKey := [$[$pkStxs],*]
            writeGuards := [$[$wgStxs],*]
            uniqueConstraints := [$[$uniqueStxs],*]
            indexes := [$[$idxStxs],*]
            foreignKeys := [$[$fkStxs],*] }
        defaultResolver := $defaultResolverStx
      instance : AppFrame.Sql.WriteGuards $declId [$[$wgStxs],*] where
    )
  else
    `(
      public instance : AppFrame.Sql.Table $declId where
        schema :=
          { name := $tableNameLit
            columns := [$[$colStxs],*]
            primaryKey := [$[$pkStxs],*]
            writeGuards := [$[$wgStxs],*]
            uniqueConstraints := [$[$uniqueStxs],*]
            indexes := [$[$idxStxs],*]
            foreignKeys := [$[$fkStxs],*] }
        defaultResolver := $defaultResolverStx
      public instance : AppFrame.Sql.WriteGuards $declId [$[$wgStxs],*] where
    )
  Lean.Elab.Command.elabCommand cmd
  Lean.modifyEnv fun env => AppFrame.Sql.registerDbTableMeta env declName selfMeta
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``Table mkTable

end AppFrame.Sql
