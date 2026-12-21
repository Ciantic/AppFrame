module

public meta import Lean
public import AppFrame.Sql
public import AppFrame.Repository.Keys
public import AppFrame.Repository.Deleteable.Core
public import AppFrame.Schema.Core
public import AppFrame.Validation
public import AppFrame.Deriving.Basic

namespace AppFrame.Repository.Deleteable

/-- Marker type for `deriving DbDeleteable`. -/
public def DbDeleteable : Unit := ()

meta section

private def unwrapOptionExpr (ty : Lean.Expr) : Lean.Expr × Bool :=
  if ty.isAppOfArity ``Option 1 then
    (ty.appArg!, true)
  else
    (ty, false)

private partial def nameToFlatString : Lean.Name → String
  | .anonymous => ""
  | .num n i => nameToFlatString n ++ "_" ++ toString i
  | .str n s => if n.isAnonymous then s else nameToFlatString n ++ "_" ++ s

private structure DeleteFieldInfo where
  rawName : Lean.Name
  colName : String
  fieldTyStx : Lean.TSyntax `term
  isOption : Bool
  isPk : Bool
  isWriteGuard : Bool
  isVersion : Bool
  deriving Inhabited

private def mkDbDeleteable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then
    throwError "DbDeleteable can only be derived for a `structure` (`{declName}`)"

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams > 0 then
      throwError "DbDeleteable does not support generic structures (`{declName}`)"
  | _ => pure ()

  let hasTable := (AppFrame.Sql.getDbTableMeta env declName).isSome
  if !hasTable then
    throwError "DbDeleteable requires `AppFrame.Sql.Table` instance on `{declName}` (add `deriving DbTable`)"

  let hasKeys ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance?
      (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys #[Lean.mkConst declName])
    pure inst.isSome
  if !hasKeys then
    throwError "DbDeleteable requires an `AppFrame.Repository.Keys` instance on `{declName}` (add `deriving DbKeys`)"

  let fields := Lean.getStructureFields env declName
  let naming : AppFrame.Sql.SchemaNaming := {}
  let isPriv := Lean.isPrivateName declName
  let pkOverride? := AppFrame.Sql.getDbPrimaryKeyFields env declName
  let wgFields := AppFrame.Sql.getDbWriteGuardFields env declName

  let mut hasId := false
  for fieldName in fields do
    if fieldName.toString == "id" then
      hasId := true

  let mut rawFields : Array (Lean.Name × Lean.TSyntax `term × Option String × Bool) := #[]
  for fieldName in fields do
    let projName := declName ++ fieldName
    let some cinfo := env.find? projName
      | throwError "Could not find projection `{projName}`"
    let (fieldTyStx, innerShortName?, isOpt) ←
      Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
          let fieldStx ← Lean.PrettyPrinter.delab body
          let (innerTy, isOpt) := unwrapOptionExpr body
          let innerShort? := innerTy.getAppFn.constName?.map (·.getString!)
          return (fieldStx, innerShort?, isOpt)
    rawFields := rawFields.push (fieldName, fieldTyStx, innerShortName?, isOpt)

  let isPkRaw (fieldName : Lean.Name) : Bool :=
    let rawStr := fieldName.toString
    match pkOverride? with
    | some pkFields => pkFields.contains fieldName
    | none => if hasId then rawStr == "id" else rawStr.endsWith "Id" && rawStr.length > 2

  -- Match `DbKeys` version selection: prefer field literally named `version` with `Version` type,
  -- otherwise first `Version`-typed field; excluded if it is part of the primary key.
  let versionCandidate? : Option Lean.Name :=
    let byName := rawFields.find? (fun (fn, _, short?, _) => fn.toString == "version" && short? == some "Version")
    let chosen := match byName with
      | some f => some f.1
      | none => (rawFields.find? (fun (_, _, short?, _) => short? == some "Version")).map (·.1)
    match chosen with
    | some vn => if isPkRaw vn then none else some vn
    | none => none

  let mut fieldInfos : Array DeleteFieldInfo := #[]

  for (fieldName, fieldTyStx, _, isOpt) in rawFields do
    let rawStr := fieldName.toString
    let colName := AppFrame.Sql.SchemaNaming.formatColumnName naming rawStr
    let isPk := isPkRaw fieldName
    let isWriteGuard := wgFields.contains fieldName
    let isVersion := versionCandidate? == some fieldName
    fieldInfos := fieldInfos.push {
      rawName := fieldName
      colName
      fieldTyStx
      isOption := isOpt
      isPk
      isWriteGuard
      isVersion
    }

  let pkFields := fieldInfos.filter (·.isPk)
  if pkFields.isEmpty then
    throwError "DbDeleteable: `{declName}` must have at least one primary key column"

  let allWgFields := fieldInfos.filter (·.isWriteGuard)
  let separateWgFields := fieldInfos.filter (fun f => f.isWriteGuard && !f.isPk)
  let versionField? := fieldInfos.find? (·.isVersion)

  if versionField?.isSome then
    let hasVersioned ← Lean.Elab.Command.liftTermElabM do
      let inst ← Lean.Meta.synthInstance?
        (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys.Versioned #[Lean.mkConst declName])
      pure inst.isSome
    if !hasVersioned then
      throwError "DbDeleteable requires `AppFrame.Repository.Keys.Versioned` instance on `{declName}` (add `deriving DbKeys`)"

  let declId := Lean.mkIdent declName
  let currNs ← Lean.getCurrNamespace
  let userDeclName := Lean.privateToUserName declName
  let entityNameStr := match userDeclName with
    | .str _ s => s
    | other => other.toString
  let entityNameLit := Lean.Syntax.mkStrLit entityNameStr
  let relDeclName :=
    if currNs.isPrefixOf userDeclName then
      userDeclName.replacePrefix currNs .anonymous
    else
      userDeclName

  let keyAbbrevId := Lean.mkIdent (relDeclName ++ `PK)
  let deleteAbbrevId := Lean.mkIdent (relDeclName ++ `Delete)
  let toDeleteId := Lean.mkIdent (relDeclName ++ `toDelete)

  if separateWgFields.isEmpty then
    let targetKeyAbbrevId :=
      if versionField?.isSome then Lean.mkIdent (relDeclName ++ `PKV) else keyAbbrevId
    let deleteAbbrevCmd ← if isPriv then
      `(private abbrev $deleteAbbrevId := $targetKeyAbbrevId)
    else
      `(public abbrev $deleteAbbrevId := $targetKeyAbbrevId)
    Lean.Elab.Command.elabCommand deleteAbbrevCmd
  else
    let flatName := nameToFlatString relDeclName
    let deleteStructName := Lean.Name.mkSimple (flatName ++ "Delete")
    let deleteStructId := Lean.mkIdent deleteStructName
    let mut binders : Array (Lean.TSyntax ``Lean.Parser.Command.structExplicitBinder) := #[]
    let mut schemaFields : Array (Lean.TSyntax `term) := #[]
    for pk in pkFields do
      let fId := Lean.mkIdent pk.rawName
      let fTy := pk.fieldTyStx
      let colLit := Lean.Syntax.mkStrLit pk.colName
      if pk.isOption then
        binders := binders.push (← `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy := none)))
        schemaFields := schemaFields.push
          (← `(($colLit, AppFrame.Repository.Keys.nullableKeySchema (α := $fTy), true)))
      else
        binders := binders.push (← `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy)))
        schemaFields := schemaFields.push
          (← `(($colLit, AppFrame.Schema.Schema.schema $fTy, false)))
    for wg in separateWgFields do
      let fId := Lean.mkIdent wg.rawName
      let fTy := wg.fieldTyStx
      let optTy ← if wg.isOption then pure fTy else `(Option $fTy)
      let colLit := Lean.Syntax.mkStrLit wg.colName
      binders := binders.push (← `(Lean.Parser.Command.structExplicitBinder| ($fId : $optTy := none)))
      schemaFields := schemaFields.push
        (← `(($colLit, AppFrame.Repository.Keys.nullableKeySchema (α := $optTy), true)))
    if let some vf := versionField? then
      let fId := Lean.mkIdent vf.rawName
      let fTy := vf.fieldTyStx
      let colLit := Lean.Syntax.mkStrLit vf.colName
      binders := binders.push (← `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy)))
      schemaFields := schemaFields.push
        (← `(($colLit, AppFrame.Schema.Schema.schema $fTy, false)))
    let schemaNameLit := Lean.Syntax.mkStrLit (entityNameStr ++ "Delete")
    let structCmd ← if isPriv then
      `(
        private structure $deleteStructId where
          $binders:structExplicitBinder*
          deriving Repr, BEq, Lean.ToJson, Lean.FromJson
        deriving instance AppFrame.Validation.ValidateFields for $deleteStructId
        private instance : AppFrame.Schema.Schema $deleteStructId where
          schema := AppFrame.Schema.SchemaExpr.named $schemaNameLit
            (AppFrame.Schema.SchemaExpr.object #[$schemaFields,*] none)
        private abbrev $deleteAbbrevId := $deleteStructId
      )
    else
      `(
        public structure $deleteStructId where
          $binders:structExplicitBinder*
          deriving Repr, BEq, Lean.ToJson, Lean.FromJson
        deriving instance AppFrame.Validation.ValidateFields for $deleteStructId
        public instance : AppFrame.Schema.Schema $deleteStructId where
          schema := AppFrame.Schema.SchemaExpr.named $schemaNameLit
            (AppFrame.Schema.SchemaExpr.object #[$schemaFields,*] none)
        public abbrev $deleteAbbrevId := $deleteStructId
      )
    Lean.Elab.Command.elabCommand structCmd
    AppFrame.Deriving.tryDerive ``DecidableEq deleteStructId
    AppFrame.Deriving.tryDerive ``Hashable deleteStructId

  let mId := Lean.mkIdent `m
  let mut toDeleteArgs : Array (Lean.TSyntax `term) := #[]
  for f in pkFields do
    let fId := Lean.mkIdent f.rawName
    toDeleteArgs := toDeleteArgs.push (← `($mId.$fId))
  for f in separateWgFields do
    let fId := Lean.mkIdent f.rawName
    if f.isOption then
      toDeleteArgs := toDeleteArgs.push (← `($mId.$fId))
    else
      toDeleteArgs := toDeleteArgs.push (← `(some $mId.$fId))
  if let some vf := versionField? then
    let fId := Lean.mkIdent vf.rawName
    toDeleteArgs := toDeleteArgs.push (← `($mId.$fId))
  let toDeleteCmd ← if isPriv then
    `(
      private def $toDeleteId ($mId : $declId) : $deleteAbbrevId :=
        (⟨$[$toDeleteArgs],*⟩ : $deleteAbbrevId)
    )
  else
    `(
      public def $toDeleteId ($mId : $declId) : $deleteAbbrevId :=
        (⟨$[$toDeleteArgs],*⟩ : $deleteAbbrevId)
    )
  Lean.Elab.Command.elabCommand toDeleteCmd

  let mut extractKeyArgs : Array (Lean.TSyntax `term) := #[]
  for pk in pkFields do
    let pkId := Lean.mkIdent pk.rawName
    extractKeyArgs := extractKeyArgs.push (← `(x.$pkId))
  let extractKeyExpr ← `(fun (x : $deleteAbbrevId) => (⟨$[$extractKeyArgs],*⟩ : $keyAbbrevId))

  let extractWriteGuardExpr ←
    if allWgFields.isEmpty then
      `(fun (_ : $deleteAbbrevId) (_ : String) => (none : Option Lean.Json))
    else
      let mut alts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
      for wf in allWgFields do
        let wfId := Lean.mkIdent wf.rawName
        let colLit := Lean.Syntax.mkStrLit wf.colName
        let rhs ←
          if !wf.isPk || wf.isOption then
            `((x.$wfId).map Lean.toJson)
          else
            `(some (Lean.toJson x.$wfId))
        alts := alts.push (← `(Lean.Parser.Term.matchAltExpr| | $colLit => $rhs))
      alts := alts.push (← `(Lean.Parser.Term.matchAltExpr| | _ => (none : Option Lean.Json)))
      `(fun (x : $deleteAbbrevId) (col : String) => match col with $alts:matchAlt*)

  let bIdent := Lean.mkIdent `b
  let mut uniqueTyKeys : Array String := #[]
  let mut sqlColBinders : Array (Lean.TSyntax ``Lean.Parser.Term.instBinder) := #[]
  for f in fieldInfos do
    let colTyStx : Lean.TSyntax `term := match f.fieldTyStx with
      | `(Option $inner) => inner
      | stx => stx
    let key := toString colTyStx.raw
    if !uniqueTyKeys.contains key then
      uniqueTyKeys := uniqueTyKeys.push key
      sqlColBinders := sqlColBinders.push (← `(Lean.Parser.Term.instBinder| [AppFrame.Sql.SqlColumn $bIdent $colTyStx]))

  let mut pkColSpecs : Array (Lean.TSyntax `term) := #[]
  let mut pkEncodes : Array (Lean.TSyntax `term) := #[]
  for pk in pkFields do
    let pkId := Lean.mkIdent pk.rawName
    let colLit := Lean.Syntax.mkStrLit pk.colName
    let fTy := pk.fieldTyStx
    pkColSpecs := pkColSpecs.push (← `(($colLit, AppFrame.Sql.SqlColumn.storage (b := $bIdent) (α := $fTy))))
    pkEncodes := pkEncodes.push (← `(← AppFrame.Sql.SqlColumn.encode (b := $bIdent) x.$pkId))

  let mut wgColSpecs : Array (Lean.TSyntax `term) := #[]
  let mut wgEncodes : Array (Lean.TSyntax `term) := #[]
  for wg in separateWgFields do
    let wgId := Lean.mkIdent wg.rawName
    let fTy := wg.fieldTyStx
    let colLit := Lean.Syntax.mkStrLit wg.colName
    wgColSpecs := wgColSpecs.push (← `(($colLit, AppFrame.Sql.SqlColumn.storage (b := $bIdent) (α := $fTy))))
    wgEncodes := wgEncodes.push (← `(← (x.$wgId).mapM (AppFrame.Sql.SqlColumn.encode (b := $bIdent))))

  let versionColExpr ← match versionField? with
    | some vf =>
      let vLit := Lean.Syntax.mkStrLit vf.colName
      `(some $vLit)
    | none => `((none : Option String))

  let encodeVersionExpr ← match versionField? with
    | some vf =>
      let vId := Lean.mkIdent vf.rawName
      `(fun (x : $deleteAbbrevId) => some <$> AppFrame.Sql.SqlColumn.encode (b := $bIdent) x.$vId)
    | none => `(fun (_ : $deleteAbbrevId) => (Except.ok none : Except String (Option AppFrame.Sql.SqlValue)))

  let rowId := Lean.mkIdent `row
  let mut rowInitArgs : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    rowInitArgs := rowInitArgs.push (Lean.mkIdent f.rawName)
  let mut rowBody : Lean.TSyntax `term ← `(Except.ok (⟨$[$rowInitArgs],*⟩ : $declId))
  for f in fieldInfos.reverse do
    let fId := Lean.mkIdent f.rawName
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    rowBody ← `(Except.bind (AppFrame.Sql.SqlRow.get $bIdent $rowId $colLit : Except String $fTy) fun $fId => $rowBody)

  let instCmd ← if isPriv then
    `(
      @[expose] private instance {$bIdent : AppFrame.Sql.Backend}
          [AppFrame.Sql.Table $bIdent $declId] [AppFrame.Repository.KeysSql $bIdent $declId]
          $sqlColBinders:instBinder* :
          AppFrame.Repository.Deleteable.Deleteable $bIdent $declId where
        entityName := $entityNameLit
        table := AppFrame.Sql.Table.schema $bIdent $declId
        pkColumns := [$[$pkColSpecs],*]
        writeGuardColumns := [$[$wgColSpecs],*]
        versionColumn := $versionColExpr
        Delete := $deleteAbbrevId
        Key := $keyAbbrevId
        deleteFromJson := (inferInstance : Lean.FromJson $deleteAbbrevId)
        deleteToJson := (inferInstance : Lean.ToJson $deleteAbbrevId)
        deleteValidatable := (inferInstance : AppFrame.Validation.Validatable $deleteAbbrevId)
        deleteSchema := (inferInstance : AppFrame.Schema.Schema $deleteAbbrevId)
        keyToJson := AppFrame.Repository.Keys.pkToJson (M := $declId)
        keyFromJson := AppFrame.Repository.Keys.pkFromJson (M := $declId)
        keySchema := AppFrame.Repository.Keys.pkSchema (M := $declId)
        keyBeq := AppFrame.Repository.Keys.pkBeq (M := $declId)
        keyToString k := (Lean.toJson k).compress
        extractKey := $extractKeyExpr
        extractKeyFromRow := AppFrame.Repository.Keys.pkExtract? (M := $declId)
        extractWriteGuardJson? := $extractWriteGuardExpr
        encodePk x := do return #[$[$pkEncodes],*]
        encodeWriteGuards x := do return #[$[$wgEncodes],*]
        encodeVersion? := $encodeVersionExpr
        decodeKey := AppFrame.Repository.KeysSql.pkDecodeRow (b := $bIdent) (M := $declId)
        decodeRow := fun $rowId : AppFrame.Sql.SqlRow => $rowBody
    )
  else
    `(
      @[expose] public instance {$bIdent : AppFrame.Sql.Backend}
          [AppFrame.Sql.Table $bIdent $declId] [AppFrame.Repository.KeysSql $bIdent $declId]
          $sqlColBinders:instBinder* :
          AppFrame.Repository.Deleteable.Deleteable $bIdent $declId where
        entityName := $entityNameLit
        table := AppFrame.Sql.Table.schema $bIdent $declId
        pkColumns := [$[$pkColSpecs],*]
        writeGuardColumns := [$[$wgColSpecs],*]
        versionColumn := $versionColExpr
        Delete := $deleteAbbrevId
        Key := $keyAbbrevId
        deleteFromJson := (inferInstance : Lean.FromJson $deleteAbbrevId)
        deleteToJson := (inferInstance : Lean.ToJson $deleteAbbrevId)
        deleteValidatable := (inferInstance : AppFrame.Validation.Validatable $deleteAbbrevId)
        deleteSchema := (inferInstance : AppFrame.Schema.Schema $deleteAbbrevId)
        keyToJson := AppFrame.Repository.Keys.pkToJson (M := $declId)
        keyFromJson := AppFrame.Repository.Keys.pkFromJson (M := $declId)
        keySchema := AppFrame.Repository.Keys.pkSchema (M := $declId)
        keyBeq := AppFrame.Repository.Keys.pkBeq (M := $declId)
        keyToString k := (Lean.toJson k).compress
        extractKey := $extractKeyExpr
        extractKeyFromRow := AppFrame.Repository.Keys.pkExtract? (M := $declId)
        extractWriteGuardJson? := $extractWriteGuardExpr
        encodePk x := do return #[$[$pkEncodes],*]
        encodeWriteGuards x := do return #[$[$wgEncodes],*]
        encodeVersion? := $encodeVersionExpr
        decodeKey := AppFrame.Repository.KeysSql.pkDecodeRow (b := $bIdent) (M := $declId)
        decodeRow := fun $rowId : AppFrame.Sql.SqlRow => $rowBody
    )
  Lean.Elab.Command.elabCommand instCmd
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``DbDeleteable mkDbDeleteable

end AppFrame.Repository.Deleteable
