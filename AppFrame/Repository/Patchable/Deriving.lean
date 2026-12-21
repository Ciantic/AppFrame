module

public meta import Lean
public import AppFrame.Sql
public import AppFrame.Repository.Keys
public import AppFrame.Repository.Present
public import AppFrame.Repository.Patchable.Core
public import AppFrame.Schema.Core
public import AppFrame.Validation
public import AppFrame.Deriving.Basic
public meta import AppFrame.Validation.Deriving

namespace AppFrame.Repository.Patchable

/-- Marker type for `deriving DbPatchable`. -/
public def DbPatchable : Unit := ()

meta section

private def unwrapOptionExpr (ty : Lean.Expr) : Lean.Expr × Bool :=
  if ty.isAppOfArity ``Option 1 then
    (ty.appArg!, true)
  else
    (ty, false)

/-- Flatten a dotted name into a single identifier component, so generated declaration
names derived from it are unique within a namespace and do not collide with sibling models. -/
private partial def nameToFlatString : Lean.Name → String
  | .anonymous => ""
  | .num n i => nameToFlatString n ++ "_" ++ toString i
  | .str n s => if n.isAnonymous then s else nameToFlatString n ++ "_" ++ s

private inductive PatchFieldKind where
  | required
  | writeGuardOpt
  | patchableNullable
  | patchableNonNull
  deriving BEq, Inhabited

private structure PatchFieldInfo where
  rawName : Lean.Name
  colName : String
  colIndex : Nat
  fieldTyStx : Lean.TSyntax `term
  isOption : Bool
  isPk : Bool
  isWriteGuard : Bool
  isVersion : Bool
  isUpdatedAt : Bool
  defaultSpec? : Option AppFrame.Sql.DefaultSpec
  isDeletedAt : Bool
  kind : PatchFieldKind
  deriving Inhabited

private def mkDbPatchable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then
    throwError "DbPatchable can only be derived for a `structure` (`{declName}`)"

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams > 0 then
      throwError "DbPatchable does not support generic structures (`{declName}`)"
  | _ => pure ()

  let hasTable := (AppFrame.Sql.getDbTableMeta env declName).isSome
  if !hasTable then
    throwError "DbPatchable requires `AppFrame.Sql.Table` instance on `{declName}` (add `deriving DbTable`)"

  let hasKeys ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance?
      (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys #[Lean.mkConst declName])
    pure inst.isSome
  if !hasKeys then
    throwError "DbPatchable requires an `AppFrame.Repository.Keys` instance on `{declName}` (add `deriving DbKeys`)"

  let fields := Lean.getStructureFields env declName
  let naming : AppFrame.Sql.SchemaNaming := {}
  let isPriv := Lean.isPrivateName declName
  let pkOverride? := AppFrame.Sql.getDbPrimaryKeyFields env declName
  let wgFields := AppFrame.Sql.getDbWriteGuardFields env declName

  let mut hasId := false
  for fieldName in fields do
    if fieldName.toString == "id" then
      hasId := true

  let mut rawFields : Array (Lean.Name × Lean.TSyntax `term × Option Lean.Name × Option String × Bool) := #[]
  for fieldName in fields do
    let projName := declName ++ fieldName
    let some cinfo := env.find? projName
      | throwError "Could not find projection `{projName}`"
    let (fieldTyStx, innerConstName?, innerShortName?, isOpt) ←
      Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
          let fieldStx ← Lean.PrettyPrinter.delab body
          let (innerTy, isOpt) := unwrapOptionExpr body
          let innerConstName? := innerTy.getAppFn.constName?
          let innerShort? := innerConstName?.map (·.getString!)
          return (fieldStx, innerConstName?, innerShort?, isOpt)
    rawFields := rawFields.push (fieldName, fieldTyStx, innerConstName?, innerShortName?, isOpt)

  let isPkRaw (fieldName : Lean.Name) : Bool :=
    let rawStr := fieldName.toString
    match pkOverride? with
    | some pkFields => pkFields.contains fieldName
    | none => if hasId then rawStr == "id" else rawStr.endsWith "Id" && rawStr.length > 2

  -- Match `DbKeys` version selection: prefer field literally named `version` with `Version` type,
  -- otherwise first `Version`-typed field; excluded if it is part of the primary key.
  let versionCandidate? : Option Lean.Name :=
    let byName := rawFields.find? (fun (fn, _, _, short?, _) => fn.toString == "version" && short? == some "Version")
    let chosen := match byName with
      | some f => some f.1
      | none => (rawFields.find? (fun (_, _, _, short?, _) => short? == some "Version")).map (·.1)
    match chosen with
    | some vn => if isPkRaw vn then none else some vn
    | none => none

  let mut fieldInfos : Array PatchFieldInfo := #[]

  for colIdx in [:rawFields.size] do
    let (fieldName, fieldTyStx, innerConstName?, innerShortName?, isOpt) := rawFields[colIdx]!
    let rawStr := fieldName.toString
    let colName := AppFrame.Sql.SchemaNaming.formatColumnName naming rawStr
    let isPk := isPkRaw fieldName
    let isWriteGuard := wgFields.contains fieldName

    let isVersion := versionCandidate? == some fieldName
    let isUpdatedAt := innerShortName? == some "UpdatedAt"
    let defaultSpec? ←
      if isUpdatedAt then
        match AppFrame.Sql.resolveDbDefault env declName fieldName innerConstName?
            (isForeignKey := false) (isWriteGuard := isWriteGuard) with
        | .ok r => pure (r.map (·.spec))
        | .error err => throwError "DbPatchable: {err}"
      else
        pure none
    let isDeletedAt := innerShortName? == some "DeletedAt"
    let isNullable := isOpt || isDeletedAt

    let kind : PatchFieldKind :=
      if isPk || isVersion then
        .required
      else if isWriteGuard then
        .writeGuardOpt
      else if isNullable then
        .patchableNullable
      else
        .patchableNonNull

    fieldInfos := fieldInfos.push {
      rawName := fieldName
      colName
      colIndex := colIdx
      fieldTyStx
      isOption := isOpt
      isPk
      isWriteGuard
      isVersion
      isUpdatedAt
      defaultSpec?
      isDeletedAt
      kind
    }

  let pkFields := fieldInfos.filter (·.isPk)
  if pkFields.isEmpty then
    throwError "DbPatchable: `{declName}` must have at least one primary key column"

  let patchableFields := fieldInfos.filter (fun f => f.kind == .patchableNullable || f.kind == .patchableNonNull)
  if patchableFields.isEmpty then
    throwError "DbPatchable: `{declName}` must have at least one patchable column"

  let versionField? := fieldInfos.find? (·.isVersion)
  if versionField?.isSome then
    let hasVersioned ← Lean.Elab.Command.liftTermElabM do
      let inst ← Lean.Meta.synthInstance?
        (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys.Versioned #[Lean.mkConst declName])
      pure inst.isSome
    if !hasVersioned then
      throwError "DbPatchable requires `AppFrame.Repository.Keys.Versioned` instance on `{declName}` (add `deriving DbKeys`)"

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

  let patchStructName := Lean.Name.mkSimple (nameToFlatString relDeclName ++ "Patch")
  let patchStructId := Lean.mkIdent patchStructName
  let patchAbbrevId := Lean.mkIdent (relDeclName ++ `Patch)
  let emptyPatchId := Lean.mkIdent (relDeclName ++ `emptyPatch)

  -- 1. Build `M.Patch` structure fields
  let mut patchStructFields : Array (Lean.TSyntax ``Lean.Parser.Command.structExplicitBinder) := #[]
  for f in fieldInfos do
    let fId := Lean.mkIdent f.rawName
    let fTy := f.fieldTyStx
    let binder ← match f.kind with
      | .required =>
        if f.isOption then
          `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy := none))
        else
          `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy))
      | .writeGuardOpt =>
        let optTy ← if f.isOption then pure fTy else `(Option $fTy)
        `(Lean.Parser.Command.structExplicitBinder| ($fId : $optTy := none))
      | .patchableNullable | .patchableNonNull =>
        `(Lean.Parser.Command.structExplicitBinder|
          ($fId : AppFrame.Repository.Present $fTy := .absent))
    patchStructFields := patchStructFields.push binder

  let patchStructCmd ← if isPriv then
    `(
      private structure $patchStructId where
        $patchStructFields:structExplicitBinder*
        deriving Repr, BEq
      deriving instance AppFrame.Validation.ValidateFields for $patchStructId
    )
  else
    `(
      public structure $patchStructId where
        $patchStructFields:structExplicitBinder*
        deriving Repr, BEq
      deriving instance AppFrame.Validation.ValidateFields for $patchStructId
    )
  Lean.Elab.Command.elabCommand patchStructCmd
  let patchAbbrevCmd ← if isPriv then
    `(private abbrev $patchAbbrevId := $patchStructId)
  else
    `(public abbrev $patchAbbrevId := $patchStructId)
  Lean.Elab.Command.elabCommand patchAbbrevCmd
  AppFrame.Deriving.tryDerive ``DecidableEq patchStructId
  AppFrame.Deriving.tryDerive ``Hashable patchStructId

  -- 2. Custom `ToJson`, `FromJson`, and `Schema` for `M.Patch`
  let mut toJsonPairsStx ← `( ([] : List (String × Lean.Json)) )
  for f in fieldInfos.reverse do
    let fId := Lean.mkIdent f.rawName
    let colLit := Lean.Syntax.mkStrLit f.colName
    match f.kind with
    | .required =>
      if f.isOption then
        toJsonPairsStx ← `(
          (match x.$fId with
           | some v => [($colLit, Lean.toJson v)]
           | none => []) ++ $toJsonPairsStx
        )
      else
        toJsonPairsStx ← `( ($colLit, Lean.toJson x.$fId) :: $toJsonPairsStx )
    | .writeGuardOpt =>
      toJsonPairsStx ← `(
        (match x.$fId with
         | some v => [($colLit, Lean.toJson v)]
         | none => []) ++ $toJsonPairsStx
      )
    | .patchableNullable | .patchableNonNull =>
      toJsonPairsStx ← `(
        AppFrame.Repository.Present.toJsonEntry $colLit x.$fId ++ $toJsonPairsStx
      )

  let mut parseExprs : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    let parseExpr ← match f.kind with
      | .required =>
        if f.isOption then
          `((AppFrame.Repository.Patchable.decodeNullableOptField j $colLit (none : $fTy) :
              Except String $fTy))
        else
          `((AppFrame.Repository.Patchable.decodeRequiredField j $colLit : Except String $fTy))
      | .writeGuardOpt =>
        let optTy ← if f.isOption then pure fTy else `(Option $fTy)
        `((AppFrame.Repository.Patchable.decodeNullableOptField j $colLit (none : $optTy) :
            Except String $optTy))
      | .patchableNullable | .patchableNonNull =>
        `((AppFrame.Repository.Present.decodeField j $colLit :
            Except String (AppFrame.Repository.Present $fTy)))
    parseExprs := parseExprs.push parseExpr

  let patchCtorId := Lean.mkIdent (patchStructName ++ `mk)
  let mut fromJsonBody ← `($patchCtorId <$> $(parseExprs[0]!))
  for expr in parseExprs[1:] do
    fromJsonBody ← `($fromJsonBody <*> $expr)

  let mut schemaFields : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    let (schemaExprStx, isOptIdent) ← match f.kind with
      | .required =>
        if f.isOption then
          pure (← `(AppFrame.Repository.Patchable.nullablePatchSchema (α := $fTy)), Lean.mkIdent ``true)
        else
          pure (← `(AppFrame.Schema.Schema.schema $fTy), Lean.mkIdent ``false)
      | .writeGuardOpt =>
        let optTy ← if f.isOption then pure fTy else `(Option $fTy)
        pure (← `(AppFrame.Repository.Patchable.nullablePatchSchema (α := $optTy)), Lean.mkIdent ``true)
      | .patchableNonNull =>
        pure (← `(AppFrame.Schema.Schema.schema $fTy), Lean.mkIdent ``true)
      | .patchableNullable =>
        pure (← `(AppFrame.Repository.Patchable.nullablePatchSchema (α := $fTy)), Lean.mkIdent ``true)
    let entry ← `(($colLit, $schemaExprStx, $isOptIdent))
    schemaFields := schemaFields.push entry

  let patchSchemaNameLit := Lean.Syntax.mkStrLit (entityNameStr ++ "Patch")

  let patchInstancesCmd ← if isPriv then
    `(
      private instance : Lean.ToJson $patchStructId where
        toJson x := Lean.Json.mkObj $toJsonPairsStx

      private instance : Lean.FromJson $patchStructId where
        fromJson? j := $fromJsonBody

      private instance : AppFrame.Schema.Schema $patchStructId where
        schema := AppFrame.Schema.SchemaExpr.named $patchSchemaNameLit
          (AppFrame.Schema.SchemaExpr.object #[$schemaFields,*] none)
    )
  else
    `(
      public instance : Lean.ToJson $patchStructId where
        toJson x := Lean.Json.mkObj $toJsonPairsStx

      public instance : Lean.FromJson $patchStructId where
        fromJson? j := $fromJsonBody

      public instance : AppFrame.Schema.Schema $patchStructId where
        schema := AppFrame.Schema.SchemaExpr.named $patchSchemaNameLit
          (AppFrame.Schema.SchemaExpr.object #[$schemaFields,*] none)
    )
  Lean.Elab.Command.elabCommand patchInstancesCmd

  -- 3. `M.emptyPatch : M → M.Patch`
  let mId := Lean.mkIdent `m
  let mut emptyPatchArgs : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    let fId := Lean.mkIdent f.rawName
    let valStx ← match f.kind with
      | .required => `($mId.$fId)
      | .writeGuardOpt =>
        if f.isOption then `($mId.$fId) else `(some $mId.$fId)
      | .patchableNullable | .patchableNonNull => `(AppFrame.Repository.Present.absent)
    emptyPatchArgs := emptyPatchArgs.push valStx
  let emptyPatchCmd ← if isPriv then
    `(
      private def $emptyPatchId ($mId : $declId) : $patchAbbrevId :=
        $patchCtorId $emptyPatchArgs*
    )
  else
    `(
      public def $emptyPatchId ($mId : $declId) : $patchAbbrevId :=
        $patchCtorId $emptyPatchArgs*
    )
  Lean.Elab.Command.elabCommand emptyPatchCmd

  -- 4. Keys, identity, version, and patch cell encoders
  let keyAbbrevId := Lean.mkIdent (relDeclName ++ `PK)
  let resultAbbrevId :=
    if versionField?.isSome then Lean.mkIdent (relDeclName ++ `PKV) else keyAbbrevId

  let mut extractKeyArgs : Array (Lean.TSyntax `term) := #[]
  for pk in pkFields do
    let pkId := Lean.mkIdent pk.rawName
    extractKeyArgs := extractKeyArgs.push (← `(x.$pkId))
  let extractKeyExpr ← `(fun (x : $patchStructId) => (⟨$[$extractKeyArgs],*⟩ : $keyAbbrevId))

  let allWgFields := fieldInfos.filter (·.isWriteGuard)
  let separateWgFields := fieldInfos.filter (fun f => f.isWriteGuard && !f.isPk)

  let extractWriteGuardExpr ←
    if allWgFields.isEmpty then
      `(fun (_ : $patchStructId) (_ : String) => (none : Option Lean.Json))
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
      `(fun (x : $patchStructId) (col : String) => match col with $alts:matchAlt*)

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
      `(fun (x : $patchStructId) => some <$> AppFrame.Sql.SqlColumn.encode (b := $bIdent) x.$vId)
    | none => `(fun (_ : $patchStructId) => (Except.ok none : Except String (Option AppFrame.Sql.SqlValue)))

  let mut patchColSpecs : Array (Lean.TSyntax `term) := #[]
  let mut encodePatchCells : Array (Lean.TSyntax `term) := #[]
  for f in patchableFields do
    let fId := Lean.mkIdent f.rawName
    let fTy := f.fieldTyStx
    let colLit := Lean.Syntax.mkStrLit f.colName
    let colIdxLit := Lean.Syntax.mkNumLit (toString f.colIndex)
    let isUpdatedAtIdent := Lean.mkIdent (if f.isUpdatedAt then ``true else ``false)
    let defaultSpecStx ← AppFrame.Sql.optDefaultSpecToStx f.defaultSpec?
    let specStx ← `(
      { name := $colLit
        storage := AppFrame.Sql.SqlColumn.storage (b := $bIdent) (α := $fTy)
        colIndex := $colIdxLit
        nullable := AppFrame.Sql.SqlColumn.nullable (b := $bIdent) (α := $fTy)
        isUpdatedAt := $isUpdatedAtIdent
        defaultSpec := $defaultSpecStx }
    )
    patchColSpecs := patchColSpecs.push specStx
    encodePatchCells := encodePatchCells.push (← `(← AppFrame.Repository.Present.toSqlCell $bIdent x.$fId))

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

  let (keysSqlBinder, resToJsonExpr, resFromJsonExpr, resSchemaExpr, resBeqExpr, extractKeyFromResExpr, decodeResExpr) ←
    if versionField?.isSome then
      pure (
        ← `(Lean.Parser.Term.instBinder| [AppFrame.Repository.KeysSql.Versioned $bIdent $declId]),
        ← `(AppFrame.Repository.Keys.Versioned.pkvToJson (M := $declId)),
        ← `(AppFrame.Repository.Keys.Versioned.pkvFromJson (M := $declId)),
        ← `(AppFrame.Repository.Keys.Versioned.pkvSchema (M := $declId)),
        ← `(AppFrame.Repository.Keys.Versioned.pkvBeq (M := $declId)),
        ← `(AppFrame.Repository.Keys.Versioned.pkOfPKV (M := $declId)),
        ← `(AppFrame.Repository.KeysSql.Versioned.pkvDecodeRow (b := $bIdent) (M := $declId))
      )
    else
      pure (
        ← `(Lean.Parser.Term.instBinder| [AppFrame.Repository.KeysSql $bIdent $declId]),
        ← `(AppFrame.Repository.Keys.pkToJson (M := $declId)),
        ← `(AppFrame.Repository.Keys.pkFromJson (M := $declId)),
        ← `(AppFrame.Repository.Keys.pkSchema (M := $declId)),
        ← `(AppFrame.Repository.Keys.pkBeq (M := $declId)),
        ← `(fun (k : $keyAbbrevId) => k),
        ← `(AppFrame.Repository.KeysSql.pkDecodeRow (b := $bIdent) (M := $declId))
      )

  let instCmd ← if isPriv then
    `(
      @[expose] private instance {$bIdent : AppFrame.Sql.Backend}
          [AppFrame.Sql.Table $bIdent $declId] $keysSqlBinder:instBinder
          $sqlColBinders:instBinder* :
          AppFrame.Repository.Patchable.Patchable $bIdent $declId where
        entityName := $entityNameLit
        table := AppFrame.Sql.Table.schema $bIdent $declId
        defaultResolver := AppFrame.Sql.Table.defaultResolver $bIdent $declId
        pkColumns := [$[$pkColSpecs],*]
        writeGuardColumns := [$[$wgColSpecs],*]
        versionColumn := $versionColExpr
        patchColumns := [$[$patchColSpecs],*]
        Patch := $patchAbbrevId
        Key := $keyAbbrevId
        Result := $resultAbbrevId
        patchFromJson := inferInstance
        patchToJson := inferInstance
        patchValidatable := inferInstance
        patchSchema := inferInstance
        keyToJson := AppFrame.Repository.Keys.pkToJson (M := $declId)
        keyFromJson := AppFrame.Repository.Keys.pkFromJson (M := $declId)
        keySchema := AppFrame.Repository.Keys.pkSchema (M := $declId)
        keyBeq := AppFrame.Repository.Keys.pkBeq (M := $declId)
        keyToString k := (Lean.toJson k).compress
        resultToJson := $resToJsonExpr
        resultFromJson := $resFromJsonExpr
        resultSchema := $resSchemaExpr
        resultBeq := $resBeqExpr
        extractKey := $extractKeyExpr
        extractKeyFromResult := $extractKeyFromResExpr
        extractKeyFromRow := AppFrame.Repository.Keys.pkExtract? (M := $declId)
        extractWriteGuardJson? := $extractWriteGuardExpr
        encodePk x := do return #[$[$pkEncodes],*]
        encodeWriteGuards x := do return #[$[$wgEncodes],*]
        encodeVersion? := $encodeVersionExpr
        encodePatchCells x := do return #[$[$encodePatchCells],*]
        decodeResult := $decodeResExpr
        decodeRow := fun $rowId : AppFrame.Sql.SqlRow => $rowBody
    )
  else
    `(
      @[expose] public instance {$bIdent : AppFrame.Sql.Backend}
          [AppFrame.Sql.Table $bIdent $declId] $keysSqlBinder:instBinder
          $sqlColBinders:instBinder* :
          AppFrame.Repository.Patchable.Patchable $bIdent $declId where
        entityName := $entityNameLit
        table := AppFrame.Sql.Table.schema $bIdent $declId
        defaultResolver := AppFrame.Sql.Table.defaultResolver $bIdent $declId
        pkColumns := [$[$pkColSpecs],*]
        writeGuardColumns := [$[$wgColSpecs],*]
        versionColumn := $versionColExpr
        patchColumns := [$[$patchColSpecs],*]
        Patch := $patchAbbrevId
        Key := $keyAbbrevId
        Result := $resultAbbrevId
        patchFromJson := inferInstance
        patchToJson := inferInstance
        patchValidatable := inferInstance
        patchSchema := inferInstance
        keyToJson := AppFrame.Repository.Keys.pkToJson (M := $declId)
        keyFromJson := AppFrame.Repository.Keys.pkFromJson (M := $declId)
        keySchema := AppFrame.Repository.Keys.pkSchema (M := $declId)
        keyBeq := AppFrame.Repository.Keys.pkBeq (M := $declId)
        keyToString k := (Lean.toJson k).compress
        resultToJson := $resToJsonExpr
        resultFromJson := $resFromJsonExpr
        resultSchema := $resSchemaExpr
        resultBeq := $resBeqExpr
        extractKey := $extractKeyExpr
        extractKeyFromResult := $extractKeyFromResExpr
        extractKeyFromRow := AppFrame.Repository.Keys.pkExtract? (M := $declId)
        extractWriteGuardJson? := $extractWriteGuardExpr
        encodePk x := do return #[$[$pkEncodes],*]
        encodeWriteGuards x := do return #[$[$wgEncodes],*]
        encodeVersion? := $encodeVersionExpr
        encodePatchCells x := do return #[$[$encodePatchCells],*]
        decodeResult := $decodeResExpr
        decodeRow := fun $rowId : AppFrame.Sql.SqlRow => $rowBody
    )
  Lean.Elab.Command.elabCommand instCmd
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``DbPatchable mkDbPatchable

end AppFrame.Repository.Patchable
