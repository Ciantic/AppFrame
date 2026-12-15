module

public meta import Lean
public meta import AppFrame.Relations
public import AppFrame.Postgres
public import AppFrame.Repository.Keys
public import AppFrame.Repository.Present
public import AppFrame.Repository.Mergeable.Core
public import AppFrame.Schema.Core
public import AppFrame.Validation
public import AppFrame.Deriving.Basic
public meta import AppFrame.Validation.Deriving

namespace AppFrame.Repository.Mergeable

/-- Marker type for `deriving DbMergeable`. -/
public def DbMergeable : Unit := ()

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

private inductive MergeFieldKind where
  | required
  | versionOpt
  | dbDefaultOpt
  | nullableDbDefault
  | nullableOpt
  | defaultedRequired (defaultVal : Lean.TSyntax `term)
  deriving Inhabited

private def beqMergeFieldKind : MergeFieldKind → MergeFieldKind → Bool
  | .required, .required => true
  | .versionOpt, .versionOpt => true
  | .dbDefaultOpt, .dbDefaultOpt => true
  | .nullableDbDefault, .nullableDbDefault => true
  | .nullableOpt, .nullableOpt => true
  | .defaultedRequired _, .defaultedRequired _ => true
  | _, _ => false

private instance : BEq MergeFieldKind where
  beq := beqMergeFieldKind

private structure MergeFieldInfo where
  rawName : Lean.Name
  colName : String
  fieldTyStx : Lean.TSyntax `term
  isOption : Bool
  isPk : Bool
  isOwnerTenant : Bool
  isVersion : Bool
  isCreatedAt : Bool
  isUpdatedAt : Bool
  isDeletedAt : Bool
  defaultSql? : Option String
  kind : MergeFieldKind
  deriving Inhabited

private def mkDbMergeable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then
    throwError "DbMergeable can only be derived for a `structure` (`{declName}`)"

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams > 0 then
      throwError "DbMergeable does not support generic structures (`{declName}`)"
  | _ => pure ()

  let hasTable ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``AppFrame.Postgres.Table #[Lean.mkConst declName])
    pure inst.isSome
  if !hasTable then
    throwError "DbMergeable requires `AppFrame.Postgres.Table` instance on `{declName}` (add `deriving DbTable`)"

  let hasKeys ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance?
      (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys #[Lean.mkConst declName])
    pure inst.isSome
  if !hasKeys then
    throwError "DbMergeable requires an `AppFrame.Repository.Keys` instance on `{declName}` (add `deriving DbKeys`)"

  let fields := Lean.getStructureFields env declName
  let naming : AppFrame.Postgres.SchemaNaming := {}
  let isPriv := Lean.isPrivateName declName
  let pkOverride? := AppFrame.Postgres.getDbPrimaryKeyFields env declName

  let mut hasId := false
  for fieldName in fields do
    if fieldName.toString == "id" then
      hasId := true

  let fkRelCols := AppFrame.Relations.getForeignKeyColumns env declName

  let mut rawFields : Array (Lean.Name × Lean.TSyntax `term × Option Lean.Name × Option String × Bool × Bool) := #[]
  for fieldName in fields do
    let projName := declName ++ fieldName
    let some cinfo := env.find? projName
      | throwError "Could not find projection `{projName}`"
    let (fieldTyStx, innerConstName?, innerShortName?, isOpt, isTenantKey) ←
      Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
          let fieldStx ← Lean.PrettyPrinter.delab body
          let (innerTy, isOpt) := unwrapOptionExpr body
          let innerConstName? := innerTy.getAppFn.constName?
          let innerShort? := innerConstName?.map (·.getString!)
          let tenantInst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``AppFrame.Postgres.PgTenantKey #[innerTy])
          return (fieldStx, innerConstName?, innerShort?, isOpt, tenantInst.isSome)
    rawFields := rawFields.push (fieldName, fieldTyStx, innerConstName?, innerShortName?, isOpt, isTenantKey)

  let isPkRaw (fieldName : Lean.Name) : Bool :=
    let rawStr := fieldName.toString
    match pkOverride? with
    | some pkFields => pkFields.contains fieldName
    | none => if hasId then rawStr == "id" else rawStr.endsWith "Id" && rawStr.length > 2

  -- Match `DbKeys` / `DbPatchable` version selection: prefer field literally named `version`
  -- with `Version` type, otherwise first `Version`-typed field; excluded if part of primary key.
  let versionCandidate? : Option Lean.Name :=
    let byName := rawFields.find? (fun (fn, _, _, short?, _, _) => fn.toString == "version" && short? == some "Version")
    let chosen := match byName with
      | some f => some f.1
      | none => (rawFields.find? (fun (_, _, _, short?, _, _) => short? == some "Version")).map (·.1)
    match chosen with
    | some vn => if isPkRaw vn then none else some vn
    | none => none

  let mut fieldInfos : Array MergeFieldInfo := #[]
  let mut tenantCount : Nat := 0

  for (fieldName, fieldTyStx, innerConstName?, innerShortName?, isOpt, isTenantKey) in rawFields do
    let rawStr := fieldName.toString
    let colName := AppFrame.Postgres.SchemaNaming.formatColumnName naming rawStr
    let isId := rawStr == "id"
    let isPk := isPkRaw fieldName
    let isOwnerTenant := isTenantKey && (rawStr == "tenantId" || rawStr == "ownerTenantId")
    if isOwnerTenant then
      tenantCount := tenantCount + 1

    let isVersion := versionCandidate? == some fieldName
    let isCreatedAt := innerShortName? == some "CreatedAt"
    let isUpdatedAt := innerShortName? == some "UpdatedAt"
    let isDeletedAt := innerShortName? == some "DeletedAt"
    let isFk := fkRelCols.contains colName ||
      ((innerConstName?.map AppFrame.Postgres.isIdTypeName).getD false && !isId)
    let defaultSql? :=
      AppFrame.Postgres.resolveDbDefaultSql env declName fieldName innerConstName?
        (isForeignKey := isFk)
    let hasDbDefault := defaultSql?.isSome

    let defaultValStx? : Option (Lean.TSyntax `term) ←
      match Lean.getDefaultFnForField? env declName fieldName with
      | some fnName =>
        match env.find? fnName with
        | some (.defnInfo dinfo) =>
          if !dinfo.type.isForall then
            let stx ← Lean.Elab.Command.liftTermElabM do
              let valWhnf ← Lean.Meta.whnf dinfo.value
              Lean.PrettyPrinter.delab valWhnf
            pure (some stx)
          else
            pure none
        | _ => pure none
      | none => pure none

    let kind : MergeFieldKind :=
      if isPk || isOwnerTenant then
        if isOpt then .nullableOpt else .required
      else if isVersion then
        .versionOpt
      else if isOpt || isDeletedAt then
        if hasDbDefault then .nullableDbDefault else .nullableOpt
      else if hasDbDefault then
        .dbDefaultOpt
      else
        match defaultValStx? with
        | some stx => .defaultedRequired stx
        | none => .required

    fieldInfos := fieldInfos.push {
      rawName := fieldName
      colName
      fieldTyStx
      isOption := isOpt
      isPk
      isOwnerTenant
      isVersion
      isCreatedAt
      isUpdatedAt
      isDeletedAt
      defaultSql?
      kind
    }

  if tenantCount > 1 then
    throwError "DbMergeable: `{declName}` has multiple owner-tenant columns; at most one is supported"

  let pkFields := fieldInfos.filter (·.isPk)
  if pkFields.isEmpty then
    throwError "DbMergeable: `{declName}` must have at least one primary key column"

  let versionField? := fieldInfos.find? (·.isVersion)
  if versionField?.isSome then
    let hasVersioned ← Lean.Elab.Command.liftTermElabM do
      let inst ← Lean.Meta.synthInstance?
        (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys.Versioned #[Lean.mkConst declName])
      pure inst.isSome
    if !hasVersioned then
      throwError "DbMergeable requires `AppFrame.Repository.Keys.Versioned` instance on `{declName}` (add `deriving DbKeys`)"

  let mergeValueFields := fieldInfos.filter (fun f => !f.isPk && !f.isOwnerTenant && !f.isVersion)
  let hasUpdatable := mergeValueFields.any (fun f => !f.isCreatedAt) || versionField?.isSome
  if !hasUpdatable then
    throwError "DbMergeable: `{declName}` must have at least one updatable column"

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

  let mergeStructName := Lean.Name.mkSimple (nameToFlatString relDeclName ++ "Merge")
  let mergeStructId := Lean.mkIdent mergeStructName
  let mergeAbbrevId := Lean.mkIdent (relDeclName ++ `Merge)
  let toMergeId := Lean.mkIdent (relDeclName ++ `toMerge)

  -- 1. Build `M.Merge` structure fields
  let mut mergeStructFields : Array (Lean.TSyntax ``Lean.Parser.Command.structExplicitBinder) := #[]
  for f in fieldInfos do
    let fId := Lean.mkIdent f.rawName
    let fTy := f.fieldTyStx
    let binder ← match f.kind with
      | .required =>
        `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy))
      | .versionOpt =>
        `(Lean.Parser.Command.structExplicitBinder| ($fId : Option $fTy := none))
      | .dbDefaultOpt | .nullableDbDefault =>
        `(Lean.Parser.Command.structExplicitBinder|
          ($fId : AppFrame.Repository.Present $fTy := .absent))
      | .nullableOpt =>
        if f.isDeletedAt then
          `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy := {}))
        else
          `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy := none))
      | .defaultedRequired valStx =>
        `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy := $valStx))
    mergeStructFields := mergeStructFields.push binder

  let mergeStructCmd ← if isPriv then
    `(
      private structure $mergeStructId where
        $mergeStructFields:structExplicitBinder*
        deriving Repr, BEq
      deriving instance AppFrame.Validation.ValidateFields for $mergeStructId
    )
  else
    `(
      public structure $mergeStructId where
        $mergeStructFields:structExplicitBinder*
        deriving Repr, BEq
      deriving instance AppFrame.Validation.ValidateFields for $mergeStructId
    )
  Lean.Elab.Command.elabCommand mergeStructCmd
  let mergeAbbrevCmd ← if isPriv then
    `(private abbrev $mergeAbbrevId := $mergeStructId)
  else
    `(public abbrev $mergeAbbrevId := $mergeStructId)
  Lean.Elab.Command.elabCommand mergeAbbrevCmd
  AppFrame.Deriving.tryDerive ``DecidableEq mergeStructId
  AppFrame.Deriving.tryDerive ``Hashable mergeStructId

  -- 2. Custom `ToJson`, `FromJson`, and `Schema` for `M.Merge`
  let mut toJsonPairsStx ← `( ([] : List (String × Lean.Json)) )
  for f in fieldInfos.reverse do
    let fId := Lean.mkIdent f.rawName
    let colLit := Lean.Syntax.mkStrLit f.colName
    match f.kind with
    | .dbDefaultOpt | .nullableDbDefault =>
      toJsonPairsStx ← `(
        AppFrame.Repository.Present.toJsonEntry $colLit x.$fId ++ $toJsonPairsStx
      )
    | .versionOpt =>
      toJsonPairsStx ← `(
        (match x.$fId with
         | some v => [($colLit, Lean.toJson v)]
         | none => []) ++ $toJsonPairsStx
      )
    | .nullableOpt =>
      if f.isOption then
        toJsonPairsStx ← `(
          (match x.$fId with
           | some v => [($colLit, Lean.toJson v)]
           | none => []) ++ $toJsonPairsStx
        )
      else
        toJsonPairsStx ← `(
          (match x.$fId |>.value with
           | some _ => [($colLit, Lean.toJson x.$fId)]
           | none => []) ++ $toJsonPairsStx
        )
    | .defaultedRequired _ | .required =>
      toJsonPairsStx ← `( ($colLit, Lean.toJson x.$fId) :: $toJsonPairsStx )

  let mut parseExprs : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    let parseExpr ← match f.kind with
      | .required =>
        `((AppFrame.Repository.Mergeable.decodeRequiredField j $colLit : Except String $fTy))
      | .versionOpt =>
        `((AppFrame.Repository.Mergeable.decodeNullableOptField j $colLit (none : Option $fTy) :
            Except String (Option $fTy)))
      | .dbDefaultOpt =>
        `((AppFrame.Repository.Present.decodeDefaultableField j $colLit :
            Except String (AppFrame.Repository.Present $fTy)))
      | .nullableDbDefault =>
        `((AppFrame.Repository.Present.decodeField j $colLit :
            Except String (AppFrame.Repository.Present $fTy)))
      | .nullableOpt =>
        let defExpr ← if f.isDeletedAt then `(({} : $fTy)) else `((none : $fTy))
        `((AppFrame.Repository.Mergeable.decodeNullableOptField j $colLit $defExpr : Except String $fTy))
      | .defaultedRequired valStx =>
        `((AppFrame.Repository.Mergeable.decodeDefaultedField j $colLit ($valStx : $fTy) : Except String $fTy))
    parseExprs := parseExprs.push parseExpr

  let mergeCtorId := Lean.mkIdent (mergeStructName ++ `mk)
  let mut fromJsonBody ← `($mergeCtorId <$> $(parseExprs[0]!))
  for expr in parseExprs[1:] do
    fromJsonBody ← `($fromJsonBody <*> $expr)

  let mut schemaFields : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    let (schemaExprStx, isOptIdent) ← match f.kind with
      | .required =>
        pure (← `(AppFrame.Schema.Schema.schema $fTy), Lean.mkIdent ``false)
      | .versionOpt | .dbDefaultOpt | .nullableDbDefault | .nullableOpt =>
        pure (← `(AppFrame.Repository.Mergeable.nullableMergeSchema (α := $fTy)),
          Lean.mkIdent ``true)
      | .defaultedRequired _ =>
        pure (← `(AppFrame.Schema.Schema.schema $fTy), Lean.mkIdent ``true)
    let entry ← `(($colLit, $schemaExprStx, $isOptIdent))
    schemaFields := schemaFields.push entry

  let mergeSchemaNameLit := Lean.Syntax.mkStrLit (entityNameStr ++ "Merge")

  let mergeInstancesCmd ← if isPriv then
    `(
      private instance : Lean.ToJson $mergeStructId where
        toJson x := Lean.Json.mkObj $toJsonPairsStx

      private instance : Lean.FromJson $mergeStructId where
        fromJson? j := $fromJsonBody

      private instance : AppFrame.Schema.Schema $mergeStructId where
        schema := AppFrame.Schema.SchemaExpr.named $mergeSchemaNameLit
          (AppFrame.Schema.SchemaExpr.object #[$schemaFields,*] none)
    )
  else
    `(
      public instance : Lean.ToJson $mergeStructId where
        toJson x := Lean.Json.mkObj $toJsonPairsStx

      public instance : Lean.FromJson $mergeStructId where
        fromJson? j := $fromJsonBody

      public instance : AppFrame.Schema.Schema $mergeStructId where
        schema := AppFrame.Schema.SchemaExpr.named $mergeSchemaNameLit
          (AppFrame.Schema.SchemaExpr.object #[$schemaFields,*] none)
    )
  Lean.Elab.Command.elabCommand mergeInstancesCmd

  -- 3. `M.toMerge : M → M.Merge` + `Coe M M.Merge`
  let mId := Lean.mkIdent `m
  let mut toMergeArgs : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    let fId := Lean.mkIdent f.rawName
    let valStx ← match f.kind with
      | .versionOpt =>
        `(some $mId.$fId)
      | .dbDefaultOpt | .nullableDbDefault =>
        `(AppFrame.Repository.Present.present $mId.$fId)
      | .required | .nullableOpt | .defaultedRequired _ =>
        `($mId.$fId)
    toMergeArgs := toMergeArgs.push valStx
  let toMergeCmd ← if isPriv then
    `(
      private def $toMergeId ($mId : $declId) : $mergeAbbrevId :=
        $mergeCtorId $toMergeArgs*

      private instance : Coe $declId $mergeStructId where
        coe := $toMergeId
    )
  else
    `(
      public def $toMergeId ($mId : $declId) : $mergeAbbrevId :=
        $mergeCtorId $toMergeArgs*

      public instance : Coe $declId $mergeStructId where
        coe := $toMergeId
    )
  Lean.Elab.Command.elabCommand toMergeCmd

  -- 4. Keys, owner tenant, version, and merge cell encoders
  let keyAbbrevId := Lean.mkIdent (relDeclName ++ `PK)
  let resultAbbrevId :=
    if versionField?.isSome then Lean.mkIdent (relDeclName ++ `PKV) else keyAbbrevId

  let mut extractKeyArgs : Array (Lean.TSyntax `term) := #[]
  for pk in pkFields do
    let pkId := Lean.mkIdent pk.rawName
    extractKeyArgs := extractKeyArgs.push (← `(x.$pkId))
  let extractKeyExpr ← `(fun (x : $mergeStructId) => (⟨$[$extractKeyArgs],*⟩ : $keyAbbrevId))

  let ownerTenantField? := fieldInfos.find? (·.isOwnerTenant)
  let ownerTenantInPk : Bool :=
    match ownerTenantField? with
    | some tf => pkFields.any (fun pk => pk.rawName == tf.rawName)
    | none => false
  let ownerTenantInPkIdent := Lean.mkIdent (if ownerTenantInPk then ``true else ``false)

  let extractTenantExpr ← match ownerTenantField? with
    | some tf =>
      let tfId := Lean.mkIdent tf.rawName
      if tf.isOption then
        `(fun x : $mergeStructId => (x.$tfId).map Lean.toJson)
      else
        `(fun x : $mergeStructId => some (Lean.toJson x.$tfId))
    | none =>
      `(fun _ : $mergeStructId => (none : Option Lean.Json))

  let ownerTenantColExpr ← match ownerTenantField? with
    | some tf =>
      let colLit := Lean.Syntax.mkStrLit tf.colName
      let fTy := tf.fieldTyStx
      `(some ($colLit, AppFrame.Postgres.PgType.pgType $fTy))
    | none =>
      `((none : Option (String × AppFrame.Postgres.PgTypeKind)))

  let encodeOwnerTenantExpr ← match ownerTenantField? with
    | some tf =>
      let tfId := Lean.mkIdent tf.rawName
      `(fun (x : $mergeStructId) => some (AppFrame.Postgres.toSqlValue x.$tfId))
    | none =>
      `(fun (_ : $mergeStructId) => (none : Option AppFrame.Postgres.SqlValue))

  let mut pkColSpecs : Array (Lean.TSyntax `term) := #[]
  let mut pkEncodes : Array (Lean.TSyntax `term) := #[]
  for pk in pkFields do
    let pkId := Lean.mkIdent pk.rawName
    let fTy := pk.fieldTyStx
    let colLit := Lean.Syntax.mkStrLit pk.colName
    pkColSpecs := pkColSpecs.push (← `(($colLit, AppFrame.Postgres.PgType.pgType $fTy)))
    pkEncodes := pkEncodes.push (← `(AppFrame.Postgres.toSqlValue x.$pkId))

  let versionColExpr ← match versionField? with
    | some vf =>
      let vLit := Lean.Syntax.mkStrLit vf.colName
      `(some $vLit)
    | none => `((none : Option String))

  let encodeVersionExpr ← match versionField? with
    | some vf =>
      let vId := Lean.mkIdent vf.rawName
      `(fun (x : $mergeStructId) => x.$vId |>.map AppFrame.Postgres.toSqlValue)
    | none => `(fun (_ : $mergeStructId) => (none : Option AppFrame.Postgres.SqlValue))

  let mut mergeColSpecs : Array (Lean.TSyntax `term) := #[]
  let mut encodeMergeCells : Array (Lean.TSyntax `term) := #[]
  for f in mergeValueFields do
    let fId := Lean.mkIdent f.rawName
    let fTy := f.fieldTyStx
    let colLit := Lean.Syntax.mkStrLit f.colName
    let isCreatedAtIdent := Lean.mkIdent (if f.isCreatedAt then ``true else ``false)
    let isUpdatedAtIdent := Lean.mkIdent (if f.isUpdatedAt then ``true else ``false)
    let hasDefIdent := Lean.mkIdent
      (if f.kind == .dbDefaultOpt || f.kind == .nullableDbDefault then ``true else ``false)
    let defSqlExpr ← match f.defaultSql? with
      | some sql =>
        let sqlLit := Lean.Syntax.mkStrLit sql
        `(some $sqlLit)
      | none =>
        if f.isUpdatedAt then `(some "now()") else `((none : Option String))
    let specStx ← `(
      { name := $colLit
        pgType := AppFrame.Postgres.PgType.pgType $fTy
        nullable := AppFrame.Postgres.PgType.nullable $fTy
        isCreatedAt := $isCreatedAtIdent
        isUpdatedAt := $isUpdatedAtIdent
        hasDefaultSql := $hasDefIdent
        defaultSql := $defSqlExpr }
    )
    mergeColSpecs := mergeColSpecs.push specStx

    let cellStx ← match f.kind with
      | .dbDefaultOpt | .nullableDbDefault =>
        `(AppFrame.Repository.Present.toSqlCell x.$fId)
      | .required | .nullableOpt | .defaultedRequired _ =>
        `(some (AppFrame.Postgres.toSqlValue x.$fId))
      | .versionOpt => unreachable!
    encodeMergeCells := encodeMergeCells.push cellStx

  let rowId := Lean.mkIdent `row
  let mut rowInitArgs : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    rowInitArgs := rowInitArgs.push (Lean.mkIdent f.rawName)
  let mut rowBody : Lean.TSyntax `term ← `(Except.ok (⟨$[$rowInitArgs],*⟩ : $declId))
  for f in fieldInfos.reverse do
    let fId := Lean.mkIdent f.rawName
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    rowBody ← `(Except.bind (AppFrame.Postgres.SqlRow.get $rowId $colLit : Except String $fTy) fun $fId => $rowBody)

  let (resToJsonExpr, resFromJsonExpr, resSchemaExpr, resBeqExpr, extractKeyFromResExpr, decodeResExpr) ←
    if versionField?.isSome then
      pure (
        ← `(AppFrame.Repository.Keys.Versioned.pkvToJson (M := $declId)),
        ← `(AppFrame.Repository.Keys.Versioned.pkvFromJson (M := $declId)),
        ← `(AppFrame.Repository.Keys.Versioned.pkvSchema (M := $declId)),
        ← `(AppFrame.Repository.Keys.Versioned.pkvBeq (M := $declId)),
        ← `(AppFrame.Repository.Keys.Versioned.pkOfPKV (M := $declId)),
        ← `(AppFrame.Repository.Keys.Versioned.pkvDecodeRow (M := $declId))
      )
    else
      pure (
        ← `(AppFrame.Repository.Keys.pkToJson (M := $declId)),
        ← `(AppFrame.Repository.Keys.pkFromJson (M := $declId)),
        ← `(AppFrame.Repository.Keys.pkSchema (M := $declId)),
        ← `(AppFrame.Repository.Keys.pkBeq (M := $declId)),
        ← `(fun (k : $keyAbbrevId) => k),
        ← `(AppFrame.Repository.Keys.pkDecodeRow (M := $declId))
      )

  let instCmd ← if isPriv then
    `(
      @[expose] private instance : AppFrame.Repository.Mergeable.Mergeable $declId where
        entityName := $entityNameLit
        table := AppFrame.Postgres.Table.schema $declId
        pkColumns := [$[$pkColSpecs],*]
        ownerTenantColumn := $ownerTenantColExpr
        ownerTenantInPk := $ownerTenantInPkIdent
        versionColumn := $versionColExpr
        mergeColumns := [$[$mergeColSpecs],*]
        Merge := $mergeAbbrevId
        Key := $keyAbbrevId
        Result := $resultAbbrevId
        mergeFromJson := inferInstance
        mergeToJson := inferInstance
        mergeValidatable := inferInstance
        mergeSchema := inferInstance
        keyToJson := AppFrame.Repository.Keys.pkToJson (M := $declId)
        keyFromJson := AppFrame.Repository.Keys.pkFromJson (M := $declId)
        keySchema := AppFrame.Repository.Keys.pkSchema (M := $declId)
        keyBeq := AppFrame.Repository.Keys.pkBeq (M := $declId)
        keyToString k := (Lean.toJson k).compress
        resultToJson := $resToJsonExpr
        resultFromJson := $resFromJsonExpr
        resultSchema := $resSchemaExpr
        resultBeq := $resBeqExpr
        toMerge := $toMergeId
        extractKey := $extractKeyExpr
        extractKeyFromResult := $extractKeyFromResExpr
        extractKeyFromRow := AppFrame.Repository.Keys.pkExtract? (M := $declId)
        extractOwnerTenantJson? := $extractTenantExpr
        encodePk x := #[$[$pkEncodes],*]
        encodeOwnerTenant? := $encodeOwnerTenantExpr
        encodeVersion? := $encodeVersionExpr
        encodeMergeCells x := #[$[$encodeMergeCells],*]
        decodeResult := $decodeResExpr
        decodeRow := fun $rowId : AppFrame.Postgres.SqlRow => $rowBody
    )
  else
    `(
      @[expose] public instance : AppFrame.Repository.Mergeable.Mergeable $declId where
        entityName := $entityNameLit
        table := AppFrame.Postgres.Table.schema $declId
        pkColumns := [$[$pkColSpecs],*]
        ownerTenantColumn := $ownerTenantColExpr
        ownerTenantInPk := $ownerTenantInPkIdent
        versionColumn := $versionColExpr
        mergeColumns := [$[$mergeColSpecs],*]
        Merge := $mergeAbbrevId
        Key := $keyAbbrevId
        Result := $resultAbbrevId
        mergeFromJson := inferInstance
        mergeToJson := inferInstance
        mergeValidatable := inferInstance
        mergeSchema := inferInstance
        keyToJson := AppFrame.Repository.Keys.pkToJson (M := $declId)
        keyFromJson := AppFrame.Repository.Keys.pkFromJson (M := $declId)
        keySchema := AppFrame.Repository.Keys.pkSchema (M := $declId)
        keyBeq := AppFrame.Repository.Keys.pkBeq (M := $declId)
        keyToString k := (Lean.toJson k).compress
        resultToJson := $resToJsonExpr
        resultFromJson := $resFromJsonExpr
        resultSchema := $resSchemaExpr
        resultBeq := $resBeqExpr
        toMerge := $toMergeId
        extractKey := $extractKeyExpr
        extractKeyFromResult := $extractKeyFromResExpr
        extractKeyFromRow := AppFrame.Repository.Keys.pkExtract? (M := $declId)
        extractOwnerTenantJson? := $extractTenantExpr
        encodePk x := #[$[$pkEncodes],*]
        encodeOwnerTenant? := $encodeOwnerTenantExpr
        encodeVersion? := $encodeVersionExpr
        encodeMergeCells x := #[$[$encodeMergeCells],*]
        decodeResult := $decodeResExpr
        decodeRow := fun $rowId : AppFrame.Postgres.SqlRow => $rowBody
    )
  Lean.Elab.Command.elabCommand instCmd

  let ownershipScopeIdent := Lean.mkIdent
    (if ownerTenantField?.isSome then ``AppFrame.Repository.Mergeable.MergeOwnershipScope.tenant
     else ``AppFrame.Repository.Mergeable.MergeOwnershipScope.global)
  let ownershipCmd ← if isPriv then
    `(@[expose] private instance : AppFrame.Repository.Mergeable.MergeOwnership $declId $ownershipScopeIdent := {})
  else
    `(@[expose] public instance : AppFrame.Repository.Mergeable.MergeOwnership $declId $ownershipScopeIdent := {})
  Lean.Elab.Command.elabCommand ownershipCmd
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``DbMergeable mkDbMergeable

end AppFrame.Repository.Mergeable
