module

public meta import Lean
public import AppFrame.Postgres
public import AppFrame.Repository.Keys
public import AppFrame.Repository.Present
public import AppFrame.Repository.Insertable.Core
public import AppFrame.Schema.Core
public import AppFrame.Validation
public import AppFrame.Deriving.Basic
public meta import AppFrame.Validation.Deriving

namespace AppFrame.Repository.Insertable

/-- Marker type for `deriving DbInsertable`. -/
public def DbInsertable : Unit := ()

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

private partial def parsePgTypeKindExpr? (e : Lean.Expr) : Option AppFrame.Postgres.PgTypeKind :=
  match e.getAppFn.constName? with
  | some ``AppFrame.Postgres.PgTypeKind.int2 => some .int2
  | some ``AppFrame.Postgres.PgTypeKind.int4 => some .int4
  | some ``AppFrame.Postgres.PgTypeKind.int8 => some .int8
  | some ``AppFrame.Postgres.PgTypeKind.float4 => some .float4
  | some ``AppFrame.Postgres.PgTypeKind.float8 => some .float8
  | some ``AppFrame.Postgres.PgTypeKind.money => some .money
  | some ``AppFrame.Postgres.PgTypeKind.numeric => some (.numeric none none)
  | some ``AppFrame.Postgres.PgTypeKind.text => some .text
  | some ``AppFrame.Postgres.PgTypeKind.bytea => some .bytea
  | some ``AppFrame.Postgres.PgTypeKind.timestamp => some .timestamp
  | some ``AppFrame.Postgres.PgTypeKind.timestamptz => some .timestamptz
  | some ``AppFrame.Postgres.PgTypeKind.date => some .date
  | some ``AppFrame.Postgres.PgTypeKind.time => some .time
  | some ``AppFrame.Postgres.PgTypeKind.timetz => some .timetz
  | some ``AppFrame.Postgres.PgTypeKind.interval => some .interval
  | some ``AppFrame.Postgres.PgTypeKind.boolean => some .boolean
  | some ``AppFrame.Postgres.PgTypeKind.uuid => some .uuid
  | some ``AppFrame.Postgres.PgTypeKind.jsonb => some .jsonb
  | some ``AppFrame.Postgres.PgTypeKind.json => some .json
  | some ``AppFrame.Postgres.PgTypeKind.array =>
    if e.getAppNumArgs == 1 then
      (parsePgTypeKindExpr? e.appArg!).map .array
    else
      none
  | _ => none

private def isUuidType (env : Lean.Environment) (ty : Lean.Expr) (fuel : Nat := 8) :
    Lean.Meta.MetaM Bool := do
  match fuel with
  | 0 => return false
  | fuel' + 1 =>
    let ty ← Lean.Meta.whnf ty
    if ty.getAppFn.constName?.map (·.getString!) == some "Uuid" then
      return true
    if let some constName := ty.getAppFn.constName? then
      if Lean.isStructure env constName then
        let fields := Lean.getStructureFields env constName
        if fields.size == 1 then
          if let some cinfo := env.find? (constName ++ fields[0]!) then
            return ← Lean.Meta.forallTelescopeReducing cinfo.type fun _ body =>
              isUuidType env body fuel'
    let pgTypeExpr ← Lean.Meta.mkAppM ``AppFrame.Postgres.PgType.pgType #[ty]
    let pgTypeVal ← Lean.withoutExporting <| Lean.Meta.withTransparency .all <| Lean.Meta.reduce pgTypeExpr
    return parsePgTypeKindExpr? pgTypeVal == some .uuid

private inductive InsertFieldKind where
  | excluded
  | dbDefaultOpt
  | nullableDbDefault
  | nullableOpt
  | defaultedRequired (defaultVal : Lean.TSyntax `term)
  | required
  deriving Inhabited

private def beqInsertFieldKind : InsertFieldKind → InsertFieldKind → Bool
  | .excluded, .excluded => true
  | .dbDefaultOpt, .dbDefaultOpt => true
  | .nullableDbDefault, .nullableDbDefault => true
  | .nullableOpt, .nullableOpt => true
  | .defaultedRequired _, .defaultedRequired _ => true
  | .required, .required => true
  | _, _ => false

private instance : BEq InsertFieldKind where
  beq := beqInsertFieldKind

private structure InsertFieldInfo where
  rawName : Lean.Name
  colName : String
  fieldTyStx : Lean.TSyntax `term
  isOption : Bool
  isPk : Bool
  isOwnerTenant : Bool
  isDeletedAt : Bool
  kind : InsertFieldKind
  deriving Inhabited

private def mkDbInsertable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then
    throwError "DbInsertable can only be derived for a `structure` (`{declName}`)"

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams > 0 then
      throwError "DbInsertable does not support generic structures (`{declName}`)"
  | _ => pure ()

  let hasTable ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``AppFrame.Postgres.Table #[Lean.mkConst declName])
    pure inst.isSome
  if !hasTable then
    throwError "DbInsertable requires `AppFrame.Postgres.Table` instance on `{declName}` (add `deriving DbTable`)"

  let fields := Lean.getStructureFields env declName
  let naming : AppFrame.Postgres.SchemaNaming := {}
  let isPriv := Lean.isPrivateName declName
  let pkOverride? := AppFrame.Postgres.getDbPrimaryKeyFields env declName

  let mut hasId := false
  for fieldName in fields do
    if fieldName.toString == "id" then
      hasId := true

  let mut fieldInfos : Array InsertFieldInfo := #[]
  let mut tenantCount : Nat := 0

  for fieldName in fields do
    let projName := declName ++ fieldName
    let some cinfo := env.find? projName
      | throwError "Could not find projection `{projName}`"
    let (fieldTyStx, innerConstName?, innerShortName?, isUuid, isOpt, isTenantKey) ←
      Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
          let fieldStx ← Lean.PrettyPrinter.delab body
          let (innerTy, isOpt) := unwrapOptionExpr body
          let innerConstName? := innerTy.getAppFn.constName?
          let innerShort? := innerConstName?.map (·.getString!)
          let tenantInst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``AppFrame.Postgres.PgTenantKey #[innerTy])
          let isUuid ← isUuidType env innerTy
          return (fieldStx, innerConstName?, innerShort?, isUuid, isOpt, tenantInst.isSome)

    let rawStr := fieldName.toString
    let colName := AppFrame.Postgres.SchemaNaming.formatColumnName naming rawStr
    let isId := rawStr == "id"
    let isPk := match pkOverride? with
      | some pkFields => pkFields.contains fieldName
      | none => if hasId then isId else rawStr.endsWith "Id" && rawStr.length > 2
    let isOwnerTenant := isTenantKey && (rawStr == "tenantId" || rawStr == "ownerTenantId")
    if isOwnerTenant then
      tenantCount := tenantCount + 1
      if isOpt then
        throwError "DbInsertable: owner-tenant column `{declName}.{fieldName}` must be non-nullable"

    let isVersion := innerShortName? == some "Version"
    let isDeletedAt := innerShortName? == some "DeletedAt"
    let isUuidDefaultPk := isId && isUuid
    let hasDbDefault :=
      isUuidDefaultPk ||
      (AppFrame.Postgres.resolveDbDefaultSql env declName fieldName innerConstName?).isSome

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

    let kind : InsertFieldKind :=
      if isVersion then
        .excluded
      else if isOpt || isDeletedAt then
        if hasDbDefault then .nullableDbDefault else .nullableOpt
      else if hasDbDefault then
        .dbDefaultOpt
      else if !isPk && !isOwnerTenant then
        match defaultValStx? with
        | some stx => .defaultedRequired stx
        | none => .required
      else
        .required

    fieldInfos := fieldInfos.push {
      rawName := fieldName
      colName
      fieldTyStx
      isOption := isOpt
      isPk
      isOwnerTenant
      isDeletedAt
      kind
    }

  if tenantCount > 1 then
    throwError "DbInsertable: `{declName}` has multiple owner-tenant columns; at most one is supported"

  let pkFields := fieldInfos.filter (·.isPk)
  if pkFields.isEmpty then
    throwError "DbInsertable: `{declName}` must have at least one primary key column"

  let hasKeys ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance?
      (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys #[Lean.mkConst declName])
    pure inst.isSome
  if !hasKeys then
    throwError "DbInsertable requires an `AppFrame.Repository.Keys` instance on `{declName}` (add `deriving DbKeys`)"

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

  let insertStructName := Lean.Name.mkSimple (nameToFlatString relDeclName ++ "Insert")
  let insertStructId := Lean.mkIdent insertStructName
  let insertAbbrevId := Lean.mkIdent (relDeclName ++ `Insert)
  let toInsertId := Lean.mkIdent (relDeclName ++ `toInsert)

  let activeFields := fieldInfos.filter (·.kind != .excluded)

  -- 1. Build `M.Insert` structure fields
  let mut insertStructFields : Array (Lean.TSyntax ``Lean.Parser.Command.structExplicitBinder) := #[]
  for f in activeFields do
    let fId := Lean.mkIdent f.rawName
    let fTy := f.fieldTyStx
    let binder ← match f.kind with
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
      | .required =>
        `(Lean.Parser.Command.structExplicitBinder| ($fId : $fTy))
      | .excluded => unreachable!
    insertStructFields := insertStructFields.push binder

  let insertStructCmd ← if isPriv then
    `(
      private structure $insertStructId where
        $insertStructFields:structExplicitBinder*
        deriving Repr, BEq
      deriving instance AppFrame.Validation.ValidateFields for $insertStructId
    )
  else
    `(
      public structure $insertStructId where
        $insertStructFields:structExplicitBinder*
        deriving Repr, BEq
      deriving instance AppFrame.Validation.ValidateFields for $insertStructId
    )
  Lean.Elab.Command.elabCommand insertStructCmd
  let insertAbbrevCmd ← if isPriv then
    `(private abbrev $insertAbbrevId := $insertStructId)
  else
    `(public abbrev $insertAbbrevId := $insertStructId)
  Lean.Elab.Command.elabCommand insertAbbrevCmd
  AppFrame.Deriving.tryDerive ``DecidableEq insertStructId
  AppFrame.Deriving.tryDerive ``Hashable insertStructId

  -- 2. Custom `ToJson`, `FromJson`, and `Schema` for `M.Insert`
  let mut toJsonPairsStx ← `( ([] : List (String × Lean.Json)) )
  for f in activeFields.reverse do
    let fId := Lean.mkIdent f.rawName
    let colLit := Lean.Syntax.mkStrLit f.colName
    match f.kind with
    | .dbDefaultOpt | .nullableDbDefault =>
      toJsonPairsStx ← `(
        AppFrame.Repository.Present.toJsonEntry $colLit x.$fId ++ $toJsonPairsStx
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
    | .excluded => pure ()

  let mut parseExprs : Array (Lean.TSyntax `term) := #[]
  for f in activeFields do
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    let parseExpr ← match f.kind with
      | .dbDefaultOpt =>
        `((AppFrame.Repository.Present.decodeDefaultableField j $colLit :
            Except String (AppFrame.Repository.Present $fTy)))
      | .nullableDbDefault =>
        `((AppFrame.Repository.Present.decodeField j $colLit :
            Except String (AppFrame.Repository.Present $fTy)))
      | .nullableOpt =>
        let defExpr ← if f.isDeletedAt then `(({} : $fTy)) else `((none : $fTy))
        `((AppFrame.Repository.Insertable.decodeNullableOptField j $colLit $defExpr : Except String $fTy))
      | .defaultedRequired valStx =>
        `((AppFrame.Repository.Insertable.decodeDefaultedField j $colLit ($valStx : $fTy) : Except String $fTy))
      | .required =>
        `((AppFrame.Repository.Insertable.decodeRequiredField j $colLit : Except String $fTy))
      | .excluded => unreachable!
    parseExprs := parseExprs.push parseExpr

  let insertCtorId := Lean.mkIdent (insertStructName ++ `mk)
  let mut fromJsonBody ← `($insertCtorId <$> $(parseExprs[0]!))
  for expr in parseExprs[1:] do
    fromJsonBody ← `($fromJsonBody <*> $expr)

  let mut schemaFields : Array (Lean.TSyntax `term) := #[]
  for f in activeFields do
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    -- Mirror the JSON decoders: `Present.decodeDefaultableField`/`Present.decodeField` accept
    -- both omission and `null`, while `decodeDefaultedField` rejects `null` and
    -- `decodeRequiredField` rejects both.
    let (schemaExprStx, isOptIdent) ← match f.kind with
      | .dbDefaultOpt | .nullableDbDefault | .nullableOpt =>
        pure (← `(AppFrame.Repository.Insertable.nullableInsertSchema (α := $fTy)),
          Lean.mkIdent ``true)
      | .defaultedRequired _ =>
        pure (← `(AppFrame.Schema.Schema.schema $fTy), Lean.mkIdent ``true)
      | .required => pure (← `(AppFrame.Schema.Schema.schema $fTy), Lean.mkIdent ``false)
      | .excluded => unreachable!
    let entry ← `(($colLit, $schemaExprStx, $isOptIdent))
    schemaFields := schemaFields.push entry

  let insertSchemaNameLit := Lean.Syntax.mkStrLit (entityNameStr ++ "Insert")

  let insertInstancesCmd ← if isPriv then
    `(
      private instance : Lean.ToJson $insertStructId where
        toJson x := Lean.Json.mkObj $toJsonPairsStx

      private instance : Lean.FromJson $insertStructId where
        fromJson? j := $fromJsonBody

      private instance : AppFrame.Schema.Schema $insertStructId where
        schema := AppFrame.Schema.SchemaExpr.named $insertSchemaNameLit
          (AppFrame.Schema.SchemaExpr.object #[$schemaFields,*] none)
    )
  else
    `(
      public instance : Lean.ToJson $insertStructId where
        toJson x := Lean.Json.mkObj $toJsonPairsStx

      public instance : Lean.FromJson $insertStructId where
        fromJson? j := $fromJsonBody

      public instance : AppFrame.Schema.Schema $insertStructId where
        schema := AppFrame.Schema.SchemaExpr.named $insertSchemaNameLit
          (AppFrame.Schema.SchemaExpr.object #[$schemaFields,*] none)
    )
  Lean.Elab.Command.elabCommand insertInstancesCmd

  -- 3. `M.toInsert` + `Coe M M.Insert` (drops `Version`, wraps `Present` fields in `.present`)
  let mId := Lean.mkIdent `m
  let mut toInsertArgs : Array (Lean.TSyntax `term) := #[]
  for f in activeFields do
    let fId := Lean.mkIdent f.rawName
    let valStx ← match f.kind with
      | .dbDefaultOpt | .nullableDbDefault =>
        `(AppFrame.Repository.Present.present $mId.$fId)
      | .nullableOpt | .defaultedRequired _ | .required =>
        `($mId.$fId)
      | .excluded => unreachable!
    toInsertArgs := toInsertArgs.push valStx
  let toInsertCmd ← if isPriv then
    `(
      private def $toInsertId ($mId : $declId) : $insertAbbrevId :=
        $insertCtorId $toInsertArgs*

      private instance : Coe $declId $insertStructId where
        coe := $toInsertId
    )
  else
    `(
      public def $toInsertId ($mId : $declId) : $insertAbbrevId :=
        $insertCtorId $toInsertArgs*

      public instance : Coe $declId $insertStructId where
        coe := $toInsertId
    )
  Lean.Elab.Command.elabCommand toInsertCmd

  -- 4. Reuse the nominal primary-key type generated by `deriving DbKeys`
  let keyAbbrevId := Lean.mkIdent (relDeclName ++ `PK)

  -- 4. Build `extractKey?`, `extractOwnerTenantJson?`, `encodeRow`, `decodeKey`, `decodeRow`
  let mut extractArgs : Array (Lean.TSyntax `term) := #[]
  let mut extractVals : Array (Lean.TSyntax `term) := #[]
  for pk in pkFields do
    let pkId := Lean.mkIdent pk.rawName
    extractArgs := extractArgs.push pkId
    if pk.kind == .dbDefaultOpt then
      extractVals := extractVals.push (← `(x.$pkId |>.toOption))
    else
      extractVals := extractVals.push (← `(some x.$pkId))
  let mut keyCtorBody : Lean.TSyntax `term ← `((⟨$[$extractArgs],*⟩ : $keyAbbrevId))
  for pkId in extractArgs.reverse do
    keyCtorBody ← `(fun $pkId => $keyCtorBody)
  let mut extractKeyBody : Lean.TSyntax `term ← `($keyCtorBody <$> $(extractVals[0]!))
  for v in extractVals[1:] do
    extractKeyBody ← `($extractKeyBody <*> $v)
  let extractKeyExpr ← `(fun (x : $insertStructId) => $extractKeyBody)

  let ownerTenantField? := activeFields.find? (·.isOwnerTenant)
  let extractTenantExpr ← match ownerTenantField? with
    | some tf =>
      let tfId := Lean.mkIdent tf.rawName
      `(fun x : $insertStructId => some (Lean.toJson x.$tfId))
    | none =>
      `(fun _ : $insertStructId => (none : Option Lean.Json))

  let mut encodeCells : Array (Lean.TSyntax `term) := #[]
  let mut insertColSpecs : Array (Lean.TSyntax `term) := #[]
  for f in activeFields do
    let fId := Lean.mkIdent f.rawName
    let fTy := f.fieldTyStx
    let colLit := Lean.Syntax.mkStrLit f.colName
    let pkIdent := Lean.mkIdent (if f.isPk then ``true else ``false)
    let tenantIdent := Lean.mkIdent (if f.isOwnerTenant then ``true else ``false)
    let hasDefIdent := Lean.mkIdent
      (if f.kind == .dbDefaultOpt || f.kind == .nullableDbDefault then ``true else ``false)
    let specStx ← `(
      { name := $colLit
        pgType := AppFrame.Postgres.PgType.pgType $fTy
        nullable := AppFrame.Postgres.PgType.nullable $fTy
        primaryKey := $pkIdent
        isOwnerTenant := $tenantIdent
        hasDefaultSql := $hasDefIdent }
    )
    insertColSpecs := insertColSpecs.push specStx

    let cellStx ← match f.kind with
      | .dbDefaultOpt | .nullableDbDefault =>
        `(AppFrame.Repository.Present.toSqlCell x.$fId)
      | .nullableOpt | .defaultedRequired _ | .required =>
        `(some (AppFrame.Postgres.toSqlValue x.$fId))
      | .excluded => unreachable!
    encodeCells := encodeCells.push cellStx

  let rowId := Lean.mkIdent `row
  let decodeKeyExpr ← `(AppFrame.Repository.Keys.pkDecodeRow (M := $declId))

  let mut rowInitArgs : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    rowInitArgs := rowInitArgs.push (Lean.mkIdent f.rawName)
  let mut rowBody : Lean.TSyntax `term ← `(Except.ok (⟨$[$rowInitArgs],*⟩ : $declId))
  for f in fieldInfos.reverse do
    let fId := Lean.mkIdent f.rawName
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    rowBody ← `(Except.bind (AppFrame.Postgres.SqlRow.get $rowId $colLit : Except String $fTy) fun $fId => $rowBody)

  let instCmd ← if isPriv then
    `(
      instance : AppFrame.Repository.Insertable.Insertable $declId where
        entityName := $entityNameLit
        table := AppFrame.Postgres.Table.schema $declId
        insertColumns := [$[$insertColSpecs],*]
        Insert := $insertAbbrevId
        Key := $keyAbbrevId
        insertFromJson := inferInstance
        insertToJson := inferInstance
        insertValidatable := inferInstance
        insertSchema := inferInstance
        keyToJson := AppFrame.Repository.Keys.pkToJson (M := $declId)
        keyFromJson := AppFrame.Repository.Keys.pkFromJson (M := $declId)
        keySchema := AppFrame.Repository.Keys.pkSchema (M := $declId)
        keyBeq := AppFrame.Repository.Keys.pkBeq (M := $declId)
        keyToString k := (Lean.toJson k).compress
        toInsert := $toInsertId
        extractKey? := $extractKeyExpr
        extractOwnerTenantJson? := $extractTenantExpr
        encodeRow x := #[$[$encodeCells],*]
        decodeKey := $decodeKeyExpr
        decodeRow := fun $rowId : AppFrame.Postgres.SqlRow => $rowBody
    )
  else
    `(
      public instance : AppFrame.Repository.Insertable.Insertable $declId where
        entityName := $entityNameLit
        table := AppFrame.Postgres.Table.schema $declId
        insertColumns := [$[$insertColSpecs],*]
        Insert := $insertAbbrevId
        Key := $keyAbbrevId
        insertFromJson := inferInstance
        insertToJson := inferInstance
        insertValidatable := inferInstance
        insertSchema := inferInstance
        keyToJson := AppFrame.Repository.Keys.pkToJson (M := $declId)
        keyFromJson := AppFrame.Repository.Keys.pkFromJson (M := $declId)
        keySchema := AppFrame.Repository.Keys.pkSchema (M := $declId)
        keyBeq := AppFrame.Repository.Keys.pkBeq (M := $declId)
        keyToString k := (Lean.toJson k).compress
        toInsert := $toInsertId
        extractKey? := $extractKeyExpr
        extractOwnerTenantJson? := $extractTenantExpr
        encodeRow x := #[$[$encodeCells],*]
        decodeKey := $decodeKeyExpr
        decodeRow := fun $rowId : AppFrame.Postgres.SqlRow => $rowBody
    )
  Lean.Elab.Command.elabCommand instCmd
  let ownershipScopeIdent := Lean.mkIdent (if ownerTenantField?.isSome then ``AppFrame.Repository.Insertable.InsertOwnershipScope.tenant else ``AppFrame.Repository.Insertable.InsertOwnershipScope.global)
  let ownershipCmd ← if isPriv then
    `(@[expose] private instance : AppFrame.Repository.Insertable.InsertOwnership $declId $ownershipScopeIdent := {})
  else
    `(@[expose] public instance : AppFrame.Repository.Insertable.InsertOwnership $declId $ownershipScopeIdent := {})
  Lean.Elab.Command.elabCommand ownershipCmd
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``DbInsertable mkDbInsertable

end AppFrame.Repository.Insertable
