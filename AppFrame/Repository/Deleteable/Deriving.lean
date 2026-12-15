module

public meta import Lean
public import AppFrame.Postgres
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

private structure DeleteFieldInfo where
  rawName : Lean.Name
  colName : String
  fieldTyStx : Lean.TSyntax `term
  isOption : Bool
  isPk : Bool
  isOwnerTenant : Bool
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

  let hasTable ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``AppFrame.Postgres.Table #[Lean.mkConst declName])
    pure inst.isSome
  if !hasTable then
    throwError "DbDeleteable requires `AppFrame.Postgres.Table` instance on `{declName}` (add `deriving DbTable`)"

  let hasKeys ← Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance?
      (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys #[Lean.mkConst declName])
    pure inst.isSome
  if !hasKeys then
    throwError "DbDeleteable requires an `AppFrame.Repository.Keys` instance on `{declName}` (add `deriving DbKeys`)"

  let fields := Lean.getStructureFields env declName
  let naming : AppFrame.Postgres.SchemaNaming := {}
  let isPriv := Lean.isPrivateName declName
  let pkOverride? := AppFrame.Postgres.getDbPrimaryKeyFields env declName

  let mut hasId := false
  for fieldName in fields do
    if fieldName.toString == "id" then
      hasId := true

  let mut rawFields : Array (Lean.Name × Lean.TSyntax `term × Option String × Bool × Bool) := #[]
  for fieldName in fields do
    let projName := declName ++ fieldName
    let some cinfo := env.find? projName
      | throwError "Could not find projection `{projName}`"
    let (fieldTyStx, innerShortName?, isOpt, isTenantKey) ←
      Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
          let fieldStx ← Lean.PrettyPrinter.delab body
          let (innerTy, isOpt) := unwrapOptionExpr body
          let innerShort? := innerTy.getAppFn.constName?.map (·.getString!)
          let tenantInst ← Lean.Meta.synthInstance?
            (← Lean.Meta.mkAppM ``AppFrame.Postgres.PgTenantKey #[innerTy])
          return (fieldStx, innerShort?, isOpt, tenantInst.isSome)
    rawFields := rawFields.push (fieldName, fieldTyStx, innerShortName?, isOpt, isTenantKey)

  let isPkRaw (fieldName : Lean.Name) : Bool :=
    let rawStr := fieldName.toString
    match pkOverride? with
    | some pkFields => pkFields.contains fieldName
    | none => if hasId then rawStr == "id" else rawStr.endsWith "Id" && rawStr.length > 2

  -- Match `DbKeys` version selection: prefer field literally named `version` with `Version` type,
  -- otherwise first `Version`-typed field; excluded if it is part of the primary key.
  let versionCandidate? : Option Lean.Name :=
    let byName := rawFields.find? (fun (fn, _, short?, _, _) => fn.toString == "version" && short? == some "Version")
    let chosen := match byName with
      | some f => some f.1
      | none => (rawFields.find? (fun (_, _, short?, _, _) => short? == some "Version")).map (·.1)
    match chosen with
    | some vn => if isPkRaw vn then none else some vn
    | none => none

  let mut fieldInfos : Array DeleteFieldInfo := #[]
  let mut tenantCount : Nat := 0

  for (fieldName, fieldTyStx, _, isOpt, isTenantKey) in rawFields do
    let rawStr := fieldName.toString
    let colName := AppFrame.Postgres.SchemaNaming.formatColumnName naming rawStr
    let isPk := isPkRaw fieldName
    let isOwnerTenant := isTenantKey && (rawStr == "tenantId" || rawStr == "ownerTenantId")
    if isOwnerTenant then
      tenantCount := tenantCount + 1
    let isVersion := versionCandidate? == some fieldName
    fieldInfos := fieldInfos.push {
      rawName := fieldName
      colName
      fieldTyStx
      isOption := isOpt
      isPk
      isOwnerTenant
      isVersion
    }

  if tenantCount > 1 then
    throwError "DbDeleteable: `{declName}` has multiple owner-tenant columns; at most one is supported"

  let pkFields := fieldInfos.filter (·.isPk)
  if pkFields.isEmpty then
    throwError "DbDeleteable: `{declName}` must have at least one primary key column"

  let ownerTenantField? := fieldInfos.find? (·.isOwnerTenant)
  let versionField? := fieldInfos.find? (·.isVersion)

  if versionField?.isSome then
    let hasVersioned ← Lean.Elab.Command.liftTermElabM do
      let inst ← Lean.Meta.synthInstance?
        (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys.Versioned #[Lean.mkConst declName])
      pure inst.isSome
    if !hasVersioned then
      throwError "DbDeleteable requires `AppFrame.Repository.Keys.Versioned` instance on `{declName}` (add `deriving DbKeys`)"

  if ownerTenantField?.isSome && versionField?.isNone then
    let hasTenantOwned ← Lean.Elab.Command.liftTermElabM do
      let inst ← Lean.Meta.synthInstance?
        (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys.TenantOwned #[Lean.mkConst declName])
      pure inst.isSome
    if !hasTenantOwned then
      throwError "DbDeleteable requires `AppFrame.Repository.Keys.TenantOwned` instance on `{declName}` (add `deriving DbKeys`)"

  if ownerTenantField?.isSome && versionField?.isSome then
    let hasTenantVersioned ← Lean.Elab.Command.liftTermElabM do
      let inst ← Lean.Meta.synthInstance?
        (← Lean.Meta.mkAppM ``AppFrame.Repository.Keys.TenantVersioned #[Lean.mkConst declName])
      pure inst.isSome
    if !hasTenantVersioned then
      throwError "DbDeleteable requires `AppFrame.Repository.Keys.TenantVersioned` instance on `{declName}` (add `deriving DbKeys`)"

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
  let targetKeyAbbrevId :=
    match ownerTenantField?.isSome, versionField?.isSome with
    | true, true => Lean.mkIdent (relDeclName ++ `PKTV)
    | true, false => Lean.mkIdent (relDeclName ++ `PKT)
    | false, true => Lean.mkIdent (relDeclName ++ `PKV)
    | false, false => keyAbbrevId

  let deleteAbbrevId := Lean.mkIdent (relDeclName ++ `Delete)
  let toDeleteId := Lean.mkIdent (relDeclName ++ `toDelete)

  let deleteAbbrevCmd ← if isPriv then
    `(private abbrev $deleteAbbrevId := $targetKeyAbbrevId)
  else
    `(public abbrev $deleteAbbrevId := $targetKeyAbbrevId)
  Lean.Elab.Command.elabCommand deleteAbbrevCmd

  let mut identityFields : Array DeleteFieldInfo := pkFields
  if let some tf := ownerTenantField? then
    if !pkFields.any (fun pk => pk.rawName == tf.rawName) then
      identityFields := identityFields.push tf

  let mut targetFields : Array DeleteFieldInfo := identityFields
  if let some vf := versionField? then
    targetFields := targetFields.push vf

  let mId := Lean.mkIdent `m
  let mut toDeleteArgs : Array (Lean.TSyntax `term) := #[]
  for f in targetFields do
    let fId := Lean.mkIdent f.rawName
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

  let extractTenantExpr ← match ownerTenantField? with
    | some tf =>
      let tfId := Lean.mkIdent tf.rawName
      if tf.isOption then
        `(fun x : $deleteAbbrevId => (x.$tfId).map Lean.toJson)
      else
        `(fun x : $deleteAbbrevId => some (Lean.toJson x.$tfId))
    | none =>
      `(fun _ : $deleteAbbrevId => (none : Option Lean.Json))

  let mut pkColSpecs : Array (Lean.TSyntax `term) := #[]
  for pk in pkFields do
    let colLit := Lean.Syntax.mkStrLit pk.colName
    let fTy := pk.fieldTyStx
    pkColSpecs := pkColSpecs.push (← `(($colLit, AppFrame.Postgres.PgType.pgType $fTy)))

  let mut identityColSpecs : Array (Lean.TSyntax `term) := #[]
  let mut identityEncodes : Array (Lean.TSyntax `term) := #[]
  for f in identityFields do
    let fId := Lean.mkIdent f.rawName
    let fTy := f.fieldTyStx
    let colLit := Lean.Syntax.mkStrLit f.colName
    identityColSpecs := identityColSpecs.push (← `(($colLit, AppFrame.Postgres.PgType.pgType $fTy)))
    identityEncodes := identityEncodes.push (← `(AppFrame.Postgres.toSqlValue x.$fId))

  let versionColExpr ← match versionField? with
    | some vf =>
      let vLit := Lean.Syntax.mkStrLit vf.colName
      `(some $vLit)
    | none => `((none : Option String))

  let encodeVersionExpr ← match versionField? with
    | some vf =>
      let vId := Lean.mkIdent vf.rawName
      `(fun (x : $deleteAbbrevId) => some (AppFrame.Postgres.toSqlValue x.$vId))
    | none => `(fun (_ : $deleteAbbrevId) => (none : Option AppFrame.Postgres.SqlValue))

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

  let instCmd ← if isPriv then
    `(
      @[expose] private instance : AppFrame.Repository.Deleteable.Deleteable $declId where
        entityName := $entityNameLit
        table := AppFrame.Postgres.Table.schema $declId
        pkColumns := [$[$pkColSpecs],*]
        identityColumns := [$[$identityColSpecs],*]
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
        extractOwnerTenantJson? := $extractTenantExpr
        encodeIdentity x := #[$[$identityEncodes],*]
        encodeVersion? := $encodeVersionExpr
        decodeKey := AppFrame.Repository.Keys.pkDecodeRow (M := $declId)
        decodeRow := fun $rowId : AppFrame.Postgres.SqlRow => $rowBody
    )
  else
    `(
      @[expose] public instance : AppFrame.Repository.Deleteable.Deleteable $declId where
        entityName := $entityNameLit
        table := AppFrame.Postgres.Table.schema $declId
        pkColumns := [$[$pkColSpecs],*]
        identityColumns := [$[$identityColSpecs],*]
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
        extractOwnerTenantJson? := $extractTenantExpr
        encodeIdentity x := #[$[$identityEncodes],*]
        encodeVersion? := $encodeVersionExpr
        decodeKey := AppFrame.Repository.Keys.pkDecodeRow (M := $declId)
        decodeRow := fun $rowId : AppFrame.Postgres.SqlRow => $rowBody
    )
  Lean.Elab.Command.elabCommand instCmd

  let ownershipScopeIdent := Lean.mkIdent
    (if ownerTenantField?.isSome then ``AppFrame.Repository.Deleteable.DeleteOwnershipScope.tenant
     else ``AppFrame.Repository.Deleteable.DeleteOwnershipScope.global)
  let ownershipCmd ← if isPriv then
    `(@[expose] private instance : AppFrame.Repository.Deleteable.DeleteOwnership $declId $ownershipScopeIdent := {})
  else
    `(@[expose] public instance : AppFrame.Repository.Deleteable.DeleteOwnership $declId $ownershipScopeIdent := {})
  Lean.Elab.Command.elabCommand ownershipCmd
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``DbDeleteable mkDbDeleteable

end AppFrame.Repository.Deleteable
