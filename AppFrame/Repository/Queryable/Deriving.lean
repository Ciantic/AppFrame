module

public meta import Lean
public import AppFrame.Sql
public import AppFrame.Repository.Queryable.Core
public import AppFrame.Repository.Queryable.Attributes

namespace AppFrame.Repository.Queryable

/-- Marker type for `deriving DbQueryable`. -/
public def DbQueryable : Unit := ()

meta section

private def unwrapOptionExpr (ty : Lean.Expr) : Lean.Expr × Bool :=
  if ty.isAppOfArity ``Option 1 then
    (ty.appArg!, true)
  else
    (ty, false)

private def unwrapArrayElemExpr? (ty : Lean.Expr) : Option Lean.Expr :=
  if ty.isAppOfArity ``List 1 then
    some ty.appArg!
  else if ty.isAppOfArity ``Array 1 then
    some ty.appArg!
  else
    none

private def validateOpForColumnMeta (declName fieldName : Lean.Name) (op : QueryOp)
    (colMeta? : Option AppFrame.Sql.ColumnMetaInfo) (nullable : Bool) : Lean.Elab.Command.CommandElabM Unit := do
  match op with
  | .isNull =>
    if !nullable then
      throwError "DbQueryable: `isNull` on `{declName}.{fieldName}` requires a nullable column"
  | .startsWith | .endsWith | .like | .iLike =>
    match colMeta? with
    | some cm =>
      if !cm.isText then
        throwError "DbQueryable: `{op.toWireName}` on `{declName}.{fieldName}` requires a text column"
    | none => pure ()
  | .contains =>
    match colMeta? with
    | some cm =>
      if !cm.isText && !cm.isArray then
        throwError "DbQueryable: `contains` on `{declName}.{fieldName}` requires a text or array column"
    | none => pure ()
  | .overlaps | .containsAll =>
    match colMeta? with
    | some cm =>
      if !cm.isArray then
        throwError "DbQueryable: `{op.toWireName}` on `{declName}.{fieldName}` requires an array column"
    | none => pure ()
  | .gt | .gte | .lt | .lte | .between =>
    match colMeta? with
    | some cm =>
      if !cm.isComparable then
        throwError "DbQueryable: `{op.toWireName}` is not supported on `{declName}.{fieldName}`"
    | none => pure ()
  | .eq | .neq | .any | .notAny => pure ()

private def queryOpToStx (op : QueryOp) : Lean.Elab.Command.CommandElabM (Lean.TSyntax `term) :=
  match op with
  | .eq => `(AppFrame.Repository.Queryable.QueryOp.eq)
  | .neq => `(AppFrame.Repository.Queryable.QueryOp.neq)
  | .any => `(AppFrame.Repository.Queryable.QueryOp.any)
  | .notAny => `(AppFrame.Repository.Queryable.QueryOp.notAny)
  | .gt => `(AppFrame.Repository.Queryable.QueryOp.gt)
  | .gte => `(AppFrame.Repository.Queryable.QueryOp.gte)
  | .lt => `(AppFrame.Repository.Queryable.QueryOp.lt)
  | .lte => `(AppFrame.Repository.Queryable.QueryOp.lte)
  | .between => `(AppFrame.Repository.Queryable.QueryOp.between)
  | .contains => `(AppFrame.Repository.Queryable.QueryOp.contains)
  | .startsWith => `(AppFrame.Repository.Queryable.QueryOp.startsWith)
  | .endsWith => `(AppFrame.Repository.Queryable.QueryOp.endsWith)
  | .like => `(AppFrame.Repository.Queryable.QueryOp.like)
  | .iLike => `(AppFrame.Repository.Queryable.QueryOp.iLike)
  | .isNull => `(AppFrame.Repository.Queryable.QueryOp.isNull)
  | .overlaps => `(AppFrame.Repository.Queryable.QueryOp.overlaps)
  | .containsAll => `(AppFrame.Repository.Queryable.QueryOp.containsAll)

private structure FieldGenInfo where
  rawName : Lean.Name
  colName : String
  fieldTyStx : Lean.TSyntax `term
  scalarTyStx : Lean.TSyntax `term
  elemTyStx? : Option (Lean.TSyntax `term)
  ops : Array QueryOp
  orderable : Bool
  isId : Bool
  isWriteGuard : Bool
  nullable : Bool
  deriving Inhabited

private def mkDbQueryable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then
    throwError "DbQueryable can only be derived for a `structure` (`{declName}`)"

  let subquery? := getDbSubquery env declName
  let tiebreaker? := getDbOrderTiebreaker env declName

  let hasTable := (AppFrame.Sql.getDbTableMeta env declName).isSome
  if subquery?.isSome && hasTable then
    throwError "DbQueryable: `@[db_subquery]` cannot be combined with `AppFrame.Sql.Table` (`deriving DbTable`) on `{declName}`"
  if subquery?.isNone && !hasTable then
    throwError "DbQueryable requires `AppFrame.Sql.Table` instance on `{declName}` (add `deriving DbTable`, `AppFrame.Sql.Table`, or `@[db_subquery (...)]`)"

  let fields := Lean.getStructureFields env declName
  let orderFields := getDbOrderFields env declName
  let queryOpsMap := getDbQueryOps env declName
  let wgFields := AppFrame.Sql.getDbWriteGuardFields env declName
  let naming : AppFrame.Sql.SchemaNaming := {}
  let isPriv := Lean.isPrivateName declName

  let mut fieldInfos : Array FieldGenInfo := #[]
  let mut hasId := false

  for fieldName in fields do
    let projName := declName ++ fieldName
    let some cinfo := env.find? projName
      | throwError "Could not find projection `{projName}`"
    let (fieldTyStx, scalarTyStx, elemTyStx?, colMeta?, nullable) ←
      Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
          let fieldStx ← Lean.PrettyPrinter.delab body
          let (innerTy, isOpt) := unwrapOptionExpr body
          let scalarStx ← Lean.PrettyPrinter.delab innerTy
          let elemStx? ← match unwrapArrayElemExpr? innerTy with
            | some elemTy => pure (some (← Lean.PrettyPrinter.delab elemTy))
            | none => pure none
          let cm? ← AppFrame.Sql.synthColumnMeta body
          let isDeletedAt := innerTy.getAppFn.constName?.map (·.getString!) == some "DeletedAt"
          let nullable := isOpt || isDeletedAt || (cm?.map (·.nullable) |>.getD false)
          return (fieldStx, scalarStx, elemStx?, cm?, nullable)

    let rawStr := fieldName.toString
    let colName := AppFrame.Sql.SchemaNaming.formatColumnName naming rawStr
    let isId := rawStr == "id"
    if isId then hasId := true
    let isWriteGuard := wgFields.contains fieldName
    let ops := (queryOpsMap.find? (fun (f, _) => f == fieldName)).map (·.2) |>.getD #[]
    for op in ops do
      validateOpForColumnMeta declName fieldName op colMeta? nullable
    let orderable := orderFields.contains fieldName
    fieldInfos := fieldInfos.push {
      rawName := fieldName
      colName
      fieldTyStx
      scalarTyStx
      elemTyStx?
      ops
      orderable
      isId
      isWriteGuard
      nullable
    }

  if !hasId && !(fieldInfos.any fun f => f.rawName.toString.endsWith "Id") then
    -- Fallback check: `Table.schema.primaryKey` could still be non-empty, which is checked at runtime if needed,
    -- but warn/require id or PK-like column.
    pure ()

  let declId := Lean.mkIdent declName
  let currNs ← Lean.getCurrNamespace
  let userDeclName := Lean.privateToUserName declName
  let entityNameStr := match userDeclName with
    | .str _ s => s
    | other => other.toString
  let entityNameLit := Lean.Syntax.mkStrLit entityNameStr
  let queryPermLits := (getDbQueryPermissions env declName).map Lean.Syntax.mkStrLit
  let relDeclName :=
    if currNs.isPrefixOf userDeclName then
      userDeclName.replacePrefix currNs .anonymous
    else
      userDeclName
  let fieldEnumName := relDeclName ++ `Field
  let fieldEnumId := Lean.mkIdent fieldEnumName
  let orderEnumName := relDeclName ++ `OrderField
  let orderEnumId := Lean.mkIdent orderEnumName
  let colsStructName := relDeclName ++ `Cols
  let colsStructId := Lean.mkIdent colsStructName
  let colsDefId := Lean.mkIdent (relDeclName ++ `cols)
  let projStructName := relDeclName ++ `Projection
  let projStructId := Lean.mkIdent projStructName
  let queryDefId := Lean.mkIdent (relDeclName ++ `query)
  let fromSqlRowId := Lean.mkIdent (relDeclName ++ `fromSqlRow)
  let colMetasId := Lean.mkIdent (relDeclName ++ `colMetas)
  let decodeProjId := Lean.mkIdent (relDeclName ++ `decodeProjection)

  -- 1. Field enum
  let mut fieldCtors : Array (Lean.TSyntax ``Lean.Parser.Command.ctor) := #[]
  let mut fieldToNameAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  let mut fieldToJsonAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  let mut fieldFromJsonAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  for f in fieldInfos do
    let ctorId := Lean.mkIdent f.rawName
    let fullCtorId := Lean.mkIdent (fieldEnumName ++ f.rawName)
    let nameLit := Lean.Syntax.mkStrLit f.colName
    fieldCtors := fieldCtors.push (← `(Lean.Parser.Command.ctor| | $ctorId:ident))
    fieldToNameAlts := fieldToNameAlts.push (← `(Lean.Parser.Term.matchAltExpr| | $fullCtorId => $nameLit))
    fieldToJsonAlts := fieldToJsonAlts.push (← `(Lean.Parser.Term.matchAltExpr| | $fullCtorId => Lean.Json.str $nameLit))
    fieldFromJsonAlts := fieldFromJsonAlts.push (← `(Lean.Parser.Term.matchAltExpr| | Lean.Json.str $nameLit => Except.ok $fullCtorId))
  fieldFromJsonAlts := fieldFromJsonAlts.push (← `(Lean.Parser.Term.matchAltExpr| | other => Except.error ("unknown field: " ++ other.compress)))

  let fieldToJsonInstId := Lean.mkIdent (relDeclName ++ `instToJsonField)
  let fieldFromJsonInstId := Lean.mkIdent (relDeclName ++ `instFromJsonField)
  let fieldEnumCmd ← if isPriv then
    `(
      private inductive $fieldEnumId where
        $fieldCtors:ctor*
        deriving Repr, BEq, DecidableEq
      private instance $fieldToJsonInstId:ident : Lean.ToJson $fieldEnumId where
        toJson x := match x with $fieldToJsonAlts:matchAlt*
      private instance $fieldFromJsonInstId:ident : Lean.FromJson $fieldEnumId where
        fromJson? j := match j with $fieldFromJsonAlts:matchAlt*
    )
  else
    `(
      public inductive $fieldEnumId where
        $fieldCtors:ctor*
        deriving Repr, BEq, DecidableEq
      public instance $fieldToJsonInstId:ident : Lean.ToJson $fieldEnumId where
        toJson x := match x with $fieldToJsonAlts:matchAlt*
      public instance $fieldFromJsonInstId:ident : Lean.FromJson $fieldEnumId where
        fromJson? j := match j with $fieldFromJsonAlts:matchAlt*
    )
  Lean.Elab.Command.elabCommand fieldEnumCmd

  -- 2. OrderField enum
  let orderToJsonInstId := Lean.mkIdent (relDeclName ++ `instToJsonOrderField)
  let orderFromJsonInstId := Lean.mkIdent (relDeclName ++ `instFromJsonOrderField)
  let orderEnumCmd ← if orderFields.isEmpty then
    if isPriv then
      `(
        private inductive $orderEnumId where
          deriving Repr, BEq, DecidableEq
        private instance $orderToJsonInstId:ident : Lean.ToJson $orderEnumId where
          toJson x := nomatch x
        private instance $orderFromJsonInstId:ident : Lean.FromJson $orderEnumId where
          fromJson? _ := Except.error "model has no orderable fields"
      )
    else
      `(
        public inductive $orderEnumId where
          deriving Repr, BEq, DecidableEq
        public instance $orderToJsonInstId:ident : Lean.ToJson $orderEnumId where
          toJson x := nomatch x
        public instance $orderFromJsonInstId:ident : Lean.FromJson $orderEnumId where
          fromJson? _ := Except.error "model has no orderable fields"
      )
  else
    let mut orderCtors : Array (Lean.TSyntax ``Lean.Parser.Command.ctor) := #[]
    let mut orderToJsonAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
    let mut orderFromJsonAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
    for fname in orderFields do
      let f := (fieldInfos.find? fun info => info.rawName == fname).get!
      let ctorId := Lean.mkIdent f.rawName
      let fullCtorId := Lean.mkIdent (orderEnumName ++ f.rawName)
      let nameLit := Lean.Syntax.mkStrLit f.colName
      orderCtors := orderCtors.push (← `(Lean.Parser.Command.ctor| | $ctorId:ident))
      orderToJsonAlts := orderToJsonAlts.push (← `(Lean.Parser.Term.matchAltExpr| | $fullCtorId => Lean.Json.str $nameLit))
      orderFromJsonAlts := orderFromJsonAlts.push (← `(Lean.Parser.Term.matchAltExpr| | Lean.Json.str $nameLit => Except.ok $fullCtorId))
    orderFromJsonAlts := orderFromJsonAlts.push (← `(Lean.Parser.Term.matchAltExpr| | other => Except.error ("unknown orderable field: " ++ other.compress)))
    if isPriv then
      `(
        private inductive $orderEnumId where
          $orderCtors:ctor*
          deriving Repr, BEq, DecidableEq
        private instance $orderToJsonInstId:ident : Lean.ToJson $orderEnumId where
          toJson x := match x with $orderToJsonAlts:matchAlt*
        private instance $orderFromJsonInstId:ident : Lean.FromJson $orderEnumId where
          fromJson? j := match j with $orderFromJsonAlts:matchAlt*
      )
    else
      `(
        public inductive $orderEnumId where
          $orderCtors:ctor*
          deriving Repr, BEq, DecidableEq
        public instance $orderToJsonInstId:ident : Lean.ToJson $orderEnumId where
          toJson x := match x with $orderToJsonAlts:matchAlt*
        public instance $orderFromJsonInstId:ident : Lean.FromJson $orderEnumId where
          fromJson? j := match j with $orderFromJsonAlts:matchAlt*
      )
  Lean.Elab.Command.elabCommand orderEnumCmd

  -- 3. Cols structure + cols value
  let mut colFields : Array (Lean.TSyntax ``Lean.Parser.Command.structExplicitBinder) := #[]
  for f in fieldInfos do
    let fId := Lean.mkIdent f.rawName
    let opStxs ← f.ops.mapM queryOpToStx
    let ordIdent := Lean.mkIdent (if f.orderable then ``true else ``false)
    let colNameLit := Lean.Syntax.mkStrLit f.colName
    let scalarTy := f.scalarTyStx
    let binder ← `(Lean.Parser.Command.structExplicitBinder|
      ($fId : AppFrame.Repository.Queryable.ColRef $declId $scalarTy [$[$opStxs],*] $ordIdent := { fieldName := $colNameLit }))
    colFields := colFields.push binder

  let colsCmd ← if isPriv then
    `(
      private structure $colsStructId where
        $colFields:structExplicitBinder*
      private def $colsDefId : $colsStructId := {}
    )
  else
    `(
      public structure $colsStructId where
        $colFields:structExplicitBinder*
      public def $colsDefId : $colsStructId := {}
    )
  Lean.Elab.Command.elabCommand colsCmd

  -- 4. Projection structure + ToJson
  let mut projFields : Array (Lean.TSyntax ``Lean.Parser.Command.structExplicitBinder) := #[]
  let mut projKvTerms : Array (Lean.TSyntax `term) := #[]
  for f in fieldInfos do
    let fId := Lean.mkIdent f.rawName
    let fTy := f.fieldTyStx
    let colLit := Lean.Syntax.mkStrLit f.colName
    projFields := projFields.push (← `(Lean.Parser.Command.structExplicitBinder|
      ($fId : AppFrame.Repository.Present $fTy := .absent)))
    projKvTerms := projKvTerms.push (← `(
      match p.$fId with
      | AppFrame.Repository.Present.absent => none
      | AppFrame.Repository.Present.present v => some ($colLit, Lean.toJson v)))
  projFields := projFields.push (← `(Lean.Parser.Command.structExplicitBinder|
    (included : List (String × Lean.Json) := [])))

  let projToJsonHelperId := Lean.mkIdent (`_root_ ++ userDeclName ++ `_projectionToJson)
  let projToJsonInstId := Lean.mkIdent (relDeclName ++ `instToJsonProjection)
  let projCmd ← if isPriv then
    `(
      private structure $projStructId where
        $projFields:structExplicitBinder*
        deriving BEq
      private instance $projToJsonInstId:ident : Lean.ToJson $projStructId where
        toJson p :=
          ((([$[$projKvTerms],*] : List (Option (String × Lean.Json))).filterMap id) ++ p.included)
            |> Lean.Json.mkObj
    )
  else
    `(
      public structure $projStructId where
        $projFields:structExplicitBinder*
        deriving BEq
      public def $projToJsonHelperId (p : $projStructId) : Lean.Json :=
        ((([$[$projKvTerms],*] : List (Option (String × Lean.Json))).filterMap id) ++ p.included)
          |> Lean.Json.mkObj
      public instance $projToJsonInstId:ident : Lean.ToJson $projStructId where
        toJson := $projToJsonHelperId
    )
  Lean.Elab.Command.elabCommand projCmd

  -- 5. fromSqlRow, decodeProjection, colMetas, QueryableMeta, Queryable, query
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
    let scalarColTyStx : Lean.TSyntax `term := match f.scalarTyStx with
      | `(Option $inner) => inner
      | stx => stx
    let sKey := toString scalarColTyStx.raw
    if !uniqueTyKeys.contains sKey then
      uniqueTyKeys := uniqueTyKeys.push sKey
      sqlColBinders := sqlColBinders.push (← `(Lean.Parser.Term.instBinder| [AppFrame.Sql.SqlColumn $bIdent $scalarColTyStx]))
    if let some eTy := f.elemTyStx? then
      let elemColTyStx : Lean.TSyntax `term := match eTy with
        | `(Option $inner) => inner
        | stx => stx
      let eKey := toString elemColTyStx.raw
      if !uniqueTyKeys.contains eKey then
        uniqueTyKeys := uniqueTyKeys.push eKey
        sqlColBinders := sqlColBinders.push (← `(Lean.Parser.Term.instBinder| [AppFrame.Sql.SqlColumn $bIdent $elemColTyStx]))

  let mut tableBinders : Array (Lean.TSyntax ``Lean.Parser.Term.instBinder) := #[]
  match subquery? with
  | some spec =>
    for model in spec.reads do
      tableBinders := tableBinders.push (← `(Lean.Parser.Term.instBinder| [AppFrame.Sql.Table $bIdent $model:ident]))
  | none =>
    tableBinders := tableBinders.push (← `(Lean.Parser.Term.instBinder| [AppFrame.Sql.Table $bIdent $declId]))

  let mut rowInitArgs : Array (Lean.TSyntax `term) := #[]
  let mut projInitArgs : Array (Lean.TSyntax `term) := #[]
  let mut colMetaStxs : Array (Lean.TSyntax `term) := #[]

  for f in fieldInfos do
    let fId := Lean.mkIdent f.rawName
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    let scalarTy := f.scalarTyStx
    rowInitArgs := rowInitArgs.push fId
    projInitArgs := projInitArgs.push fId

    let opStxs ← f.ops.mapM queryOpToStx
    let ordIdent := Lean.mkIdent (if f.orderable then ``true else ``false)
    let pkIdent := Lean.mkIdent (if f.isId then ``true else ``false)
    let wgIdent := Lean.mkIdent (if f.isWriteGuard then ``true else ``false)
    let elemDecodeStx ← match f.elemTyStx? with
      | some elemTy =>
        `(some (fun j => do let v : $elemTy ← Lean.fromJson? j; AppFrame.Sql.SqlColumn.encode (b := $bIdent) v))
      | none => `(none)
    let elemSchemaStx ← match f.elemTyStx? with
      | some elemTy => `(AppFrame.Schema.OptSchema.schema? $elemTy)
      | none => `(none)
    let cmStx ← `(
      { name := $colLit
        storage := AppFrame.Sql.SqlColumn.storage (b := $bIdent) (α := $fTy)
        nullable := AppFrame.Sql.SqlColumn.nullable (b := $bIdent) (α := $fTy)
        primaryKey := $pkIdent
        isWriteGuard := $wgIdent
        orderable := $ordIdent
        allowedOps := [$[$opStxs],*]
        scalarSchema := (AppFrame.Schema.OptSchema.schema? $scalarTy).getD AppFrame.Schema.SchemaExpr.unknown
        elemSchema := $elemSchemaStx
        decodeJson := fun j => do let v : $scalarTy ← Lean.fromJson? j; AppFrame.Sql.SqlColumn.encode (b := $bIdent) v
        decodeJsonElem := $elemDecodeStx
        decodeSqlToJson := fun sv => (AppFrame.Sql.SqlColumn.decode (b := $bIdent) sv : Except String $fTy) |>.map Lean.toJson }
    )
    colMetaStxs := colMetaStxs.push cmStx

  let rowId := Lean.mkIdent `row
  let selId := Lean.mkIdent `selected
  let incId := Lean.mkIdent `inc
  projInitArgs := projInitArgs.push incId

  let mut rowBody : Lean.TSyntax `term ← `(Except.ok ⟨$[$rowInitArgs],*⟩)
  for f in fieldInfos.reverse do
    let fId := Lean.mkIdent f.rawName
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    rowBody ← `(Except.bind (AppFrame.Sql.SqlRow.get $bIdent $rowId $colLit : Except String $fTy) fun $fId => $rowBody)

  let mut projBody : Lean.TSyntax `term ← `(Except.ok ⟨$[$projInitArgs],*⟩)
  for f in fieldInfos.reverse do
    let fId := Lean.mkIdent f.rawName
    let colLit := Lean.Syntax.mkStrLit f.colName
    let fTy := f.fieldTyStx
    projBody ← `(
      Except.bind
        (if List.contains $selId $colLit then
          AppFrame.Repository.Present.present <$> (AppFrame.Sql.SqlRow.get $bIdent $rowId $colLit : Except String $fTy)
        else
          Except.ok AppFrame.Repository.Present.absent)
        fun $fId => $projBody
    )

  let mut fieldToNameFullAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  for f in fieldInfos do
    let fullCtorId := Lean.mkIdent (fieldEnumName ++ f.rawName)
    let nameLit := Lean.Syntax.mkStrLit f.colName
    fieldToNameFullAlts := fieldToNameFullAlts.push (← `(Lean.Parser.Term.matchAltExpr| | $fullCtorId => $nameLit))

  let mut orderToNameFullAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  for fname in orderFields do
    let f := (fieldInfos.find? fun info => info.rawName == fname).get!
    let fullCtorId := Lean.mkIdent (orderEnumName ++ f.rawName)
    let nameLit := Lean.Syntax.mkStrLit f.colName
    orderToNameFullAlts := orderToNameFullAlts.push (← `(Lean.Parser.Term.matchAltExpr| | $fullCtorId => $nameLit))

  let fieldToNameExpr ← `(fun x : $fieldEnumId => match x with $fieldToNameFullAlts:matchAlt*)
  let orderToNameExpr ← if orderFields.isEmpty then
    `(fun x : $orderEnumId => nomatch x)
  else
    `(fun x : $orderEnumId => match x with $orderToNameFullAlts:matchAlt*)

  let sourceStx ← match subquery? with
    | some spec =>
      let tbColNames : Array String := match tiebreaker? with
        | some tbFields => tbFields.map fun f => AppFrame.Sql.SchemaNaming.formatColumnName naming f.toString
        | none => if hasId then #["id"] else #[]
      let tbLits : Array (Lean.TSyntax `term) := tbColNames.map fun s => ⟨Lean.Syntax.mkStrLit s⟩
      let reads ← spec.reads.mapM fun model => `(AppFrame.Sql.Table.schema $bIdent $model:ident)
      let entries ← spec.sql.variants.toArray.mapM fun (id, sql) =>
        `((AppFrame.Sql.Backend.mk $(Lean.Syntax.mkStrLit id.name), $(Lean.Syntax.mkStrLit sql)))
      `(AppFrame.Repository.Queryable.QuerySource.subquery (name := $entityNameLit)
          (sql := { variants := [$[$entries],*] }) (reads := [$[$reads],*]) (tiebreaker := [$[$tbLits],*]))
    | none =>
      match tiebreaker? with
      | some tbFields =>
        let tbColNames := tbFields.map fun f => AppFrame.Sql.SchemaNaming.formatColumnName naming f.toString
        let tbLits : Array (Lean.TSyntax `term) := tbColNames.map fun s => ⟨Lean.Syntax.mkStrLit s⟩
        `(AppFrame.Repository.Queryable.QuerySource.table (AppFrame.Sql.Table.schema $bIdent $declId) (some [$[$tbLits],*]))
      | none =>
        `(AppFrame.Repository.Queryable.QuerySource.table (AppFrame.Sql.Table.schema $bIdent $declId))

  let queryableMetaInstId := Lean.mkIdent (relDeclName ++ `instQueryableMeta)
  let queryableInstId := Lean.mkIdent (relDeclName ++ `instQueryable)
  let qCmd ← if isPriv then
    `(
      private def $fromSqlRowId ($bIdent : AppFrame.Sql.Backend) $sqlColBinders:instBinder*
          ($rowId : AppFrame.Sql.SqlRow) : Except String $declId :=
        $rowBody

      private def $decodeProjId ($bIdent : AppFrame.Sql.Backend) $sqlColBinders:instBinder*
          ($rowId : AppFrame.Sql.SqlRow) ($selId : List String)
          ($incId : List (String × Lean.Json)) : Except String $projStructId :=
        $projBody

      private def $colMetasId ($bIdent : AppFrame.Sql.Backend) $sqlColBinders:instBinder* :
          List AppFrame.Repository.Queryable.ColMeta :=
        [$[$colMetaStxs],*]

      @[expose] private instance $queryableMetaInstId:ident : AppFrame.Repository.Queryable.QueryableMeta $declId where
        Field := $fieldEnumId
        OrderField := $orderEnumId
        Projection := $projStructId
        entityName := $entityNameLit
        queryPermissions := [$[$queryPermLits],*]
        fieldToName := $fieldToNameExpr
        orderFieldToName := $orderToNameExpr
        projectionToJson := Lean.toJson

      @[expose] private instance $queryableInstId:ident {$bIdent : AppFrame.Sql.Backend}
          $tableBinders:instBinder* $sqlColBinders:instBinder* :
          AppFrame.Repository.Queryable.Queryable $bIdent $declId where
        source := $sourceStx
        columns := $colMetasId $bIdent
        decodeRow := $fromSqlRowId $bIdent
        decodeProjection := $decodeProjId $bIdent

      private def $queryDefId : AppFrame.Repository.Queryable.Query $declId := {}
    )
  else
    `(
      public def $fromSqlRowId ($bIdent : AppFrame.Sql.Backend) $sqlColBinders:instBinder*
          ($rowId : AppFrame.Sql.SqlRow) : Except String $declId :=
        $rowBody

      public def $decodeProjId ($bIdent : AppFrame.Sql.Backend) $sqlColBinders:instBinder*
          ($rowId : AppFrame.Sql.SqlRow) ($selId : List String)
          ($incId : List (String × Lean.Json)) : Except String $projStructId :=
        $projBody

      public def $colMetasId ($bIdent : AppFrame.Sql.Backend) $sqlColBinders:instBinder* :
          List AppFrame.Repository.Queryable.ColMeta :=
        [$[$colMetaStxs],*]

      @[expose] public instance $queryableMetaInstId:ident : AppFrame.Repository.Queryable.QueryableMeta $declId where
        Field := $fieldEnumId
        OrderField := $orderEnumId
        Projection := $projStructId
        entityName := $entityNameLit
        queryPermissions := [$[$queryPermLits],*]
        fieldToName := $fieldToNameExpr
        orderFieldToName := $orderToNameExpr
        projectionToJson := Lean.toJson

      @[expose] public instance $queryableInstId:ident {$bIdent : AppFrame.Sql.Backend}
          $tableBinders:instBinder* $sqlColBinders:instBinder* :
          AppFrame.Repository.Queryable.Queryable $bIdent $declId where
        source := $sourceStx
        columns := $colMetasId $bIdent
        decodeRow := $fromSqlRowId $bIdent
        decodeProjection := $decodeProjId $bIdent

      public def $queryDefId : AppFrame.Repository.Queryable.Query $declId := {}
    )
  Lean.Elab.Command.elabCommand qCmd
  if subquery?.isSome then
    let wgColStxs : Array (Lean.TSyntax `term) :=
      (fieldInfos.filter (·.isWriteGuard)).map fun f => Lean.quote f.colName
    let wgInstId := Lean.mkIdent (relDeclName ++ `instWriteGuards)
    let wgCmd ← if isPriv then
      `(@[expose] private instance $wgInstId:ident : AppFrame.Sql.WriteGuards $declId [$[$wgColStxs],*] where)
    else
      `(@[expose] public instance $wgInstId:ident : AppFrame.Sql.WriteGuards $declId [$[$wgColStxs],*] where)
    Lean.Elab.Command.elabCommand wgCmd
  let wgFieldInfos := fieldInfos.filter (·.isWriteGuard)
  let allWriteGuardsFilterable := wgFieldInfos.all fun f => f.ops.contains .eq || f.ops.contains .any
  if allWriteGuardsFilterable then
    let wgfInstId := Lean.mkIdent (relDeclName ++ `instWriteGuardsFilterable)
    let wgfCmd ← if isPriv then
      `(@[expose] private instance $wgfInstId:ident : AppFrame.Repository.Queryable.WriteGuardsFilterable $declId where)
    else
      `(@[expose] public instance $wgfInstId:ident : AppFrame.Repository.Queryable.WriteGuardsFilterable $declId where)
    Lean.Elab.Command.elabCommand wgfCmd
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``DbQueryable mkDbQueryable

end

end AppFrame.Repository.Queryable
