module

public meta import Lean
public meta import AppFrame.Relations.Core
public import AppFrame.Relations.Core

namespace AppFrame.Relations

namespace Attr
syntax (name := db_relation) &"db_relation" : attr
end Attr

meta section

/-- Compile-time metadata recorded by `@[db_relation]` for `DbTable`, `@[projection_of M]`,
and `HasQueryGraph` resolution. -/
public structure DbRelationEntry where
  srcType : Lean.Name
  dstType : Lean.Name
  relName : String
  cardinality : AppFrame.Relations.Cardinality
  includable : Bool
  joinColumns : List (String × String)
  foreignKey : Option AppFrame.Relations.ForeignKeyConfig
  constName : Lean.Name
  deriving BEq

public instance : Inhabited DbRelationEntry where
  default :=
    { srcType := .anonymous
      dstType := .anonymous
      relName := ""
      cardinality := .one
      includable := false
      joinColumns := []
      foreignKey := none
      constName := .anonymous }

private initialize dbRelationExt :
    Lean.SimplePersistentEnvExtension DbRelationEntry (Array DbRelationEntry) ←
  Lean.registerSimplePersistentEnvExtension {
    addImportedFn := fun entries => entries.foldl (· ++ ·) #[]
    addEntryFn := fun arr e => arr.push e
  }

/-- Look up a `@[db_relation]` entry by source model type and relation `name`. -/
public def findDbRelation? (env : Lean.Environment) (srcType : Lean.Name) (relName : String) :
    Option DbRelationEntry :=
  (dbRelationExt.getState env).find? fun e => e.srcType == srcType && e.relName == relName

/-- Return all `@[db_relation]` entries declared with `srcType` as their source model. -/
public def getDbRelationsFrom (env : Lean.Environment) (srcType : Lean.Name) :
    Array DbRelationEntry :=
  (dbRelationExt.getState env).filter fun e => e.srcType == srcType

/-- Return all `@[db_relation]` entries registered in `env`. -/
public def getAllDbRelations (env : Lean.Environment) : Array DbRelationEntry :=
  dbRelationExt.getState env

/-- Return the unique local join column names of all `@[db_relation]`s on `srcType`
that declare `foreignKey := some _`. -/
public def getForeignKeyColumns (env : Lean.Environment) (srcType : Lean.Name) : Array String := Id.run do
  let mut cols : Array String := #[]
  for e in dbRelationExt.getState env do
    if e.srcType == srcType && e.foreignKey.isSome then
      for (localCol, _) in e.joinColumns do
        if !cols.contains localCol then
          cols := cols.push localCol
  return cols

private def parseStringLitExpr? (e : Lean.Expr) : Option String :=
  match e with
  | .lit (.strVal s) => some s
  | _ => none

private def parseBoolExpr? (e : Lean.Expr) : Option Bool :=
  match e.getAppFn.constName? with
  | some ``Bool.true => some true
  | some ``Bool.false => some false
  | _ => none

private def parseCardinalityExpr? (e : Lean.Expr) : Option AppFrame.Relations.Cardinality :=
  match e.getAppFn.constName? with
  | some ``AppFrame.Relations.Cardinality.one => some .one
  | some ``AppFrame.Relations.Cardinality.optionalOne => some .optionalOne
  | some ``AppFrame.Relations.Cardinality.many => some .many
  | _ => none

private def parseOnDeleteActionExpr? (e : Lean.Expr) : Option AppFrame.Relations.OnDeleteAction :=
  match e.getAppFn.constName? with
  | some ``AppFrame.Relations.OnDeleteAction.noAction => some .noAction
  | some ``AppFrame.Relations.OnDeleteAction.restrict => some .restrict
  | some ``AppFrame.Relations.OnDeleteAction.cascade => some .cascade
  | some ``AppFrame.Relations.OnDeleteAction.setNull => some .setNull
  | some ``AppFrame.Relations.OnDeleteAction.setDefault => some .setDefault
  | _ => none

private def parseOptionStringExpr? (e : Lean.Expr) : Lean.Meta.MetaM (Option (Option String)) := do
  let cur ← Lean.Meta.whnf e
  if cur.isAppOfArity ``Option.none 1 then
    return some none
  if cur.isAppOfArity ``Option.some 2 then
    let arg ← Lean.Meta.whnf cur.appArg!
    return (parseStringLitExpr? arg).map some
  return none

private partial def parseJoinColumnsExpr? (e : Lean.Expr) :
    Lean.Meta.MetaM (Option (List (String × String))) := do
  let cur ← Lean.Meta.whnf e
  if cur.isAppOfArity ``List.nil 1 then
    return some []
  if cur.isAppOfArity ``List.cons 3 then
    let head ← Lean.Meta.whnf cur.appFn!.appArg!
    let tail := cur.appArg!
    if head.isAppOfArity ``Prod.mk 4 then
      let localColExpr ← Lean.Meta.whnf head.appFn!.appArg!
      let targetColExpr ← Lean.Meta.whnf head.appArg!
      match parseStringLitExpr? localColExpr, parseStringLitExpr? targetColExpr with
      | some localCol, some targetCol =>
        let some rest ← parseJoinColumnsExpr? tail | return none
        return some ((localCol, targetCol) :: rest)
      | _, _ => return none
    else
      return none
  return none

private def parseForeignKeyConfigExpr? (e : Lean.Expr) :
    Lean.Meta.MetaM (Option (Option AppFrame.Relations.ForeignKeyConfig)) := do
  let cur ← Lean.Meta.whnf e
  if cur.isAppOfArity ``Option.none 1 then
    return some none
  if cur.isAppOfArity ``Option.some 2 then
    let cfgExpr := cur.appArg!
    let onDeleteExpr ← Lean.Meta.whnf
      (← Lean.Meta.mkAppM ``AppFrame.Relations.ForeignKeyConfig.onDelete #[cfgExpr])
    let some onDelete := parseOnDeleteActionExpr? onDeleteExpr | return none
    let nameExpr ← Lean.Meta.mkAppM ``AppFrame.Relations.ForeignKeyConfig.name #[cfgExpr]
    let some name ← parseOptionStringExpr? nameExpr | return none
    let indexExpr ← Lean.Meta.whnf
      (← Lean.Meta.mkAppM ``AppFrame.Relations.ForeignKeyConfig.index #[cfgExpr])
    let some index := parseBoolExpr? indexExpr | return none
    let tenantScopedExpr ← Lean.Meta.whnf
      (← Lean.Meta.mkAppM ``AppFrame.Relations.ForeignKeyConfig.tenantScoped #[cfgExpr])
    let some tenantScoped := parseBoolExpr? tenantScopedExpr | return none
    return some (some { onDelete, name, index, tenantScoped })
  return none

private def unwrapOptionExpr (ty : Lean.Expr) : Lean.Expr × Bool :=
  if ty.isAppOfArity ``Option 1 then
    (ty.appArg!, true)
  else
    (ty, false)

meta initialize Lean.registerBuiltinAttribute {
  name := `db_relation
  descr := "Register an `AppFrame.Relations.Relation` for compile-time foreign key, DTO `@[projection_of M]`, and `HasQueryGraph` resolution"
  applicationTime := .afterTypeChecking
  add := fun decl _stx _kind => do
    let env ← Lean.getEnv
    let info ← Lean.getConstInfo decl
    let (srcType, dstType, relName, cardinality, includable, joinColumns, foreignKey) ← Lean.Meta.MetaM.run' do
      let ty ← Lean.Meta.whnf info.type
      if !ty.isAppOfArity ``AppFrame.Relations.Relation 2 then
        throwError "@[db_relation] `{decl}` must have type `AppFrame.Relations.Relation Src Dst`"
      let srcExpr ← Lean.Meta.whnf ty.appFn!.appArg!
      let dstExpr ← Lean.Meta.whnf ty.appArg!
      let some srcType := srcExpr.getAppFn.constName?
        | throwError "@[db_relation] `{decl}` has non-constant source model `{srcExpr}`"
      let some dstType := dstExpr.getAppFn.constName?
        | throwError "@[db_relation] `{decl}` has non-constant target model `{dstExpr}`"
      if !Lean.isStructure env srcType then
        throwError "@[db_relation] `{decl}` source model `{srcType}` is not a `structure`"
      if !Lean.isStructure env dstType then
        throwError "@[db_relation] `{decl}` target model `{dstType}` is not a `structure`"

      let declExpr := Lean.mkConst decl (info.levelParams.map Lean.Level.param)
      let nameExpr ← Lean.Meta.whnf (← Lean.Meta.mkAppM ``AppFrame.Relations.Relation.name #[declExpr])
      let some relName := parseStringLitExpr? nameExpr
        | throwError "@[db_relation] `{decl}.name` must reduce to a string literal (add `@[expose]` if needed)"
      if relName.trimAscii.isEmpty then
        throwError "@[db_relation] `{decl}.name` must not be empty"

      let cardExpr ← Lean.Meta.whnf (← Lean.Meta.mkAppM ``AppFrame.Relations.Relation.cardinality #[declExpr])
      let some cardinality := parseCardinalityExpr? cardExpr
        | throwError "@[db_relation] `{decl}.cardinality` must reduce to `.one`, `.optionalOne`, or `.many`"

      let incExpr ← Lean.Meta.whnf (← Lean.Meta.mkAppM ``AppFrame.Relations.Relation.includable #[declExpr])
      let some includable := parseBoolExpr? incExpr
        | throwError "@[db_relation] `{decl}.includable` must reduce to a boolean (add `@[expose]` if needed)"

      let jcExpr ← Lean.Meta.mkAppM ``AppFrame.Relations.Relation.joinColumns #[declExpr]
      let some joinColumns ← parseJoinColumnsExpr? jcExpr
        | throwError "@[db_relation] `{decl}.joinColumns` must reduce to a list of string pairs (add `@[expose]` if needed)"
      if joinColumns.isEmpty then
        throwError "@[db_relation] `{decl}` must specify non-empty `joinColumns`"

      let fkExpr ← Lean.Meta.mkAppM ``AppFrame.Relations.Relation.foreignKey #[declExpr]
      let some foreignKey ← parseForeignKeyConfigExpr? fkExpr
        | throwError "@[db_relation] `{decl}.foreignKey` must reduce to `none` or `some ...` (add `@[expose]` if needed)"

      let srcFields := Lean.getStructureFields env srcType
      let dstFields := Lean.getStructureFields env dstType
      let mut localNullabilities : Array Bool := #[]

      for (localCol, targetCol) in joinColumns do
        let some srcFieldName := srcFields.find? (·.toString == localCol)
          | throwError "@[db_relation] `{decl}` references unknown local join column `{localCol}` on `{srcType}`"
        let some dstFieldName := dstFields.find? (·.toString == targetCol)
          | throwError "@[db_relation] `{decl}` references unknown target join column `{targetCol}` on `{dstType}`"
        let some srcCInfo := env.find? (srcType ++ srcFieldName)
          | throwError "@[db_relation] could not find projection `{srcType ++ srcFieldName}`"
        let some dstCInfo := env.find? (dstType ++ dstFieldName)
          | throwError "@[db_relation] could not find projection `{dstType ++ dstFieldName}`"
        let srcFieldTy ← Lean.Meta.forallTelescopeReducing srcCInfo.type fun _ body => pure body
        let dstFieldTy ← Lean.Meta.forallTelescopeReducing dstCInfo.type fun _ body => pure body
        let (localInner, localNullable) := unwrapOptionExpr srcFieldTy
        let (targetInner, _) := unwrapOptionExpr dstFieldTy
        if !(← Lean.Meta.isDefEq localInner targetInner) then
          throwError "@[db_relation] `{decl}` join column type mismatch: `{srcType}.{localCol}` has type `{localInner}`, but `{dstType}.{targetCol}` has type `{targetInner}`"
        localNullabilities := localNullabilities.push localNullable

      if foreignKey.isSome then
        if cardinality == .many then
          throwError "@[db_relation] `{decl}` has cardinality `.many` and cannot declare `foreignKey`"
        let anyLocalNullable := localNullabilities.any id
        if cardinality == .one && anyLocalNullable then
          throwError "@[db_relation] `{decl}` has cardinality `.one` with nullable local join column(s); use `.optionalOne` instead"
        if cardinality == .optionalOne && !anyLocalNullable then
          throwError "@[db_relation] `{decl}` has cardinality `.optionalOne` with non-nullable local join columns; use `.one` instead"
        if env.contains `AppFrame.Postgres.Table then
          let tableInst? ← Lean.Meta.synthInstance?
            (← Lean.Meta.mkAppM `AppFrame.Postgres.Table #[Lean.mkConst srcType])
          if tableInst?.isSome then
            throwError "@[db_relation] `{decl}` declares a foreign key on `{srcType}`, but `AppFrame.Postgres.Table {srcType}` has already been derived. Declare `@[db_relation]`s before `deriving instance DbTable for {srcType}`."

      return (srcType, dstType, relName, cardinality, includable, joinColumns, foreignKey)

    if (findDbRelation? env srcType relName).isSome then
      throwError "@[db_relation] duplicate relation `{relName}` on `{srcType}`"
    Lean.modifyEnv fun env =>
      dbRelationExt.addEntry env
        { srcType
          dstType
          relName
          cardinality
          includable
          joinColumns
          foreignKey
          constName := decl }
}

end

end AppFrame.Relations
