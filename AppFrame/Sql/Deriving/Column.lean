module

public meta import Lean
public import AppFrame.Sql.Column

namespace AppFrame.Sql

/-- Marker for deriving `AppFrame.Sql.ColumnMeta` and polymorphic `AppFrame.Sql.SqlColumn b`
instances at `low` priority. -/
public def Column : Unit := ()

private meta def shortName (declName : Lean.Name) : String :=
  match declName with
  | .str _ s => s
  | _ => declName.toString

private meta def isNullaryInductive (env : Lean.Environment) (indInfo : Lean.InductiveVal) : Bool :=
  indInfo.ctors.all fun ctorName =>
    match env.find? ctorName with
    | some (.ctorInfo ctorInfo) => ctorInfo.numFields == 0
    | _ => false

private meta def isTransparentType (env : Lean.Environment) (declName : Lean.Name) :
    Lean.Elab.Command.CommandElabM Bool := do
  if !env.contains `AppFrame.IsTransparent then
    return false
  Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM `AppFrame.IsTransparent #[Lean.mkConst declName])
    return inst.isSome

private meta def hasToJsonInstance (declName : Lean.Name) :
    Lean.Elab.Command.CommandElabM Bool := do
  Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``Lean.ToJson #[Lean.mkConst declName])
    return inst.isSome

private meta def mkSingleColumn (declName : Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  let env ← Lean.getEnv
  let declId := Lean.mkIdent declName
  let isPriv := Lean.isPrivateName declName

  if Lean.isStructure env declName then
    let fields := Lean.getStructureFields env declName
    if fields.size == 1 && ((← isTransparentType env declName) || !(← hasToJsonInstance declName)) then
      let fieldName := fields[0]!
      let fieldId := Lean.mkIdent fieldName
      let projName := declName ++ fieldName
      let some cinfo := env.find? projName
        | throwError "Could not find projection {projName}"
      let fieldTyStx ← Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing cinfo.type fun _ body =>
          Lean.PrettyPrinter.delab body
      let metaCmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Sql.ColumnMeta $declId where
            nullable := AppFrame.Sql.ColumnMeta.nullable (α := $fieldTyStx)
            supportsTextLiteral := AppFrame.Sql.ColumnMeta.supportsTextLiteral (α := $fieldTyStx)
            intLiteralBounds? := AppFrame.Sql.ColumnMeta.intLiteralBounds? (α := $fieldTyStx)
            supportsBoolLiteral := AppFrame.Sql.ColumnMeta.supportsBoolLiteral (α := $fieldTyStx)
            supportsNowDefault := AppFrame.Sql.ColumnMeta.supportsNowDefault (α := $fieldTyStx)
            supportsUuidV7Default := AppFrame.Sql.ColumnMeta.supportsUuidV7Default (α := $fieldTyStx)
            isText := AppFrame.Sql.ColumnMeta.isText (α := $fieldTyStx)
            isArray := AppFrame.Sql.ColumnMeta.isArray (α := $fieldTyStx)
            isComparable := AppFrame.Sql.ColumnMeta.isComparable (α := $fieldTyStx)
        )
      else
        `(
          public instance (priority := low) : AppFrame.Sql.ColumnMeta $declId where
            nullable := AppFrame.Sql.ColumnMeta.nullable (α := $fieldTyStx)
            supportsTextLiteral := AppFrame.Sql.ColumnMeta.supportsTextLiteral (α := $fieldTyStx)
            intLiteralBounds? := AppFrame.Sql.ColumnMeta.intLiteralBounds? (α := $fieldTyStx)
            supportsBoolLiteral := AppFrame.Sql.ColumnMeta.supportsBoolLiteral (α := $fieldTyStx)
            supportsNowDefault := AppFrame.Sql.ColumnMeta.supportsNowDefault (α := $fieldTyStx)
            supportsUuidV7Default := AppFrame.Sql.ColumnMeta.supportsUuidV7Default (α := $fieldTyStx)
            isText := AppFrame.Sql.ColumnMeta.isText (α := $fieldTyStx)
            isArray := AppFrame.Sql.ColumnMeta.isArray (α := $fieldTyStx)
            isComparable := AppFrame.Sql.ColumnMeta.isComparable (α := $fieldTyStx)
        )
      let sqlCmd ← if isPriv then
        `(
          instance (priority := low) {b : AppFrame.Sql.Backend} [AppFrame.Sql.SqlColumn b $fieldTyStx] :
              AppFrame.Sql.SqlColumn b $declId where
            storage := AppFrame.Sql.SqlColumn.storage (b := b) (α := $fieldTyStx)
            nullable := AppFrame.Sql.SqlColumn.nullable (b := b) (α := $fieldTyStx)
            encode x := AppFrame.Sql.SqlColumn.encode (b := b) x.$fieldId
            decode v := (fun inner => ⟨inner⟩) <$> AppFrame.Sql.SqlColumn.decode (b := b) (α := $fieldTyStx) v
        )
      else
        `(
          public instance (priority := low) {b : AppFrame.Sql.Backend} [AppFrame.Sql.SqlColumn b $fieldTyStx] :
              AppFrame.Sql.SqlColumn b $declId where
            storage := AppFrame.Sql.SqlColumn.storage (b := b) (α := $fieldTyStx)
            nullable := AppFrame.Sql.SqlColumn.nullable (b := b) (α := $fieldTyStx)
            encode x := AppFrame.Sql.SqlColumn.encode (b := b) x.$fieldId
            decode v := (fun inner => ⟨inner⟩) <$> AppFrame.Sql.SqlColumn.decode (b := b) (α := $fieldTyStx) v
        )
      Lean.Elab.Command.elabCommand metaCmd
      Lean.Elab.Command.elabCommand sqlCmd
      return true
    else
      let metaCmd ← if isPriv then
        `(instance (priority := low) : AppFrame.Sql.ColumnMeta $declId where)
      else
        `(public instance (priority := low) : AppFrame.Sql.ColumnMeta $declId where)
      let sqlCmd ← if isPriv then
        `(
          instance (priority := low) {b : AppFrame.Sql.Backend}
              [AppFrame.Sql.SqlColumn b Lean.Json] [Lean.ToJson $declId] [Lean.FromJson $declId] :
              AppFrame.Sql.SqlColumn b $declId where
            storage := AppFrame.Sql.SqlColumn.storage (b := b) (α := Lean.Json)
            nullable := false
            encode x := AppFrame.Sql.SqlColumn.encode (b := b) (Lean.toJson x)
            decode v := do
              let j ← AppFrame.Sql.SqlColumn.decode (b := b) (α := Lean.Json) v
              Lean.fromJson? j
        )
      else
        `(
          public instance (priority := low) {b : AppFrame.Sql.Backend}
              [AppFrame.Sql.SqlColumn b Lean.Json] [Lean.ToJson $declId] [Lean.FromJson $declId] :
              AppFrame.Sql.SqlColumn b $declId where
            storage := AppFrame.Sql.SqlColumn.storage (b := b) (α := Lean.Json)
            nullable := false
            encode x := AppFrame.Sql.SqlColumn.encode (b := b) (Lean.toJson x)
            decode v := do
              let j ← AppFrame.Sql.SqlColumn.decode (b := b) (α := Lean.Json) v
              Lean.fromJson? j
        )
      Lean.Elab.Command.elabCommand metaCmd
      Lean.Elab.Command.elabCommand sqlCmd
      return true

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
      return false
    if isNullaryInductive env indInfo then
      let mut encAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
      let mut decAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
      for ctorName in indInfo.ctors do
        let ctorId := Lean.mkIdent ctorName
        let ctorStr := Lean.Syntax.mkStrLit (shortName ctorName)
        encAlts := encAlts.push (← `(Lean.Parser.Term.matchAltExpr| | $ctorId => $ctorStr))
        decAlts := decAlts.push (← `(Lean.Parser.Term.matchAltExpr| | $ctorStr => Except.ok $ctorId))
      let typeNameLit := Lean.Syntax.mkStrLit (shortName declName)
      decAlts := decAlts.push (← `(Lean.Parser.Term.matchAltExpr| | s => Except.error ("unknown " ++ $typeNameLit ++ " value '" ++ s ++ "'")))
      let metaCmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Sql.ColumnMeta $declId where
            supportsTextLiteral := true
            isText := true
            isComparable := true
        )
      else
        `(
          public instance (priority := low) : AppFrame.Sql.ColumnMeta $declId where
            supportsTextLiteral := true
            isText := true
            isComparable := true
        )
      let sqlCmd ← if isPriv then
        `(
          instance (priority := low) {b : AppFrame.Sql.Backend} [AppFrame.Sql.SqlColumn b String] :
              AppFrame.Sql.SqlColumn b $declId where
            storage := AppFrame.Sql.SqlColumn.storage (b := b) (α := String)
            nullable := false
            encode x :=
              let s : String := match x with $encAlts:matchAlt*
              AppFrame.Sql.SqlColumn.encode (b := b) s
            decode v :=
              Except.bind (AppFrame.Sql.SqlColumn.decode (b := b) (α := String) v) fun s =>
                match s with $decAlts:matchAlt*
        )
      else
        `(
          public instance (priority := low) {b : AppFrame.Sql.Backend} [AppFrame.Sql.SqlColumn b String] :
              AppFrame.Sql.SqlColumn b $declId where
            storage := AppFrame.Sql.SqlColumn.storage (b := b) (α := String)
            nullable := false
            encode x :=
              let s : String := match x with $encAlts:matchAlt*
              AppFrame.Sql.SqlColumn.encode (b := b) s
            decode v :=
              Except.bind (AppFrame.Sql.SqlColumn.decode (b := b) (α := String) v) fun s =>
                match s with $decAlts:matchAlt*
        )
      Lean.Elab.Command.elabCommand metaCmd
      Lean.Elab.Command.elabCommand sqlCmd
      return true
    else
      let metaCmd ← if isPriv then
        `(instance (priority := low) : AppFrame.Sql.ColumnMeta $declId where)
      else
        `(public instance (priority := low) : AppFrame.Sql.ColumnMeta $declId where)
      let sqlCmd ← if isPriv then
        `(
          instance (priority := low) {b : AppFrame.Sql.Backend}
              [AppFrame.Sql.SqlColumn b Lean.Json] [Lean.ToJson $declId] [Lean.FromJson $declId] :
              AppFrame.Sql.SqlColumn b $declId where
            storage := AppFrame.Sql.SqlColumn.storage (b := b) (α := Lean.Json)
            nullable := false
            encode x := AppFrame.Sql.SqlColumn.encode (b := b) (Lean.toJson x)
            decode v := do
              let j ← AppFrame.Sql.SqlColumn.decode (b := b) (α := Lean.Json) v
              Lean.fromJson? j
        )
      else
        `(
          public instance (priority := low) {b : AppFrame.Sql.Backend}
              [AppFrame.Sql.SqlColumn b Lean.Json] [Lean.ToJson $declId] [Lean.FromJson $declId] :
              AppFrame.Sql.SqlColumn b $declId where
            storage := AppFrame.Sql.SqlColumn.storage (b := b) (α := Lean.Json)
            nullable := false
            encode x := AppFrame.Sql.SqlColumn.encode (b := b) (Lean.toJson x)
            decode v := do
              let j ← AppFrame.Sql.SqlColumn.decode (b := b) (α := Lean.Json) v
              Lean.fromJson? j
        )
      Lean.Elab.Command.elabCommand metaCmd
      Lean.Elab.Command.elabCommand sqlCmd
      return true
  | _ => return false

private meta def mkColumn (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  let mut ok := true
  for declName in declNames do
    let r ← mkSingleColumn declName
    ok := ok && r
  return ok

meta initialize
  Lean.Elab.registerDerivingHandler ``Column mkColumn

end AppFrame.Sql
