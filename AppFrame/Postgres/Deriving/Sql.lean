module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.Postgres.SqlValue

namespace AppFrame.Postgres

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

private meta def mkToSqlValue (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  let declId := Lean.mkIdent declName
  let isPriv := Lean.isPrivateName declName
  if Lean.isStructure env declName then
    let fields := Lean.getStructureFields env declName
    if fields.size == 1 && ((← isTransparentType env declName) || !(← hasToJsonInstance declName)) then
      let fieldId := Lean.mkIdent fields[0]!
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Postgres.ToSqlValue $declId where
            toSqlValue x := AppFrame.Postgres.toSqlValue x.$fieldId
        )
      else
        `(
          public instance (priority := low) : AppFrame.Postgres.ToSqlValue $declId where
            toSqlValue x := AppFrame.Postgres.toSqlValue x.$fieldId
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let cmd ← if isPriv then
        `(
          instance (priority := low) [Lean.ToJson $declId] : AppFrame.Postgres.ToSqlValue $declId where
            toSqlValue x := AppFrame.Postgres.SqlValue.jsonb (Lean.toJson x)
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_toSqlValue)
        `(
          public def $helperId [Lean.ToJson $declId] (x : $declId) : AppFrame.Postgres.SqlValue :=
            AppFrame.Postgres.SqlValue.jsonb (Lean.toJson x)

          public instance (priority := low) [Lean.ToJson $declId] : AppFrame.Postgres.ToSqlValue $declId where
            toSqlValue := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
      return true

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
      return false
    if isNullaryInductive env indInfo then
      let mut alts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
      for ctorName in indInfo.ctors do
        let ctorId := Lean.mkIdent ctorName
        let ctorStr := Lean.Syntax.mkStrLit (shortName ctorName)
        let alt ← `(Lean.Parser.Term.matchAltExpr| | $ctorId => AppFrame.Postgres.SqlValue.text $ctorStr)
        alts := alts.push alt
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Postgres.ToSqlValue $declId where
            toSqlValue x := match x with $alts:matchAlt*
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_toSqlValue)
        `(
          public def $helperId (x : $declId) : AppFrame.Postgres.SqlValue :=
            match x with $alts:matchAlt*

          public instance (priority := low) : AppFrame.Postgres.ToSqlValue $declId where
            toSqlValue := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let cmd ← if isPriv then
        `(
          instance (priority := low) [Lean.ToJson $declId] : AppFrame.Postgres.ToSqlValue $declId where
            toSqlValue x := AppFrame.Postgres.SqlValue.jsonb (Lean.toJson x)
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_toSqlValue)
        `(
          public def $helperId [Lean.ToJson $declId] (x : $declId) : AppFrame.Postgres.SqlValue :=
            AppFrame.Postgres.SqlValue.jsonb (Lean.toJson x)

          public instance (priority := low) [Lean.ToJson $declId] : AppFrame.Postgres.ToSqlValue $declId where
            toSqlValue := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
      return true
  | _ => return false

private meta def mkFromSqlValue (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  let declId := Lean.mkIdent declName
  let isPriv := Lean.isPrivateName declName
  if Lean.isStructure env declName then
    let fields := Lean.getStructureFields env declName
    if fields.size == 1 && ((← isTransparentType env declName) || !(← hasToJsonInstance declName)) then
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue v := do
              let inner ← AppFrame.Postgres.fromSqlValue v
              return ⟨inner⟩
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_fromSqlValue)
        `(
          public def $helperId (v : AppFrame.Postgres.SqlValue) : Except String $declId := do
            let inner ← AppFrame.Postgres.fromSqlValue v
            return ⟨inner⟩

          public instance (priority := low) : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let cmd ← if isPriv then
        `(
          instance (priority := low) [Lean.FromJson $declId] : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue
              | AppFrame.Postgres.SqlValue.jsonb j => Lean.fromJson? j
              | AppFrame.Postgres.SqlValue.json j => Lean.fromJson? j
              | v => AppFrame.Postgres.expectMismatch "json/jsonb" v
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_fromSqlValue)
        `(
          public def $helperId [Lean.FromJson $declId] (v : AppFrame.Postgres.SqlValue) : Except String $declId :=
            match v with
            | AppFrame.Postgres.SqlValue.jsonb j => Lean.fromJson? j
            | AppFrame.Postgres.SqlValue.json j => Lean.fromJson? j
            | v => AppFrame.Postgres.expectMismatch "json/jsonb" v

          public instance (priority := low) [Lean.FromJson $declId] : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
      return true

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
      return false
    if isNullaryInductive env indInfo then
      let mut alts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
      for ctorName in indInfo.ctors do
        let ctorId := Lean.mkIdent ctorName
        let ctorStr := Lean.Syntax.mkStrLit (shortName ctorName)
        let alt ← `(Lean.Parser.Term.matchAltExpr| | AppFrame.Postgres.SqlValue.text $ctorStr => Except.ok $ctorId)
        alts := alts.push alt
      let typeNameLit := Lean.Syntax.mkStrLit (shortName declName)
      let unknownAlt ← `(Lean.Parser.Term.matchAltExpr| | AppFrame.Postgres.SqlValue.text s => Except.error ("unknown " ++ $typeNameLit ++ " value '" ++ s ++ "'"))
      let mismatchAlt ← `(Lean.Parser.Term.matchAltExpr| | v => AppFrame.Postgres.expectMismatch "text" v)
      alts := alts.push unknownAlt |>.push mismatchAlt
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue v := match v with $alts:matchAlt*
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_fromSqlValue)
        `(
          public def $helperId (v : AppFrame.Postgres.SqlValue) : Except String $declId :=
            match v with $alts:matchAlt*

          public instance (priority := low) : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let cmd ← if isPriv then
        `(
          instance (priority := low) [Lean.FromJson $declId] : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue
              | AppFrame.Postgres.SqlValue.jsonb j => Lean.fromJson? j
              | AppFrame.Postgres.SqlValue.json j => Lean.fromJson? j
              | v => AppFrame.Postgres.expectMismatch "json/jsonb" v
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_fromSqlValue)
        `(
          public def $helperId [Lean.FromJson $declId] (v : AppFrame.Postgres.SqlValue) : Except String $declId :=
            match v with
            | AppFrame.Postgres.SqlValue.jsonb j => Lean.fromJson? j
            | AppFrame.Postgres.SqlValue.json j => Lean.fromJson? j
            | v => AppFrame.Postgres.expectMismatch "json/jsonb" v

          public instance (priority := low) [Lean.FromJson $declId] : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
      return true
  | _ => return false

meta initialize
  Lean.Elab.registerDerivingHandler ``ToSqlValue mkToSqlValue
  Lean.Elab.registerDerivingHandler ``FromSqlValue mkFromSqlValue

end AppFrame.Postgres
