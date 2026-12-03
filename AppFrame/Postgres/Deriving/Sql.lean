module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.Postgres.SqlParam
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

private meta def mkToSqlParam (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  let declId := Lean.mkIdent declName
  let isPriv := Lean.isPrivateName declName
  if Lean.isStructure env declName then
    let fields := Lean.getStructureFields env declName
    if fields.size != 1 then
      throwError "AppFrame.Postgres.ToSqlParam deriving only supports single-field structures"
    let fieldId := Lean.mkIdent fields[0]!
    let cmd ← if isPriv then
      `(
        instance : AppFrame.Postgres.ToSqlParam $declId where
          toSqlParam x := AppFrame.Postgres.toSqlParam x.$fieldId
      )
    else
      `(
        public instance : AppFrame.Postgres.ToSqlParam $declId where
          toSqlParam x := AppFrame.Postgres.toSqlParam x.$fieldId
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
        let alt ← `(Lean.Parser.Term.matchAltExpr| | $ctorId => AppFrame.Postgres.SqlParam.text $ctorStr)
        alts := alts.push alt
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Postgres.ToSqlParam $declId where
            toSqlParam x := match x with $alts:matchAlt*
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_toSqlParam)
        `(
          public def $helperId (x : $declId) : AppFrame.Postgres.SqlParam :=
            match x with $alts:matchAlt*

          public instance (priority := low) : AppFrame.Postgres.ToSqlParam $declId where
            toSqlParam := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Postgres.ToSqlParam $declId where
            toSqlParam x := AppFrame.Postgres.SqlParam.jsonb (Lean.toJson x)
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_toSqlParam)
        `(
          public def $helperId (x : $declId) : AppFrame.Postgres.SqlParam :=
            AppFrame.Postgres.SqlParam.jsonb (Lean.toJson x)

          public instance (priority := low) : AppFrame.Postgres.ToSqlParam $declId where
            toSqlParam := $helperId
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
    if fields.size != 1 then
      throwError "AppFrame.Postgres.FromSqlValue deriving only supports single-field structures"
    let cmd ← if isPriv then
      `(
        instance : AppFrame.Postgres.FromSqlValue $declId where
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

        public instance : AppFrame.Postgres.FromSqlValue $declId where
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
          instance (priority := low) : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue
              | AppFrame.Postgres.SqlValue.jsonb j => Lean.fromJson? j
              | AppFrame.Postgres.SqlValue.json j => Lean.fromJson? j
              | v => AppFrame.Postgres.expectMismatch "json/jsonb" v
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_fromSqlValue)
        `(
          public def $helperId (v : AppFrame.Postgres.SqlValue) : Except String $declId :=
            match v with
            | AppFrame.Postgres.SqlValue.jsonb j => Lean.fromJson? j
            | AppFrame.Postgres.SqlValue.json j => Lean.fromJson? j
            | v => AppFrame.Postgres.expectMismatch "json/jsonb" v

          public instance (priority := low) : AppFrame.Postgres.FromSqlValue $declId where
            fromSqlValue := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
      return true
  | _ => return false

meta initialize
  Lean.Elab.registerDerivingHandler ``ToSqlParam mkToSqlParam
  Lean.Elab.registerDerivingHandler ``FromSqlValue mkFromSqlValue

end AppFrame.Postgres
