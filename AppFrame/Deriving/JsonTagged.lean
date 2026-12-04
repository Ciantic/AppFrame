module

public meta import Lean
public import Lean.Data.Json
public meta import Lean.Elab.Deriving.Basic

namespace AppFrame.Deriving

public abbrev ToJsonTagged := Lean.ToJson
public abbrev FromJsonTagged := Lean.FromJson

private meta def shortName (declName : Lean.Name) : String :=
  match declName with
  | .str _ s => s
  | _ => declName.toString

private meta def isNullaryInductive (env : Lean.Environment) (indInfo : Lean.InductiveVal) : Bool :=
  indInfo.ctors.all fun ctorName =>
    match env.find? ctorName with
    | some (.ctorInfo ctorInfo) => ctorInfo.numFields == 0
    | _ => false

private meta structure TaggedFieldInfo where
  name : Lean.Name
  typeStx : Lean.Term
  isOption : Bool
  deriving Inhabited

private meta def collectCtorFields (env : Lean.Environment) (indInfo : Lean.InductiveVal) :
    Lean.Elab.Command.CommandElabM (Array (Lean.Name × Array TaggedFieldInfo)) := do
  let mut plans : Array (Lean.Name × Array TaggedFieldInfo) := #[]
  for ctorName in indInfo.ctors do
    let some (.ctorInfo ctorInfo) := env.find? ctorName
      | throwError "Could not find constructor {ctorName}"
    let fields ← Lean.Elab.Command.liftTermElabM do
      Lean.Meta.forallTelescopeReducing ctorInfo.type fun fvars _ => do
        let mut acc : Array TaggedFieldInfo := #[]
        for fv in fvars do
          let lDecl ← fv.fvarId!.getDecl
          let fieldTy := lDecl.type
          if fieldTy.hasFVar then
            throwError "AppFrame tagged JSON deriving does not support dependent fields on constructor '{shortName ctorName}'"
          let isNamed := !lDecl.userName.isAnonymous && !lDecl.userName.hasMacroScopes && !lDecl.userName.isInternal
          if !isNamed then
            throwError "AppFrame tagged JSON deriving requires named fields on constructor '{shortName ctorName}' (unnamed positional fields are not supported)"
          if shortName lDecl.userName == "kind" then
            throwError "constructor '{shortName ctorName}' cannot have a field named 'kind' (reserved for discriminator tag)"
          let typeStx ← Lean.PrettyPrinter.delab fieldTy
          let isOption := fieldTy.isAppOfArity ``Option 1
          acc := acc.push { name := lDecl.userName, typeStx, isOption }
        return acc
    plans := plans.push (ctorName, fields)
  return plans

private meta def mkToJsonTagged (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if Lean.isStructure env declName then return false
  let some (.inductInfo indInfo) := env.find? declName
    | return false
  if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
    return false
  let declId := Lean.mkIdent declName
  let isPriv := Lean.isPrivateName declName

  if isNullaryInductive env indInfo then
    let mut alts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
    for ctorName in indInfo.ctors do
      let ctorId := Lean.mkIdent ctorName
      let ctorStr := Lean.Syntax.mkStrLit (shortName ctorName)
      let alt ← `(Lean.Parser.Term.matchAltExpr| | $ctorId => Lean.Json.str $ctorStr)
      alts := alts.push alt
    let cmd ← if isPriv then
      `(
        instance (priority := low) : Lean.ToJson $declId where
          toJson x := match x with $alts:matchAlt*
      )
    else
      let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_toJsonTagged)
      `(
        public def $helperId (x : $declId) : Lean.Json :=
          match x with $alts:matchAlt*

        public instance (priority := low) : Lean.ToJson $declId where
          toJson := $helperId
      )
    Lean.Elab.Command.elabCommand cmd
    return true

  let plans ← collectCtorFields env indInfo
  let helperId := Lean.mkIdent (Lean.Name.mkSimple s!"__toJsonTagged_{shortName declName}")
  let mut alts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  for (ctorName, fields) in plans do
    let ctorId := Lean.mkIdent ctorName
    let ctorStr := Lean.Syntax.mkStrLit (shortName ctorName)
    let mut patVars : Array (Lean.TSyntax `term) := #[]
    let mut kvPairs : Array (Lean.TSyntax `term) := #[← `(("kind", Lean.Json.str $ctorStr))]
    for i in [:fields.size] do
      let vId := Lean.mkIdent (Lean.Name.mkSimple s!"v{i}")
      patVars := patVars.push vId
      let fieldStr := Lean.Syntax.mkStrLit (shortName fields[i]!.name)
      kvPairs := kvPairs.push (← `(($fieldStr, Lean.toJson $vId)))
    let pat ← if patVars.isEmpty then `($ctorId) else `($ctorId $patVars*)
    let alt ← `(Lean.Parser.Term.matchAltExpr| | $pat => Lean.Json.mkObj [$kvPairs,*])
    alts := alts.push alt

  let cmd ← if isPriv then
    `(
      private partial def $helperId (x : $declId) : Lean.Json :=
        let _ : Lean.ToJson $declId := ⟨$helperId⟩
        match x with $alts:matchAlt*

      instance (priority := low) : Lean.ToJson $declId where
        toJson := $helperId
    )
  else
    `(
      public partial def $helperId (x : $declId) : Lean.Json :=
        let _ : Lean.ToJson $declId := ⟨$helperId⟩
        match x with $alts:matchAlt*

      public instance (priority := low) : Lean.ToJson $declId where
        toJson := $helperId
    )
  Lean.Elab.Command.elabCommand cmd
  return true

private meta def mkFromJsonTagged (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if Lean.isStructure env declName then return false
  let some (.inductInfo indInfo) := env.find? declName
    | return false
  if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
    return false
  let declId := Lean.mkIdent declName
  let isPriv := Lean.isPrivateName declName
  let typeNameLit := Lean.Syntax.mkStrLit (shortName declName)

  if isNullaryInductive env indInfo then
    let mut alts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
    for ctorName in indInfo.ctors do
      let ctorId := Lean.mkIdent ctorName
      let ctorStr := Lean.Syntax.mkStrLit (shortName ctorName)
      let alt ← `(Lean.Parser.Term.matchAltExpr| | Lean.Json.str $ctorStr => Except.ok $ctorId)
      alts := alts.push alt
    let unknownAlt ← `(Lean.Parser.Term.matchAltExpr| | Lean.Json.str s => Except.error ("unknown " ++ $typeNameLit ++ " value '" ++ s ++ "'"))
    let mismatchAlt ← `(Lean.Parser.Term.matchAltExpr| | _ => Except.error ("expected string for " ++ $typeNameLit))
    alts := alts.push unknownAlt |>.push mismatchAlt
    let cmd ← if isPriv then
      `(
        instance (priority := low) : Lean.FromJson $declId where
          fromJson? j := match j with $alts:matchAlt*
      )
    else
      let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_fromJsonTagged)
      `(
        public def $helperId (j : Lean.Json) : Except String $declId :=
          match j with $alts:matchAlt*

        public instance (priority := low) : Lean.FromJson $declId where
          fromJson? := $helperId
      )
    Lean.Elab.Command.elabCommand cmd
    return true

  let plans ← collectCtorFields env indInfo
  let helperId := Lean.mkIdent (Lean.Name.mkSimple s!"__fromJsonTagged_{shortName declName}")
  let mut alts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  for (ctorName, fields) in plans do
    let ctorId := Lean.mkIdent ctorName
    let ctorStr := Lean.Syntax.mkStrLit (shortName ctorName)
    if fields.isEmpty then
      let alt ← `(Lean.Parser.Term.matchAltExpr| | $ctorStr => Except.ok $ctorId)
      alts := alts.push alt
    else
      let mut args : Array (Lean.TSyntax `term) := #[]
      for i in [:fields.size] do
        args := args.push (Lean.mkIdent (Lean.Name.mkSimple s!"v{i}"))
      let mut body ← `(Except.ok ($ctorId $args*))
      for i in [:fields.size] do
        let idx := fields.size - 1 - i
        let field := fields[idx]!
        let vId := args[idx]!
        let fieldStr := Lean.Syntax.mkStrLit (shortName field.name)
        let fieldTyStx := field.typeStx
        if field.isOption then
          body ← `(Lean.fromJson? (j.getObjValD $fieldStr) |>.bind fun ($vId : $fieldTyStx) => $body)
        else
          body ← `((j.getObjVal? $fieldStr |>.bind fun raw => (Lean.fromJson? raw : Except String $fieldTyStx)) |>.bind fun ($vId : $fieldTyStx) => $body)
      let alt ← `(Lean.Parser.Term.matchAltExpr| | $ctorStr => $body)
      alts := alts.push alt
  let unknownAlt ← `(Lean.Parser.Term.matchAltExpr| | k => Except.error ("unknown " ++ $typeNameLit ++ " kind '" ++ k ++ "'"))
  alts := alts.push unknownAlt

  let cmd ← if isPriv then
    `(
      private partial def $helperId (j : Lean.Json) : Except String $declId :=
        let _ : Lean.FromJson $declId := ⟨$helperId⟩
        (j.getObjValAs? String "kind").bind fun kind =>
          match kind with $alts:matchAlt*

      instance (priority := low) : Lean.FromJson $declId where
        fromJson? := $helperId
    )
  else
    `(
      public partial def $helperId (j : Lean.Json) : Except String $declId :=
        let _ : Lean.FromJson $declId := ⟨$helperId⟩
        (j.getObjValAs? String "kind").bind fun kind =>
          match kind with $alts:matchAlt*

      public instance (priority := low) : Lean.FromJson $declId where
        fromJson? := $helperId
    )
  Lean.Elab.Command.elabCommand cmd
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``ToJsonTagged mkToJsonTagged
  Lean.Elab.registerDerivingHandler ``FromJsonTagged mkFromJsonTagged

end AppFrame.Deriving
