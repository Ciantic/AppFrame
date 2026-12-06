module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.HTTP.Error

namespace AppFrame.HTTP

namespace Attr
syntax (name := http_error) &"http_error" ident (num)? (str)? : attr
end Attr

meta section

private structure HttpErrorAttrInfo where
  status : Nat := 400
  message : Option String := none
  deriving Inhabited, BEq

private initialize httpErrorAttrExt : Lean.EnvExtension (Lean.NameMap HttpErrorAttrInfo) ←
  Lean.registerEnvExtension (pure {})

private def shortErrorName (declName : Lean.Name) : String :=
  match declName with
  | .str _ s => s
  | _ => declName.toString

private structure ErrorFieldInfo where
  name : Lean.Name
  typeStx : Lean.Term
  isOption : Bool
  deriving Inhabited

private def parseHttpErrorAttr (stx : Lean.Syntax) : Lean.CoreM (Lean.Name × HttpErrorAttrInfo) := do
  let armName := stx[1].getId
  let status ← match stx[2].getOptional? with
    | none => pure 400
    | some numStx =>
      match numStx.isNatLit? with
      | some n =>
        if n < 400 || n > 599 then
          throwError "@[http_error] status code must be between 400 and 599, got {n}"
        pure n
      | none =>
        throwError "@[http_error] expected a numeric HTTP status code"
  let message ← match stx[3].getOptional? with
    | none => pure none
    | some strStx =>
      match strStx.isStrLit? with
      | some s => pure (some s)
      | none => throwError "@[http_error] expected a string literal message"
  return (armName, { status, message })

end

meta initialize Lean.registerBuiltinAttribute {
  name := `http_error
  descr := "Configure HTTP status code and optional static message for a constructor of an inductive error type: `@[http_error <arm> <status> (\"<message>\")?]`"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    let some (.inductInfo indInfo) := env.find? decl
      | throwError "@[http_error] can only be applied to inductive types"
    let (armName, info) ← parseHttpErrorAttr stx
    let armStr := shortErrorName armName
    let some ctorName := indInfo.ctors.find? (fun c => shortErrorName c == armStr)
      | throwError "@[http_error] unknown constructor `{armStr}` on `{decl}`"
    let existing := (httpErrorAttrExt.getState env).find? ctorName
    if existing.isSome then
      throwError "@[http_error] duplicate configuration for constructor `{armStr}` on `{decl}`"
    Lean.modifyEnv fun env =>
      httpErrorAttrExt.modifyState env fun m => m.insert ctorName info
}

meta section

private def collectErrorCtorFields (env : Lean.Environment) (ctorName : Lean.Name)
    (hasStaticMsg : Bool) : Lean.Elab.Command.CommandElabM (Array ErrorFieldInfo) := do
  let some (.ctorInfo ctorInfo) := env.find? ctorName
    | throwError "Could not find constructor {ctorName}"
  Lean.Elab.Command.liftTermElabM do
    Lean.Meta.forallTelescopeReducing ctorInfo.type fun fvars _ => do
      let mut acc : Array ErrorFieldInfo := #[]
      for fv in fvars do
        let lDecl ← fv.fvarId!.getDecl
        let fieldTy :=
          if lDecl.type.isAppOfArity ``optParam 2 then
            lDecl.type.appFn!.appArg!
          else
            lDecl.type
        if fieldTy.hasFVar then
          throwError "deriving HttpError does not support dependent fields on constructor '{shortErrorName ctorName}'"
        let isNamed := !lDecl.userName.isAnonymous && !lDecl.userName.hasMacroScopes && !lDecl.userName.isInternal
        if !isNamed then
          throwError "deriving HttpError requires named fields on constructor '{shortErrorName ctorName}' (unnamed positional fields are not supported)"
        let fieldStr := shortErrorName lDecl.userName
        if fieldStr == "error" then
          throwError "constructor '{shortErrorName ctorName}' cannot have a field named 'error' (reserved for error code)"
        if fieldStr == "message" && hasStaticMsg then
          throwError "constructor '{shortErrorName ctorName}' cannot have both a 'message' field and a static @[http_error] message"
        let typeStx ← Lean.PrettyPrinter.delab fieldTy
        let isOption := fieldTy.isAppOfArity ``Option 1
        acc := acc.push { name := lDecl.userName, typeStx, isOption }
      return acc

private def mkHttpError (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if Lean.isStructure env declName then return false
  let some (.inductInfo indInfo) := env.find? declName
    | return false
  if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
    return false

  let attrMap := httpErrorAttrExt.getState env
  let isPriv := Lean.isPrivateName declName
  let declId := Lean.mkIdent declName
  let typeNameLit := Lean.Syntax.mkStrLit (shortErrorName declName)

  let mut matchAlts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
  let mut zodVariants : Array Lean.Term := #[]
  let mut routeVariants : Array Lean.Term := #[]

  for ctorName in indInfo.ctors do
    let attrInfo := attrMap.find? ctorName |>.getD {}
    let ctorId := Lean.mkIdent ctorName
    let codeStr := shortErrorName ctorName
    let codeLit := Lean.Syntax.mkStrLit codeStr
    let statusLit := Lean.Syntax.mkNumLit (toString attrInfo.status)
    let fields ← collectErrorCtorFields env ctorName attrInfo.message.isSome

    -- Build `toResponse` match arm
    let mut patVars : Array (Lean.TSyntax `term) := #[]
    let mut fieldChunks : Array Lean.Term := #[]
    for i in [:fields.size] do
      let field := fields[i]!
      let vId := Lean.mkIdent (Lean.Name.mkSimple s!"v{i}")
      patVars := patVars.push vId
      let fieldLit := Lean.Syntax.mkStrLit (shortErrorName field.name)
      if field.isOption then
        fieldChunks := fieldChunks.push (← `(AppFrame.HTTP.HttpError.optField $fieldLit $vId))
      else
        fieldChunks := fieldChunks.push (← `([($fieldLit, Lean.toJson $vId)]))

    let fieldsExpr : Lean.Term ←
      if fieldChunks.isEmpty then
        `([])
      else
        let mut acc := fieldChunks[0]!
        for chunk in fieldChunks[1:] do
          acc ← `($acc ++ $chunk)
        pure acc

    let msgExpr : Lean.Term ← match attrInfo.message with
      | some msg =>
        let msgLit := Lean.Syntax.mkStrLit msg
        `(some $msgLit)
      | none => `(none)

    let pat ← if patVars.isEmpty then `($ctorId) else `($ctorId $patVars*)
    let alt ← `(Lean.Parser.Term.matchAltExpr|
      | $pat => AppFrame.HTTP.HttpError.jsonResponse (status := $statusLit) (code := $codeLit) (fields := $fieldsExpr) (message := $msgExpr))
    matchAlts := matchAlts.push alt

    -- Build schema variant
    let mut schemaFields : Array Lean.Term := #[← `(("error", AppFrame.Schema.SchemaExpr.literal $codeLit, false))]
    for field in fields do
      let fieldLit := Lean.Syntax.mkStrLit (shortErrorName field.name)
      let fieldTyStx := field.typeStx
      schemaFields := schemaFields.push (← `(($fieldLit, AppFrame.Schema.Schema.schema $fieldTyStx, false)))
    if attrInfo.message.isSome then
      schemaFields := schemaFields.push (← `(("message", AppFrame.Schema.SchemaExpr.string, false)))
    zodVariants := zodVariants.push (← `(AppFrame.Schema.SchemaExpr.object #[$schemaFields,*] none))

    -- Build RouteErrorVariant entry
    routeVariants := routeVariants.push (← `({ code := $codeLit, status := $statusLit }))

  let bodySchemaStx : Lean.Term ←
    if zodVariants.size == 1 then
      pure zodVariants[0]!
    else
      `(AppFrame.Schema.SchemaExpr.discriminatedUnion "error" #[$zodVariants,*])

  let cmd ← if isPriv then
    `(
      instance (priority := low) : AppFrame.HTTP.HttpError $declId where
        toResponse x := (match x with $matchAlts:matchAlt*)
        errorSpecs := #[{
          schema := AppFrame.Schema.SchemaExpr.named $typeNameLit $bodySchemaStx
          variants := #[$routeVariants,*]
        }]
    )
  else
    `(
      public instance (priority := low) : AppFrame.HTTP.HttpError $declId where
        toResponse x := (match x with $matchAlts:matchAlt*)
        errorSpecs := #[{
          schema := AppFrame.Schema.SchemaExpr.named $typeNameLit $bodySchemaStx
          variants := #[$routeVariants,*]
        }]
    )
  Lean.Elab.Command.elabCommand cmd
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``AppFrame.HTTP.HttpError mkHttpError

end AppFrame.HTTP
