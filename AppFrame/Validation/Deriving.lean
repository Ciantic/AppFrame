module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.Validation

namespace AppFrame.Validation.Deriving

meta section

private def hasValidatableInstance (declName fieldName : Lean.Name) : Lean.Meta.MetaM Bool := do
  Lean.Meta.withLocalDeclD `x (Lean.mkConst declName) fun xFVar => do
    let proj ← Lean.Meta.mkProjection xFVar fieldName
    let fieldType ← Lean.Meta.inferType proj
    let target ← Lean.Meta.mkAppM ``AppFrame.Validation.Validatable #[fieldType]
    return (← Lean.Meta.synthInstance? target).isSome

private def mkValidateFields (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  let declId := Lean.mkIdent declName

  let isPriv := Lean.isPrivateName declName
  if fields.size == 0 then
    let cmd ← if isPriv then
      `(
        instance : AppFrame.Validation.ValidateFields $declId where
          validateFields x := pure x
      )
    else
      `(
        public instance : AppFrame.Validation.ValidateFields $declId where
          validateFields x := pure x
      )
    Lean.Elab.Command.elabCommand cmd
    return true

  if fields.size == 1 then
    let fieldName := fields[0]!
    let hasInst ← Lean.Elab.Command.liftTermElabM (hasValidatableInstance declName fieldName)
    if hasInst then
      let fieldId := Lean.mkIdent fieldName
      let fieldStr := Lean.Syntax.mkStrLit fieldName.toString
      let cmd ← if isPriv then
        `(
          instance : AppFrame.Validation.ValidateFields $declId where
            validateFields x := (fun v => ⟨v⟩) <$> AppFrame.Validation.field $fieldStr (AppFrame.Validation.validate x.$fieldId)
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_validateFields)
        `(
          public def $helperId (x : $declId) : AppFrame.Validation.Validate $declId :=
            (fun v => ⟨v⟩) <$> AppFrame.Validation.field $fieldStr (AppFrame.Validation.validate x.$fieldId)

          public instance : AppFrame.Validation.ValidateFields $declId where
            validateFields := $helperId
        )
      Lean.Elab.Command.elabCommand cmd
    else
      let cmd ← if isPriv then
        `(
          instance : AppFrame.Validation.ValidateFields $declId where
            validateFields x := pure x
        )
      else
        `(
          public instance : AppFrame.Validation.ValidateFields $declId where
            validateFields x := pure x
        )
      Lean.Elab.Command.elabCommand cmd
    return true

  let ctorInfo := Lean.getStructureCtor env declName
  let ctorId := Lean.mkIdent ctorInfo.name
  let mut fieldExprs : Array (Lean.TSyntax `term) := #[]
  for fieldName in fields do
    let hasInst ← Lean.Elab.Command.liftTermElabM (hasValidatableInstance declName fieldName)
    let fieldId := Lean.mkIdent fieldName
    let expr ←
      if hasInst then
        let fieldStr := Lean.Syntax.mkStrLit fieldName.toString
        `(AppFrame.Validation.field $fieldStr (AppFrame.Validation.validate x.$fieldId))
      else
        `(pure x.$fieldId)
    fieldExprs := fieldExprs.push expr

  let mut body ← `($ctorId <$> $(fieldExprs[0]!))
  for expr in fieldExprs[1:] do
    body ← `($body <*> $expr)

  let cmd ← if isPriv then
    `(
      instance : AppFrame.Validation.ValidateFields $declId where
        validateFields x := $body
    )
  else
    `(
      public instance : AppFrame.Validation.ValidateFields $declId where
        validateFields x := $body
    )
  Lean.Elab.Command.elabCommand cmd
  return true

private def shortName (declName : Lean.Name) : String :=
  match declName with
  | .str _ s => s
  | _ => declName.toString

public def tryDeriveForwardValidatable (declName : Lean.Name) : Lean.Elab.Command.CommandElabM Unit := do
  let env ← Lean.getEnv
  let declId := Lean.mkIdent declName
  let isPriv := Lean.isPrivateName declName
  if Lean.isStructure env declName then
    let fields := Lean.getStructureFields env declName
    if fields.size != 1 then return
    let fieldName := fields[0]!
    let hasInst ← Lean.Elab.Command.liftTermElabM (hasValidatableInstance declName fieldName)
    if !hasInst then return
    let fieldId := Lean.mkIdent fieldName
    let cmd ← if isPriv then
      `(
        instance (priority := low) : AppFrame.Validation.Validatable $declId where
          validate x := (fun v => ⟨v⟩) <$> AppFrame.Validation.validate x.$fieldId
      )
    else
      `(
        public instance (priority := low) : AppFrame.Validation.Validatable $declId where
          validate x := (fun v => ⟨v⟩) <$> AppFrame.Validation.validate x.$fieldId
      )
    Lean.Elab.Command.elabCommand cmd
    return

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
      return
    let mut ctorPlans : Array (Lean.Name × Array (Lean.Name × Bool × Bool)) := #[]
    let mut anyValidatable := false
    for ctorName in indInfo.ctors do
      let some (.ctorInfo ctorInfo) := env.find? ctorName
        | return
      let fieldsOpt ← Lean.Elab.Command.liftTermElabM do
        Lean.Meta.forallTelescopeReducing ctorInfo.type fun fvars _ => do
          let mut acc : Array (Lean.Name × Bool × Bool) := #[]
          for fv in fvars do
            let lDecl ← fv.fvarId!.getDecl
            let fieldTy := lDecl.type
            if fieldTy.hasFVar then
              return none
            let hasInst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``AppFrame.Validation.Validatable #[fieldTy])
            let isNamed := !lDecl.userName.isAnonymous && !lDecl.userName.hasMacroScopes && !lDecl.userName.isInternal
            acc := acc.push (lDecl.userName, isNamed, hasInst.isSome)
          return some acc
      let some fields := fieldsOpt
        | return
      if fields.any (·.2.2) then
        anyValidatable := true
      ctorPlans := ctorPlans.push (ctorName, fields)

    if !anyValidatable then return

    let mut alts : Array (Lean.TSyntax ``Lean.Parser.Term.matchAlt) := #[]
    for (ctorName, fields) in ctorPlans do
      let ctorId := Lean.mkIdent ctorName
      if fields.isEmpty then
        let alt ← `(Lean.Parser.Term.matchAltExpr| | $ctorId => pure $ctorId)
        alts := alts.push alt
      else
        let mut patVars : Array (Lean.TSyntax `term) := #[]
        for i in [:fields.size] do
          patVars := patVars.push (Lean.mkIdent (Lean.Name.mkSimple s!"v{i}"))
        let pat ← `($ctorId $patVars*)
        if !fields.any (·.2.2) then
          let alt ← `(Lean.Parser.Term.matchAltExpr| | $pat => pure ($ctorId $patVars*))
          alts := alts.push alt
        else
          let allNamed := fields.all (·.2.1)
          let mut fieldExprs : Array (Lean.TSyntax `term) := #[]
          for i in [:fields.size] do
            let (fieldName, _, hasInst) := fields[i]!
            let vId := patVars[i]!
            let expr ←
              if !hasInst then
                `(pure $vId)
              else if allNamed then
                let fieldStr := Lean.Syntax.mkStrLit (shortName fieldName)
                `(AppFrame.Validation.field $fieldStr (AppFrame.Validation.validate $vId))
              else if fields.size == 1 then
                `(AppFrame.Validation.validate $vId)
              else
                let idxStr := Lean.Syntax.mkStrLit s!"[{i}]"
                `(AppFrame.Validation.field $idxStr (AppFrame.Validation.validate $vId))
            fieldExprs := fieldExprs.push expr
          let mut body ← `($ctorId <$> $(fieldExprs[0]!))
          for expr in fieldExprs[1:] do
            body ← `($body <*> $expr)
          let ctorStr := Lean.Syntax.mkStrLit (shortName ctorName)
          let wrappedBody ←
            if allNamed then
              pure body
            else
              `(AppFrame.Validation.field $ctorStr $body)
          let alt ← `(Lean.Parser.Term.matchAltExpr| | $pat => $wrappedBody)
          alts := alts.push alt

    let cmd ← if isPriv then
      `(
        instance (priority := low) : AppFrame.Validation.Validatable $declId where
          validate x := match x with $alts:matchAlt*
      )
    else
      let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_validate)
      `(
        public def $helperId (x : $declId) : AppFrame.Validation.Validate $declId :=
          match x with $alts:matchAlt*

        public instance (priority := low) : AppFrame.Validation.Validatable $declId where
          validate := $helperId
      )
    Lean.Elab.Command.elabCommand cmd
  | _ => return

end

meta initialize
  Lean.Elab.registerDerivingHandler ``AppFrame.Validation.ValidateFields mkValidateFields

end AppFrame.Validation.Deriving
