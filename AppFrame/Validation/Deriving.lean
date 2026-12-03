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
      let cmd ← if isPriv then
        `(
          instance : AppFrame.Validation.ValidateFields $declId where
            validateFields x := (fun v => ⟨v⟩) <$> AppFrame.Validation.validate x.$fieldId
        )
      else
        let helperId := Lean.mkIdent (`_root_ ++ declName ++ `_validateFields)
        `(
          public def $helperId (x : $declId) : AppFrame.Validation.Validate $declId :=
            (fun v => ⟨v⟩) <$> AppFrame.Validation.validate x.$fieldId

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

public def tryDeriveForwardValidatable (declName : Lean.Name) : Lean.Elab.Command.CommandElabM Unit := do
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return
  let fields := Lean.getStructureFields env declName
  if fields.size != 1 then return
  let fieldName := fields[0]!
  let hasInst ← Lean.Elab.Command.liftTermElabM (hasValidatableInstance declName fieldName)
  if !hasInst then return
  let declId := Lean.mkIdent declName
  let fieldId := Lean.mkIdent fieldName
  let cmd ← if Lean.isPrivateName declName then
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

end

meta initialize
  Lean.Elab.registerDerivingHandler ``AppFrame.Validation.ValidateFields mkValidateFields

end AppFrame.Validation.Deriving
