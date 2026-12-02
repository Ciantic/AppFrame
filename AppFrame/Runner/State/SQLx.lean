module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.Runner.State.Core
public import AppFrame.Runner.SQLx

namespace AppFrame.Runner.SQLx

/-- Deriving marker for `AppFrame.Runner.State.WithState S AppFrame.Runner.SQLx.TxNestable`. -/
public abbrev WithTxNestable (S : Type) := AppFrame.Runner.State.WithState S AppFrame.Runner.SQLx.TxNestable

end AppFrame.Runner.SQLx

namespace AppFrame.Runner.State

private meta def mkWithTxNestable (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fieldNames := Lean.getStructureFields env declName
  let (txFields, poolFields) ← Lean.Elab.Command.liftTermElabM do
    let mut txFields : Array Lean.Name := #[]
    let mut poolFields : Array Lean.Name := #[]
    for fieldName in fieldNames do
      let projName := declName ++ fieldName
      if env.contains projName then
        let projInfo ← Lean.getConstInfo projName
        let kind ← Lean.Meta.forallTelescope projInfo.type fun xs fieldTy => do
          if xs.isEmpty then
            return 0
          let selfFVar := xs.back!
          if fieldTy.containsFVar selfFVar.fvarId! then
            return 0
          if ← Lean.Meta.isDefEq fieldTy (Lean.mkConst ``AppFrame.Runner.SQLx.TxNestable) then
            return 1
          else if ← Lean.Meta.isDefEq fieldTy (Lean.mkConst ``AppFrame.Runner.SQLx.Pool) then
            return 2
          else
            return 0
        if kind == 1 then
          txFields := txFields.push fieldName
        else if kind == 2 then
          poolFields := poolFields.push fieldName
    return (txFields, poolFields)
  let declId := Lean.mkIdent declName
  let isPriv := Lean.isPrivateName declName
  let cmd ←
    if txFields.size == 1 then
      let fieldId := Lean.mkIdent txFields[0]!
      if isPriv then
        `(instance : AppFrame.Runner.State.WithState $declId AppFrame.Runner.SQLx.TxNestable where
            withState s k := k s.$fieldId)
      else
        `(public instance : AppFrame.Runner.State.WithState $declId AppFrame.Runner.SQLx.TxNestable where
            withState s k := k s.$fieldId)
    else if txFields.size > 1 then
      throwError "deriving AppFrame.Runner.SQLx.WithTxNestable: `{declName}` has multiple `AppFrame.Runner.SQLx.TxNestable` fields"
    else if poolFields.size == 1 then
      let fieldId := Lean.mkIdent poolFields[0]!
      if isPriv then
        `(instance : AppFrame.Runner.State.WithState $declId AppFrame.Runner.SQLx.TxNestable where
            withState s k := AppFrame.Runner.SQLx.TxNestable.fromPool s.$fieldId |> k)
      else
        `(public instance : AppFrame.Runner.State.WithState $declId AppFrame.Runner.SQLx.TxNestable where
            withState s k := AppFrame.Runner.SQLx.TxNestable.fromPool s.$fieldId |> k)
    else if poolFields.size > 1 then
      throwError "deriving AppFrame.Runner.SQLx.WithTxNestable: `{declName}` has multiple `AppFrame.Runner.SQLx.Pool` fields"
    else
      throwError "deriving AppFrame.Runner.SQLx.WithTxNestable: `{declName}` has no `AppFrame.Runner.SQLx.TxNestable` or `AppFrame.Runner.SQLx.Pool` field"
  Lean.Elab.Command.elabCommand cmd
  if txFields.size == 1 then
    let fieldId := Lean.mkIdent txFields[0]!
    let txStateCmd ←
      if isPriv then
        `(instance : AppFrame.Runner.State.WithTxState $declId where
            withTxIf s f := AppFrame.Runner.SQLx.TxNestable.withTxIf s.$fieldId fun activeTx => f { s with $fieldId:ident := activeTx })
      else
        `(public instance : AppFrame.Runner.State.WithTxState $declId where
            withTxIf s f := AppFrame.Runner.SQLx.TxNestable.withTxIf s.$fieldId fun activeTx => f { s with $fieldId:ident := activeTx })
    Lean.Elab.Command.elabCommand txStateCmd
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``AppFrame.Runner.SQLx.WithTxNestable mkWithTxNestable

end AppFrame.Runner.State
