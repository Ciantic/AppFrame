module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.Runner.State.Core
public import AppFrame.Runner.SQLx

namespace AppFrame.Runner.State

private meta def mkWithTxState (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fieldNames := Lean.getStructureFields env declName
  let txFields ← Lean.Elab.Command.liftTermElabM do
    let mut txFields : Array Lean.Name := #[]
    for fieldName in fieldNames do
      let projName := declName ++ fieldName
      if env.contains projName then
        let projInfo ← Lean.getConstInfo projName
        let isTxField ← Lean.Meta.forallTelescope projInfo.type fun xs fieldTy => do
          if xs.isEmpty then
            return false
          let selfFVar := xs.back!
          if fieldTy.containsFVar selfFVar.fvarId! then
            return false
          Lean.Meta.isDefEq fieldTy (Lean.mkConst ``AppFrame.Runner.SQLx.TxNestable)
        if isTxField then
          txFields := txFields.push fieldName
    return txFields
  if txFields.size > 1 then
    throwError "deriving AppFrame.Runner.State.WithTxState: `{declName}` has multiple `AppFrame.Runner.SQLx.TxNestable` fields"
  if txFields.isEmpty then
    throwError "deriving AppFrame.Runner.State.WithTxState: `{declName}` has no `AppFrame.Runner.SQLx.TxNestable` field"
  let declId := Lean.mkIdent declName
  let fieldId := Lean.mkIdent txFields[0]!
  let isPriv := Lean.isPrivateName declName
  let cmd ←
    if isPriv then
      `(instance : AppFrame.Runner.State.WithTxState $declId where
          withTxIf s f := AppFrame.Runner.SQLx.TxNestable.withTxIf s.$fieldId fun activeTx => f { s with $fieldId:ident := activeTx })
    else
      `(public instance : AppFrame.Runner.State.WithTxState $declId where
          withTxIf s f := AppFrame.Runner.SQLx.TxNestable.withTxIf s.$fieldId fun activeTx => f { s with $fieldId:ident := activeTx })
  Lean.Elab.Command.elabCommand cmd
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``AppFrame.Runner.State.WithTxState mkWithTxState

end AppFrame.Runner.State
