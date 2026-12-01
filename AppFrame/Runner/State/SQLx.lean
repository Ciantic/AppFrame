module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.Runner.State.Core
public import AppFrame.Runner.SQLx

namespace SQLx

/-- Deriving marker for `State.WithState S SQLx.TxNestable`. -/
public abbrev WithTxNestable (S : Type) := State.WithState S SQLx.TxNestable

end SQLx

namespace State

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
          if ← Lean.Meta.isDefEq fieldTy (Lean.mkConst ``SQLx.TxNestable) then
            return 1
          else if ← Lean.Meta.isDefEq fieldTy (Lean.mkConst ``SQLx.Pool) then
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
        `(instance : State.WithState $declId SQLx.TxNestable where
            withState s k := k s.$fieldId)
      else
        `(public instance : State.WithState $declId SQLx.TxNestable where
            withState s k := k s.$fieldId)
    else if txFields.size > 1 then
      throwError "deriving SQLx.WithTxNestable: `{declName}` has multiple `SQLx.TxNestable` fields"
    else if poolFields.size == 1 then
      let fieldId := Lean.mkIdent poolFields[0]!
      if isPriv then
        `(instance : State.WithState $declId SQLx.TxNestable where
            withState s k := SQLx.TxNestable.fromPool s.$fieldId |> k)
      else
        `(public instance : State.WithState $declId SQLx.TxNestable where
            withState s k := SQLx.TxNestable.fromPool s.$fieldId |> k)
    else if poolFields.size > 1 then
      throwError "deriving SQLx.WithTxNestable: `{declName}` has multiple `SQLx.Pool` fields"
    else
      throwError "deriving SQLx.WithTxNestable: `{declName}` has no `SQLx.TxNestable` or `SQLx.Pool` field"
  Lean.Elab.Command.elabCommand cmd
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``SQLx.WithTxNestable mkWithTxNestable

end State
