module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic

namespace AppFrame.Deriving

public meta def tryDerive (className : Lean.Name) (declId : Lean.Ident) : Lean.Elab.Command.CommandElabM Unit := do
  let savedEnv ← Lean.getEnv
  let savedMsgs ← modifyGet fun s => (s.messages, { s with messages := {} })
  try
    let classId := Lean.mkIdent className
    Lean.Elab.Command.elabCommand (← `(deriving instance $classId:ident for $declId))
    let msgs ← get >>= fun s => pure s.messages
    if msgs.hasErrors then
      Lean.setEnv savedEnv
      modify fun s => { s with messages := savedMsgs }
    else
      modify fun s => { s with messages := savedMsgs ++ msgs }
  catch _ =>
    Lean.setEnv savedEnv
    modify fun s => { s with messages := savedMsgs }

private meta def hasToStringInstance (declName fieldName : Lean.Name) : Lean.Meta.MetaM Bool := do
  Lean.Meta.withLocalDeclD `x (Lean.mkConst declName) fun xFVar => do
    let proj ← Lean.Meta.mkProjection xFVar fieldName
    let fieldType ← Lean.Meta.inferType proj
    let target ← Lean.Meta.mkAppM ``ToString #[fieldType]
    return (← Lean.Meta.synthInstance? target).isSome

public meta def tryDeriveForwardToString (declName : Lean.Name) : Lean.Elab.Command.CommandElabM Unit := do
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return
  let fields := Lean.getStructureFields env declName
  if fields.size != 1 then return
  let fieldName := fields[0]!
  let hasInst ← Lean.Elab.Command.liftTermElabM (hasToStringInstance declName fieldName)
  if !hasInst then return
  let declId := Lean.mkIdent declName
  let fieldId := Lean.mkIdent fieldName
  let cmd ← if Lean.isPrivateName declName then
    `(
      instance (priority := low) : ToString $declId where
        toString x := toString x.$fieldId
    )
  else
    `(
      public instance (priority := low) : ToString $declId where
        toString x := toString x.$fieldId
    )
  Lean.Elab.Command.elabCommand cmd

end AppFrame.Deriving
