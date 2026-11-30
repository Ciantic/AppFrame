module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic

namespace Common.Deriving

public meta def tryDeriveDecidableEq (declId : Lean.Ident) : Lean.Elab.Command.CommandElabM Unit := do
  let savedEnv ← Lean.getEnv
  let savedMsgs ← modifyGet fun s => (s.messages, { s with messages := {} })
  try
    Lean.Elab.Command.elabCommand (← `(deriving instance DecidableEq for $declId))
    let msgs ← get >>= fun s => pure s.messages
    if msgs.hasErrors then
      Lean.setEnv savedEnv
      modify fun s => { s with messages := savedMsgs }
    else
      modify fun s => { s with messages := savedMsgs ++ msgs }
  catch _ =>
    Lean.setEnv savedEnv
    modify fun s => { s with messages := savedMsgs }

end Common.Deriving
