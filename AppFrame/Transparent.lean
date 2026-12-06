module

public import AppFrame.Json
public import AppFrame.Schema
public meta import AppFrame.Deriving.Basic
public import AppFrame.Deriving.JsonTransparent
public meta import AppFrame.Validation.Deriving
public meta import AppFrame.Schema.Deriving

namespace AppFrame

/-- Marker typeclass indicating that a single-field wrapper structure should serialize
transparently on the wire and in PostgreSQL columns. -/
public class IsTransparent (α : Type) : Prop

/-- Marker for deriving transparent single-field wrapper instances:
`IsTransparent`, `Repr`, `BEq`, `ToJsonTransparent`/`FromJsonTransparent` (`low` priority),
branded `AppFrame.Schema.Schema` (`low` priority), forwarded `AppFrame.Validation.Validatable`
and `ToString` (when supported by the inner field), and `DecidableEq`/`Hashable` when supported. -/
public def Transparent : Unit := ()

private meta def mkTransparent (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  let env ← Lean.getEnv
  for declName in declNames do
    if !Lean.isStructure env declName then
      throwError "AppFrame.Transparent only supports single-field structures"
    let fields := Lean.getStructureFields env declName
    if fields.size != 1 then
      throwError "AppFrame.Transparent only supports single-field structures"
    let declId := Lean.mkIdent declName
    let isPriv := Lean.isPrivateName declName
    let transCmd ← if isPriv then
      `(instance : AppFrame.IsTransparent $declId where)
    else
      `(public instance : AppFrame.IsTransparent $declId where)
    Lean.Elab.Command.elabCommand transCmd
    Lean.Elab.Command.elabCommand (← `(deriving instance Repr, BEq, AppFrame.Deriving.ToJsonTransparent, AppFrame.Deriving.FromJsonTransparent, AppFrame.Schema.Schema for $declId))
    Validation.Deriving.tryDeriveForwardValidatable declName
    Deriving.tryDeriveForwardToString declName
    Deriving.tryDerive ``DecidableEq declId
    Deriving.tryDerive ``Hashable declId
  return true

meta initialize
  Lean.Elab.registerDerivingHandler ``Transparent mkTransparent

end AppFrame
