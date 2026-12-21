module

public import AppFrame.Database
public meta import Lean

namespace AppFrame

meta section
open Lean Meta

private def install (name : Name) (value : Expr) : MetaM Unit := do
  let value ← instantiateMVars value
  addAndCompile <| .defnDecl {
    name, levelParams := [], type := ← inferType value, value
    hints := .regular 0, safety := .safe }
  setReducibilityStatus name .reducible
  addInstance name .global 1000

private def deriveDatabaseState (names : Array Name) : Elab.Command.CommandElabM Bool := do
  let #[name] := names | return false
  let env ← getEnv
  unless isStructure env name do return false
  Elab.Command.liftTermElabM do
    let state := mkConst name
    let mut slots := #[]
    let mut seenSlots := #[]
    let mut services : NameMap Name := {}
    for field in getStructureFields env name do
      let info ← getConstInfo (name ++ field)
      unless info.levelParams.isEmpty && info.type.isForall && info.type.bindingDomain! == state do
        throwError "DatabaseState requires a concrete application state"
      let ty ← whnf info.type.bindingBody!
      unless ty.isAppOfArity ``Database 3 do continue
      let #[slot, backend, schemas] := ty.getAppArgs | unreachable!
      for (other, prev) in seenSlots do
        if ← isDefEq other slot then
          throwError "duplicate database slot on {prev} and {field}"
      seenSlots := seenSlots.push (slot, field)
      let mut rest := schemas
      let mut keys := #[]
      let mut heads := #[]
      repeat
        rest ← whnf rest
        if rest.isAppOf ``List.nil then break
        unless rest.isAppOf ``List.cons do
          throwError "expected a concrete service list on {field}"
        let schema ← whnf rest.getAppArgs[1]!
        let .const key _ := schema.getAppFn | throwError "expected a named opaque service schema on {field}"
        if let some prev := services.find? key then
          throwError "duplicate service {key} on {prev} and {field}"
        services := services.insert key field
        keys := keys.push (toExpr key)
        rest := rest.getAppArgs[2]!
        let mut proof ← mkAppOptM ``List.Mem.head #[none, some schema, some rest]
        for head in heads.reverse do
          proof ← mkAppM ``List.Mem.tail #[head, proof]
        let binding ← mkAppM ``DatabaseBinding.ofField #[state, schema, slot, backend, schemas, toExpr key, proof]
        install (name ++ `instBinding ++ field |>.appendIndexAfter heads.size) binding
        heads := heads.push schema
      let keyList ← mkListLit (mkConst ``Name) keys.toList
      slots := slots.push (← mkAppM ``DatabaseSlot.ofField #[state, slot, backend, schemas, keyList])
    let allSlots ← mkListLit (mkApp (mkConst ``DatabaseSlot) state) slots.toList
    install (name ++ `instDatabaseState) (← mkAppM ``DatabaseState.mk #[allSlots])
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``DatabaseState deriveDatabaseState

end AppFrame
