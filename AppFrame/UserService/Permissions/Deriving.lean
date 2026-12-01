module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.UserService.Permissions.Core

namespace AppFrame.UserService.Permissions

meta section

private def findTenantField (fields : Array Lean.Name) : Option Lean.Name :=
  if fields.any (fun f => f.toString == "tenantId") then
    fields.find? (fun f => f.toString == "tenantId")
  else
    fields.find? (fun f => f.toString == "ownerTenantId")

private def mkOwnerTenantIds (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fields := Lean.getStructureFields env declName
  let some fieldName := findTenantField fields
    | throwError "deriving AppFrame.UserService.Permissions.OwnerTenantIds requires a 'tenantId' or 'ownerTenantId' field on structure '{declName}'"
  let projName := declName ++ fieldName
  if !env.contains projName then
    throwError "Could not find projection '{projName}'"
  let projInfo ← Lean.getConstInfo projName
  Lean.Elab.Command.liftTermElabM do
    let (instType, instVal) ← Lean.Meta.forallTelescope projInfo.type fun xs fieldTy => do
      if xs.isEmpty then
        throwError "Invalid projection type for '{projName}'"
      let selfFVar := xs.back!
      let params := xs.pop
      if fieldTy.containsFVar selfFVar.fvarId! then
        throwError "deriving AppFrame.UserService.Permissions.OwnerTenantIds does not support dependent tenant field '{fieldName}'"
      let selfTy ← Lean.Meta.inferType selfFVar
      let selfSort ← Lean.Meta.inferType selfTy
      let fieldSort ← Lean.Meta.inferType fieldTy
      if !(← Lean.Meta.isDefEq selfSort (Lean.mkSort 1)) then
        throwError "deriving AppFrame.UserService.Permissions.OwnerTenantIds requires '{declName}' to be in Type"
      if !(← Lean.Meta.isDefEq fieldSort (Lean.mkSort 1)) then
        throwError "deriving AppFrame.UserService.Permissions.OwnerTenantIds requires field '{fieldName}' to be in Type"
      let tenantIdTy := Lean.mkConst ``AppFrame.UserService.TenantId
      let projExpr := Lean.mkAppN (Lean.mkConst projName (projInfo.levelParams.map Lean.Level.param)) params
      let ownerTenantIdsFn ←
        if fieldTy.isAppOfArity ``Option 1 then
          if !(← Lean.Meta.isDefEq fieldTy.appArg! tenantIdTy) then
            throwError "deriving AppFrame.UserService.Permissions.OwnerTenantIds requires field '{fieldName}' to have type 'AppFrame.UserService.TenantId' or 'Option AppFrame.UserService.TenantId', got {fieldTy}"
          Lean.Meta.withLocalDecl `x .default selfTy fun xFVar => do
            let fieldVal := Lean.mkApp projExpr xFVar
            let listVal ← Lean.Meta.mkAppM ``Option.toList #[fieldVal]
            let idsVal ← Lean.Meta.mkAppM ``OwnerTenantSet.ofList #[listVal]
            Lean.Meta.mkLambdaFVars #[xFVar] idsVal
        else if ← Lean.Meta.isDefEq fieldTy tenantIdTy then
          Lean.Meta.withLocalDecl `x .default selfTy fun xFVar => do
            let fieldVal := Lean.mkApp projExpr xFVar
            let idsVal ← Lean.Meta.mkAppM ``OwnerTenantSet.singleton #[fieldVal]
            Lean.Meta.mkLambdaFVars #[xFVar] idsVal
        else
          throwError "deriving AppFrame.UserService.Permissions.OwnerTenantIds requires field '{fieldName}' to have type 'AppFrame.UserService.TenantId' or 'Option AppFrame.UserService.TenantId', got {fieldTy}"
      let instType ← Lean.Meta.mkForallFVars params
        (Lean.mkApp (Lean.mkConst ``OwnerTenantIds) selfTy)
      let instValBody ← Lean.Meta.mkAppOptM ``OwnerTenantIds.mk #[some selfTy, some ownerTenantIdsFn]
      let instVal ← Lean.Meta.mkLambdaFVars params instValBody
      return (← Lean.instantiateMVars instType, ← Lean.instantiateMVars instVal)
    let instName := declName ++ `instOwnerTenantIds
    Lean.addAndCompile <| .defnDecl {
      name := instName
      levelParams := projInfo.levelParams
      type := instType
      value := instVal
      hints := .regular 0
      safety := .safe
    }
    Lean.setReducibilityStatus instName .reducible
    Lean.Meta.addInstance instName .global 1000
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``OwnerTenantIds mkOwnerTenantIds

end AppFrame.UserService.Permissions
