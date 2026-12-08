module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.State.Core

namespace AppFrame.State

meta section

private def hasUniqueFieldType (fields : Array (Lean.Name × Lean.ConstantInfo))
    (targetIdx : Nat) (params : Array Lean.Expr) (targetFieldTy : Lean.Expr) : Lean.MetaM Bool := do
  let mut matchesCount := 0
  for idx in [:fields.size] do
    if idx == targetIdx then
      matchesCount := matchesCount + 1
    else
      let (_, info) := fields[idx]!
      let isMatch ← Lean.Meta.forallTelescope info.type fun xs fieldTy => do
        if xs.size != params.size + 1 then
          return false
        let selfFVar := xs.back!
        if fieldTy.containsFVar selfFVar.fvarId! then
          return false
        let substFieldTy := fieldTy.replaceFVars xs.pop params
        Lean.Meta.isDefEq targetFieldTy substFieldTy
      if isMatch then
        matchesCount := matchesCount + 1
  return matchesCount == 1

private def mkFromState (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  if !Lean.isStructure env declName then return false
  let fieldNames := Lean.getStructureFields env declName
  let ctorInfo := Lean.getStructureCtor env declName
  let canBuildSetter := ctorInfo.numFields == fieldNames.size
  Lean.Elab.Command.liftTermElabM do
    let mut fields : Array (Lean.Name × Lean.ConstantInfo) := #[]
    for fieldName in fieldNames do
      let projName := declName ++ fieldName
      if env.contains projName then
        let projInfo ← Lean.getConstInfo projName
        fields := fields.push (fieldName, projInfo)
    for idx in [:fields.size] do
      let (fieldName, projInfo) := fields[idx]!
      let projName := declName ++ fieldName
      let lvls := projInfo.levelParams.map Lean.Level.param
      let maybeDecl ← Lean.Meta.forallTelescope projInfo.type fun xs fieldTy => do
        if xs.isEmpty then
          return none
        let selfFVar := xs.back!
        let params := xs.pop
        if fieldTy.containsFVar selfFVar.fvarId! then
          return none
        let selfTy ← Lean.Meta.inferType selfFVar
        let selfSort ← Lean.Meta.inferType selfTy
        let fieldSort ← Lean.Meta.inferType fieldTy
        if !(← Lean.Meta.isDefEq selfSort (Lean.mkSort 1)) then
          return none
        if !(← Lean.Meta.isDefEq fieldSort (Lean.mkSort 1)) then
          return none
        if !(← hasUniqueFieldType fields idx params fieldTy) then
          return none
        let projExpr := Lean.mkAppN (Lean.mkConst projName lvls) params
        let instType ← Lean.Meta.mkForallFVars params (Lean.mkApp2 (Lean.mkConst ``FromState) selfTy fieldTy)
        let instValBody := Lean.mkApp3 (Lean.mkConst ``FromState.mk) selfTy fieldTy projExpr
        let instVal ← Lean.Meta.mkLambdaFVars params instValBody
        let maybeSet ←
          if canBuildSetter && fields.size == ctorInfo.numFields then
            Lean.Meta.withLocalDeclD `s selfTy fun sFVar =>
              Lean.Meta.withLocalDeclD `v fieldTy fun vFVar => do
                let mut ctorArgs := params
                for j in [:fields.size] do
                  if j == idx then
                    ctorArgs := ctorArgs.push vFVar
                  else
                    let (otherField, otherInfo) := fields[j]!
                    let otherProj := Lean.mkAppN
                      (Lean.mkConst (declName ++ otherField) (otherInfo.levelParams.map Lean.Level.param))
                      params
                    ctorArgs := ctorArgs.push (Lean.mkApp otherProj sFVar)
                let ctorApp := Lean.mkAppN (Lean.mkConst ctorInfo.name lvls) ctorArgs
                let setter ← Lean.Meta.mkLambdaFVars #[sFVar, vFVar] ctorApp
                let setType ← Lean.Meta.mkForallFVars params (Lean.mkApp2 (Lean.mkConst ``SetState) selfTy fieldTy)
                let setBody := Lean.mkApp3 (Lean.mkConst ``SetState.mk) selfTy fieldTy setter
                let setVal ← Lean.Meta.mkLambdaFVars params setBody
                return some (← Lean.instantiateMVars setType, ← Lean.instantiateMVars setVal)
          else
            return none
        return some (← Lean.instantiateMVars instType, ← Lean.instantiateMVars instVal, maybeSet)
      if let some (instType, instVal, maybeSet) := maybeDecl then
        let instName := declName ++ `instFromState ++ fieldName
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
        if let some (setType, setVal) := maybeSet then
          let setInstName := declName ++ `instSetState ++ fieldName
          Lean.addAndCompile <| .defnDecl {
            name := setInstName
            levelParams := projInfo.levelParams
            type := setType
            value := setVal
            hints := .regular 0
            safety := .safe
          }
          Lean.setReducibilityStatus setInstName .reducible
          Lean.Meta.addInstance setInstName .global 1000
  return true

end

meta initialize
  Lean.Elab.registerDerivingHandler ``FromState mkFromState

end AppFrame.State
