module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.Zod.Core

namespace AppFrame.Zod.Deriving

meta section

private def shortTypeName (declName : Lean.Name) : String :=
  match declName with
  | .str _ s => s
  | _ => declName.toString

private def getFieldTypeStx (env : Lean.Environment) (declName fieldName : Lean.Name) :
    Lean.Elab.Command.CommandElabM Lean.Term := do
  let projName := declName ++ fieldName
  let some cinfo := env.find? projName
    | throwError "Could not find projection {projName}"
  Lean.Elab.Command.liftTermElabM do
    Lean.Meta.forallTelescopeReducing cinfo.type fun _ body =>
      Lean.PrettyPrinter.delab body

private def isTransparentType (env : Lean.Environment) (declName : Lean.Name) :
    Lean.Elab.Command.CommandElabM Bool := do
  if !env.contains `AppFrame.IsTransparent then
    return false
  Lean.Elab.Command.liftTermElabM do
    let inst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM `AppFrame.IsTransparent #[Lean.mkConst declName])
    return inst.isSome

private def mkZodSchema (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  let isPriv := Lean.isPrivateName declName
  let declId := Lean.mkIdent declName
  let typeNameLit := Lean.Syntax.mkStrLit (shortTypeName declName)

  if Lean.isStructure env declName then
    let fields := Lean.getStructureFields env declName
    if fields.size == 1 && (← isTransparentType env declName) then
      let fieldTyStx ← getFieldTypeStx env declName fields[0]!
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Zod.ZodSchema $declId where
            schema := AppFrame.Zod.ZodExpr.brandPrimitive $typeNameLit (AppFrame.Zod.ZodSchema.schema $fieldTyStx)
        )
      else
        `(
          public instance (priority := low) : AppFrame.Zod.ZodSchema $declId where
            schema := AppFrame.Zod.ZodExpr.brandPrimitive $typeNameLit (AppFrame.Zod.ZodSchema.schema $fieldTyStx)
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let mut fieldEntries : Array Lean.Term := #[]
      for fieldName in fields do
        let fieldTyStx ← getFieldTypeStx env declName fieldName
        let fieldNameLit := Lean.Syntax.mkStrLit (shortTypeName fieldName)
        let entry ← `(($fieldNameLit, AppFrame.Zod.ZodSchema.schema $fieldTyStx, false))
        fieldEntries := fieldEntries.push entry
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Zod.ZodSchema $declId where
            schema := AppFrame.Zod.ZodExpr.named $typeNameLit (AppFrame.Zod.ZodExpr.object #[$fieldEntries,*] none)
        )
      else
        `(
          public instance (priority := low) : AppFrame.Zod.ZodSchema $declId where
            schema := AppFrame.Zod.ZodExpr.named $typeNameLit (AppFrame.Zod.ZodExpr.object #[$fieldEntries,*] none)
        )
      Lean.Elab.Command.elabCommand cmd
      return true

  match env.find? declName with
  | some (.inductInfo indInfo) =>
    if indInfo.numParams != 0 || indInfo.numIndices != 0 || indInfo.ctors.isEmpty then
      return false
    let isNullary := indInfo.ctors.all fun ctorName =>
      match env.find? ctorName with
      | some (.ctorInfo ctorInfo) => ctorInfo.numFields == 0
      | _ => false
    if isNullary then
      let mut ctorLits : Array Lean.Term := #[]
      for ctorName in indInfo.ctors do
        ctorLits := ctorLits.push (Lean.Syntax.mkStrLit (shortTypeName ctorName))
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Zod.ZodSchema $declId where
            schema := AppFrame.Zod.ZodExpr.named $typeNameLit (AppFrame.Zod.ZodExpr.enum #[$ctorLits,*])
        )
      else
        `(
          public instance (priority := low) : AppFrame.Zod.ZodSchema $declId where
            schema := AppFrame.Zod.ZodExpr.named $typeNameLit (AppFrame.Zod.ZodExpr.enum #[$ctorLits,*])
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let mut variantStxs : Array Lean.Term := #[]
      for ctorName in indInfo.ctors do
        let some (.ctorInfo ctorInfo) := env.find? ctorName
          | return false
        let ctorLit := Lean.Syntax.mkStrLit (shortTypeName ctorName)
        if ctorInfo.numFields == 0 then
          variantStxs := variantStxs.push (← `(AppFrame.Zod.ZodExpr.literal $ctorLit))
        else
          let fieldsOpt ← Lean.Elab.Command.liftTermElabM do
            Lean.Meta.forallTelescopeReducing ctorInfo.type fun fvars _ => do
              let mut acc : Array (Lean.Name × Bool × Lean.Term) := #[]
              for fv in fvars do
                let lDecl ← fv.fvarId!.getDecl
                let fieldTy := lDecl.type
                if fieldTy.hasFVar then
                  return none
                let hasInst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``AppFrame.Zod.ZodSchema #[fieldTy])
                if hasInst.isNone then
                  return none
                let fieldTyStx ← Lean.PrettyPrinter.delab fieldTy
                let isNamed := !lDecl.userName.isAnonymous && !lDecl.userName.hasMacroScopes && !lDecl.userName.isInternal
                acc := acc.push (lDecl.userName, isNamed, fieldTyStx)
              return some acc
          let some fields := fieldsOpt
            | return false
          let allNamed := fields.all (·.2.1)
          let payloadStx ←
            if allNamed then
              let mut fieldEntries : Array Lean.Term := #[]
              for (fieldName, _, fieldTyStx) in fields do
                let fieldNameLit := Lean.Syntax.mkStrLit (shortTypeName fieldName)
                let entry ← `(($fieldNameLit, AppFrame.Zod.ZodSchema.schema $fieldTyStx, false))
                fieldEntries := fieldEntries.push entry
              `(AppFrame.Zod.ZodExpr.object #[$fieldEntries,*] none)
            else if fields.size == 1 then
              let fieldTyStx := fields[0]!.2.2
              `(AppFrame.Zod.ZodSchema.schema $fieldTyStx)
            else
              let mut elemSchemas : Array Lean.Term := #[]
              for (_, _, fieldTyStx) in fields do
                elemSchemas := elemSchemas.push (← `(AppFrame.Zod.ZodSchema.schema $fieldTyStx))
              `(AppFrame.Zod.ZodExpr.tuple #[$elemSchemas,*])
          let variant ← `(AppFrame.Zod.ZodExpr.object #[($ctorLit, $payloadStx, false)] none)
          variantStxs := variantStxs.push variant
      let bodyStx ←
        if variantStxs.size == 1 then
          pure variantStxs[0]!
        else
          `(AppFrame.Zod.ZodExpr.union #[$variantStxs,*])
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Zod.ZodSchema $declId where
            schema := AppFrame.Zod.ZodExpr.named $typeNameLit $bodyStx
        )
      else
        `(
          public instance (priority := low) : AppFrame.Zod.ZodSchema $declId where
            schema := AppFrame.Zod.ZodExpr.named $typeNameLit $bodyStx
        )
      Lean.Elab.Command.elabCommand cmd
      return true
  | _ => return false

end

meta initialize
  Lean.Elab.registerDerivingHandler ``AppFrame.Zod.ZodSchema mkZodSchema

end AppFrame.Zod.Deriving
