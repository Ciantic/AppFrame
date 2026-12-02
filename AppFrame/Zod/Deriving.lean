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

private def mkZodSchema (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
  if declNames.size != 1 then return false
  let declName := declNames[0]!
  let env ← Lean.getEnv
  let isPriv := Lean.isPrivateName declName
  let declId := Lean.mkIdent declName
  let typeNameLit := Lean.Syntax.mkStrLit (shortTypeName declName)

  if Lean.isStructure env declName then
    let fields := Lean.getStructureFields env declName
    if fields.size == 1 then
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
    let mut ctorLits : Array Lean.Term := #[]
    for ctorName in indInfo.ctors do
      let some (.ctorInfo ctorInfo) := env.find? ctorName
        | return false
      if ctorInfo.numFields != 0 then
        return false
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
  | _ => return false

end

meta initialize
  Lean.Elab.registerDerivingHandler ``AppFrame.Zod.ZodSchema mkZodSchema

end AppFrame.Zod.Deriving
