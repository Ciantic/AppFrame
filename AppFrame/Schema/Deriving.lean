module

public meta import Lean
public meta import Lean.Elab.Deriving.Basic
public import AppFrame.Schema.Core

namespace AppFrame.Schema.Deriving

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

private def mkSchema (declNames : Array Lean.Name) : Lean.Elab.Command.CommandElabM Bool := do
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
          instance (priority := low) : AppFrame.Schema.Schema $declId where
            schema := AppFrame.Schema.SchemaExpr.brandPrimitive $typeNameLit (AppFrame.Schema.Schema.schema $fieldTyStx)
        )
      else
        `(
          public instance (priority := low) : AppFrame.Schema.Schema $declId where
            schema := AppFrame.Schema.SchemaExpr.brandPrimitive $typeNameLit (AppFrame.Schema.Schema.schema $fieldTyStx)
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let mut fieldEntries : Array Lean.Term := #[]
      for fieldName in fields do
        let fieldTyStx ← getFieldTypeStx env declName fieldName
        let fieldNameLit := Lean.Syntax.mkStrLit (shortTypeName fieldName)
        let entry ← `(($fieldNameLit, AppFrame.Schema.Schema.schema $fieldTyStx, false))
        fieldEntries := fieldEntries.push entry
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Schema.Schema $declId where
            schema :=
              let _ : AppFrame.Schema.Schema $declId := ⟨AppFrame.Schema.SchemaExpr.recursiveRef $typeNameLit⟩
              AppFrame.Schema.SchemaExpr.named $typeNameLit (AppFrame.Schema.SchemaExpr.object #[$fieldEntries,*] none)
        )
      else
        `(
          public instance (priority := low) : AppFrame.Schema.Schema $declId where
            schema :=
              let _ : AppFrame.Schema.Schema $declId := ⟨AppFrame.Schema.SchemaExpr.recursiveRef $typeNameLit⟩
              AppFrame.Schema.SchemaExpr.named $typeNameLit (AppFrame.Schema.SchemaExpr.object #[$fieldEntries,*] none)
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
          instance (priority := low) : AppFrame.Schema.Schema $declId where
            schema := AppFrame.Schema.SchemaExpr.named $typeNameLit (AppFrame.Schema.SchemaExpr.enum #[$ctorLits,*])
        )
      else
        `(
          public instance (priority := low) : AppFrame.Schema.Schema $declId where
            schema := AppFrame.Schema.SchemaExpr.named $typeNameLit (AppFrame.Schema.SchemaExpr.enum #[$ctorLits,*])
        )
      Lean.Elab.Command.elabCommand cmd
      return true
    else
      let mut variantStxs : Array Lean.Term := #[]
      for ctorName in indInfo.ctors do
        let some (.ctorInfo ctorInfo) := env.find? ctorName
          | return false
        let ctorLit := Lean.Syntax.mkStrLit (shortTypeName ctorName)
        let kindEntry ← `(("kind", AppFrame.Schema.SchemaExpr.literal $ctorLit, false))
        if ctorInfo.numFields == 0 then
          variantStxs := variantStxs.push (← `(AppFrame.Schema.SchemaExpr.object #[$kindEntry] none))
        else
          let fieldsOpt ← Lean.Elab.Command.liftTermElabM do
            let selfInstTy ← Lean.Meta.mkAppM ``AppFrame.Schema.Schema #[Lean.mkConst declName]
            Lean.Meta.withLocalDecl `selfSchemaInst .instImplicit selfInstTy fun _ =>
              Lean.Meta.forallTelescopeReducing ctorInfo.type fun fvars _ => do
                let mut acc : Array (Lean.Name × Lean.Term) := #[]
                for fv in fvars do
                  let lDecl ← fv.fvarId!.getDecl
                  let fieldTy := lDecl.type
                  if fieldTy.hasFVar then
                    return none
                  let isNamed := !lDecl.userName.isAnonymous && !lDecl.userName.hasMacroScopes && !lDecl.userName.isInternal
                  if !isNamed || shortTypeName lDecl.userName == "kind" then
                    return none
                  let hasInst ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``AppFrame.Schema.Schema #[fieldTy])
                  if hasInst.isNone then
                    return none
                  let fieldTyStx ← Lean.PrettyPrinter.delab fieldTy
                  acc := acc.push (lDecl.userName, fieldTyStx)
                return some acc
          let some fields := fieldsOpt
            | return false
          let mut fieldEntries : Array Lean.Term := #[kindEntry]
          for (fieldName, fieldTyStx) in fields do
            let fieldNameLit := Lean.Syntax.mkStrLit (shortTypeName fieldName)
            let entry ← `(($fieldNameLit, AppFrame.Schema.Schema.schema $fieldTyStx, false))
            fieldEntries := fieldEntries.push entry
          let variant ← `(AppFrame.Schema.SchemaExpr.object #[$fieldEntries,*] none)
          variantStxs := variantStxs.push variant
      let bodyStx ←
        if variantStxs.size == 1 then
          pure variantStxs[0]!
        else
          `(AppFrame.Schema.SchemaExpr.discriminatedUnion "kind" #[$variantStxs,*])
      let cmd ← if isPriv then
        `(
          instance (priority := low) : AppFrame.Schema.Schema $declId where
            schema :=
              let _ : AppFrame.Schema.Schema $declId := ⟨AppFrame.Schema.SchemaExpr.recursiveRef $typeNameLit⟩
              AppFrame.Schema.SchemaExpr.named $typeNameLit $bodyStx
        )
      else
        `(
          public instance (priority := low) : AppFrame.Schema.Schema $declId where
            schema :=
              let _ : AppFrame.Schema.Schema $declId := ⟨AppFrame.Schema.SchemaExpr.recursiveRef $typeNameLit⟩
              AppFrame.Schema.SchemaExpr.named $typeNameLit $bodyStx
        )
      Lean.Elab.Command.elabCommand cmd
      return true
  | _ => return false

end

meta initialize
  Lean.Elab.registerDerivingHandler ``AppFrame.Schema.Schema mkSchema

end AppFrame.Schema.Deriving
