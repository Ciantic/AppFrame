module

public meta import Lean
public import AppFrame.Repository.Queryable.Core
public meta import AppFrame.Repository.Queryable.Core

namespace AppFrame.Repository.Queryable

meta section

private initialize dbOrderExt : Lean.EnvExtension (Lean.NameMap (Array Lean.Name)) ←
  Lean.registerEnvExtension (pure {})

private initialize dbQueryOpsExt : Lean.EnvExtension (Lean.NameMap (Array (Lean.Name × Array QueryOp))) ←
  Lean.registerEnvExtension (pure {})

/-- Return the list of `@[db_order ...]` field names recorded for `declName`. -/
public def getDbOrderFields (env : Lean.Environment) (declName : Lean.Name) : Array Lean.Name :=
  (dbOrderExt.getState env).find? declName |>.getD #[]

/-- Return the per-field `@[db_query_ops ...]` operator lists recorded for `declName`. -/
public def getDbQueryOps (env : Lean.Environment) (declName : Lean.Name) : Array (Lean.Name × Array QueryOp) :=
  (dbQueryOpsExt.getState env).find? declName |>.getD #[]

end

namespace Attr
syntax (name := db_order) &"db_order" "(" ident,+ ")" : attr
syntax (name := db_query_ops) &"db_query_ops" ident "(" ident,+ ")" : attr
end Attr

meta section

private def ensureStructField (env : Lean.Environment) (decl : Lean.Name)
    (attrName : String) (fieldName : Lean.Name) : Lean.CoreM Unit := do
  if !Lean.isStructure env decl then
    throwError "@[{attrName}] can only be applied to a `structure` (`{decl}`)"
  let fields := Lean.getStructureFields env decl
  if !(fields.contains fieldName) then
    throwError "@[{attrName}] unknown field `{fieldName}` on `{decl}`"

meta initialize Lean.registerBuiltinAttribute {
  name := `db_order
  descr := "Mark fields of a `structure` as allowed in `orderBy` for `deriving DbQueryable`"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    let existing := (dbOrderExt.getState env).find? decl |>.getD #[]
    if !existing.isEmpty then
      throwError "@[db_order] may appear at most once on `{decl}`"
    let argStxs := stx[2].getSepArgs
    let mut parsed : Array Lean.Name := #[]
    for arg in argStxs do
      let fname := arg.getId
      ensureStructField env decl "db_order" fname
      if parsed.contains fname then
        throwError "@[db_order] duplicate field `{fname}` on `{decl}`"
      parsed := parsed.push fname
    Lean.modifyEnv fun env =>
      dbOrderExt.modifyState env fun m => m.insert decl parsed
}

meta initialize Lean.registerBuiltinAttribute {
  name := `db_query_ops
  descr := "Declare allowed `QueryOp` filter operators for a `structure` field in `deriving DbQueryable`"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    let fieldName := stx[1].getId
    ensureStructField env decl "db_query_ops" fieldName
    let existing := (dbQueryOpsExt.getState env).find? decl |>.getD #[]
    if existing.any (fun (f, _) => f == fieldName) then
      throwError "@[db_query_ops] duplicate declaration for field `{fieldName}` on `{decl}`"
    let opStxs := stx[3].getSepArgs
    if opStxs.isEmpty then
      throwError "@[db_query_ops] operator list for `{fieldName}` must not be empty"
    let mut ops : Array QueryOp := #[]
    for opStx in opStxs do
      let opStr := opStx.getId.toString
      let some op := QueryOp.fromWireName? opStr
        | throwError "@[db_query_ops] unknown operator `{opStr}` on `{decl}.{fieldName}`"
      if ops.contains op then
        throwError "@[db_query_ops] duplicate operator `{opStr}` on `{decl}.{fieldName}`"
      ops := ops.push op
    Lean.modifyEnv fun env =>
      dbQueryOpsExt.modifyState env fun m => m.insert decl (existing.push (fieldName, ops))
}

end

end AppFrame.Repository.Queryable
