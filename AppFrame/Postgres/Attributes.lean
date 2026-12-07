module

public meta import Lean
public import AppFrame.Postgres.Table

namespace AppFrame.Postgres

meta section

private initialize dbPrimaryKeyExt : Lean.EnvExtension (Lean.NameMap (Array Lean.Name)) ←
  Lean.registerEnvExtension (pure {})

/-- Return the primary-key fields declared with `@[db_primary_key (...)]` for `declName`,
or `none` when the declaration uses the default name/type-based primary-key inference. -/
public def getDbPrimaryKeyFields (env : Lean.Environment) (declName : Lean.Name) :
    Option (Array Lean.Name) :=
  (dbPrimaryKeyExt.getState env).find? declName

end

namespace Attr
syntax (name := db_primary_key) &"db_primary_key" "(" ident,+ ")" : attr
end Attr

meta section

private def ensureStructField (env : Lean.Environment) (decl : Lean.Name)
    (fieldName : Lean.Name) : Lean.CoreM Unit := do
  if !Lean.isStructure env decl then
    throwError "@[db_primary_key] can only be applied to a `structure` (`{decl}`)"
  if !(Lean.getStructureFields env decl).contains fieldName then
    throwError "@[db_primary_key] unknown field `{fieldName}` on `{decl}`"

meta initialize Lean.registerBuiltinAttribute {
  name := `db_primary_key
  descr := "Declare the primary-key fields of a `structure` for `deriving DbTable`, `deriving DbKeys`, and `deriving DbInsertable`"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    if (dbPrimaryKeyExt.getState env).find? decl |>.isSome then
      throwError "@[db_primary_key] may appear at most once on `{decl}`"
    let argStxs := stx[2].getSepArgs
    if argStxs.isEmpty then
      throwError "@[db_primary_key] requires at least one field"
    let mut parsed : Array Lean.Name := #[]
    for arg in argStxs do
      let fname := arg.getId
      ensureStructField env decl fname
      if parsed.contains fname then
        throwError "@[db_primary_key] duplicate field `{fname}` on `{decl}`"
      parsed := parsed.push fname
    Lean.modifyEnv fun env =>
      dbPrimaryKeyExt.modifyState env fun m => m.insert decl parsed
}

end

end AppFrame.Postgres
