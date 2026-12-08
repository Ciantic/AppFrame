module

public meta import Lean
public import AppFrame.Postgres.Table

namespace AppFrame.Postgres

meta section

private initialize dbPrimaryKeyExt : Lean.EnvExtension (Lean.NameMap (Array Lean.Name)) ←
  Lean.registerEnvExtension (pure {})

private initialize dbTypeDefaultExt :
    Lean.SimplePersistentEnvExtension (Lean.Name × String) (Lean.NameMap String) ←
  Lean.registerSimplePersistentEnvExtension {
    addImportedFn := fun entries =>
      entries.foldl (fun m arr => arr.foldl (fun m' (n, sql) => m'.insert n sql) m) {}
    addEntryFn := fun m (n, sql) => m.insert n sql
  }

private initialize dbFieldDefaultExt :
    Lean.SimplePersistentEnvExtension (Lean.Name × Array (Lean.Name × String))
      (Lean.NameMap (Array (Lean.Name × String))) ←
  Lean.registerSimplePersistentEnvExtension {
    addImportedFn := fun entries =>
      entries.foldl (fun m arr =>
        arr.foldl (fun m' (n, fs) =>
          let prev := (m'.find? n).getD #[]
          m'.insert n (prev ++ fs)) m) {}
    addEntryFn := fun m (n, fs) =>
      let prev := (m.find? n).getD #[]
      m.insert n (prev ++ fs)
  }

/-- Return the primary-key fields declared with `@[db_primary_key (...)]` for `declName`,
or `none` when the declaration uses the default name/type-based primary-key inference. -/
public def getDbPrimaryKeyFields (env : Lean.Environment) (declName : Lean.Name) :
    Option (Array Lean.Name) :=
  (dbPrimaryKeyExt.getState env).find? declName

/-- Return the PostgreSQL `DEFAULT` expression declared with `@[db_default "..."]` on `typeName`. -/
public def getDbTypeDefault (env : Lean.Environment) (typeName : Lean.Name) : Option String :=
  (dbTypeDefaultExt.getState env).find? typeName

/-- Return the PostgreSQL `DEFAULT` expression declared with `@[db_default (field := "...")]`
for `fieldName` on table `declName`. -/
public def getDbFieldDefault (env : Lean.Environment) (declName : Lean.Name)
    (fieldName : Lean.Name) : Option String :=
  ((dbFieldDefaultExt.getState env).find? declName).bind fun entries =>
    (entries.find? fun (f, _) => f == fieldName).map (·.2)

/-- Resolve the explicit PostgreSQL `DEFAULT` expression for `declName.fieldName`:
a field-level `@[db_default (field := "...")]` overrides a type-level `@[db_default "..."]`. -/
public def resolveDbDefaultSql (env : Lean.Environment) (declName : Lean.Name)
    (fieldName : Lean.Name) (innerTypeName? : Option Lean.Name) : Option String :=
  match getDbFieldDefault env declName fieldName with
  | some sql => some sql
  | none => innerTypeName?.bind (getDbTypeDefault env)

end

namespace Attr
syntax (name := db_primary_key) &"db_primary_key" "(" ident,+ ")" : attr
declare_syntax_cat dbDefaultEntry
syntax ident ":=" str : dbDefaultEntry
syntax (name := db_default) &"db_default" (str <|> ("(" dbDefaultEntry,+ ")")) : attr
end Attr

meta section

open Attr

private def ensureStructField (env : Lean.Environment) (decl : Lean.Name)
    (fieldName : Lean.Name) (attrLabel : String := "@[db_primary_key]") : Lean.CoreM Unit := do
  if !Lean.isStructure env decl then
    throwError "{attrLabel} can only be applied to a `structure` (`{decl}`)"
  if !(Lean.getStructureFields env decl).contains fieldName then
    throwError "{attrLabel} unknown field `{fieldName}` on `{decl}`"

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

meta initialize Lean.registerBuiltinAttribute {
  name := `db_default
  descr := "Declare a PostgreSQL DEFAULT expression on a column type (`@[db_default \"now()\"]`) or on fields of a `DbTable` structure (`@[db_default (field := \"'draft'\")]`)"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    match stx with
    | `(attr| db_default $sqlStx:str) =>
      let sql := sqlStx.getString
      if sql.trimAscii.isEmpty then
        throwError "@[db_default] SQL expression on `{decl}` must not be empty"
      if (getDbTypeDefault env decl).isSome then
        throwError "@[db_default] type default already declared on `{decl}`"
      Lean.modifyEnv fun env => dbTypeDefaultExt.addEntry env (decl, sql)
    | `(attr| db_default ($entries:dbDefaultEntry,*)) =>
      let entryElems := entries.getElems
      if entryElems.isEmpty then
        throwError "@[db_default] requires at least one `field := \"expr\"` entry"
      let existing := (dbFieldDefaultExt.getState env).find? decl |>.getD #[]
      let mut parsed : Array (Lean.Name × String) := #[]
      for entry in entryElems do
        match entry with
        | `(dbDefaultEntry| $fnameStx:ident := $sqlStx:str) =>
          let fname := fnameStx.getId
          let sql := sqlStx.getString
          ensureStructField env decl fname "@[db_default]"
          if sql.trimAscii.isEmpty then
            throwError "@[db_default] SQL expression for `{decl}.{fname}` must not be empty"
          if existing.any (·.1 == fname) || parsed.any (·.1 == fname) then
            throwError "@[db_default] duplicate field `{fname}` on `{decl}`"
          parsed := parsed.push (fname, sql)
        | _ => throwError "invalid @[db_default] field entry"
      Lean.modifyEnv fun env => dbFieldDefaultExt.addEntry env (decl, parsed)
    | _ => throwError "invalid @[db_default] syntax"
}

end

end AppFrame.Postgres
