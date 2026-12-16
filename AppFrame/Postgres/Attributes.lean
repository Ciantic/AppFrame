module

public meta import Lean
public import AppFrame.Postgres.Table

namespace AppFrame.Postgres

meta section

/-- Persistent compile-time metadata recorded by `deriving AppFrame.Postgres.Table`. -/
public structure DbTableMeta where
  tableName : String
  primaryKey : List String
  writeGuards : List String
  uniqueConstraints : List (List String)
  fkColumns : List String
  deriving Repr, BEq

private initialize dbTableMetaExt :
    Lean.SimplePersistentEnvExtension (Lean.Name × DbTableMeta) (Lean.NameMap DbTableMeta) ←
  Lean.registerSimplePersistentEnvExtension {
    addImportedFn := fun entries =>
      entries.foldl (fun m arr => arr.foldl (fun m' (n, tblMeta) => m'.insert n tblMeta) m) {}
    addEntryFn := fun m (n, tblMeta) => m.insert n tblMeta
  }

public def getDbTableMeta (env : Lean.Environment) (declName : Lean.Name) : Option DbTableMeta :=
  (dbTableMetaExt.getState env).find? declName

public def registerDbTableMeta (env : Lean.Environment) (declName : Lean.Name)
    (tblMeta : DbTableMeta) : Lean.Environment :=
  dbTableMetaExt.addEntry env (declName, tblMeta)

private initialize dbPrimaryKeyExt :
    Lean.SimplePersistentEnvExtension (Lean.Name × Array Lean.Name) (Lean.NameMap (Array Lean.Name)) ←
  Lean.registerSimplePersistentEnvExtension {
    addImportedFn := fun entries =>
      entries.foldl (fun m arr => arr.foldl (fun m' (n, fs) => m'.insert n fs) m) {}
    addEntryFn := fun m (n, fs) => m.insert n fs
  }

private initialize dbWriteGuardExt :
    Lean.SimplePersistentEnvExtension (Lean.Name × Array Lean.Name) (Lean.NameMap (Array Lean.Name)) ←
  Lean.registerSimplePersistentEnvExtension {
    addImportedFn := fun entries =>
      entries.foldl (fun m arr => arr.foldl (fun m' (n, fs) => m'.insert n fs) m) {}
    addEntryFn := fun m (n, fs) => m.insert n fs
  }

private initialize dbTypeDefaultExt :
    Lean.SimplePersistentEnvExtension (Lean.Name × String) (Lean.NameMap String) ←
  Lean.registerSimplePersistentEnvExtension {
    addImportedFn := fun entries =>
      entries.foldl (fun m arr => arr.foldl (fun m' (n, sql) => m'.insert n sql) m) {}
    addEntryFn := fun m (n, sql) => m.insert n sql
  }

private initialize dbFieldDefaultExt :
    Lean.SimplePersistentEnvExtension (Lean.Name × Array (Lean.Name × Option String))
      (Lean.NameMap (Array (Lean.Name × Option String))) ←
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

/-- Return the write-guard fields declared with `@[db_write_guard (...)]` for `declName`. -/
public def getDbWriteGuardFields (env : Lean.Environment) (declName : Lean.Name) :
    Array Lean.Name :=
  (dbWriteGuardExt.getState env).find? declName |>.getD #[]

/-- Return the PostgreSQL `DEFAULT` expression declared with `@[db_default "..."]` on `typeName`. -/
public def getDbTypeDefault (env : Lean.Environment) (typeName : Lean.Name) : Option String :=
  (dbTypeDefaultExt.getState env).find? typeName

/-- Return `true` when `n` follows the `*Id` naming convention (excluding bare `Id`). -/
public def isIdTypeName (n : Lean.Name) : Bool :=
  let s := n.getString!
  s.endsWith "Id" && s.length > 2

private partial def exprReturnType : Lean.Expr → Lean.Expr
  | .forallE _ _ body _ => exprReturnType body
  | e => e

/-- Resolve `@[db_default "..."]` on `typeName`, unwrapping single-field wrapper structures
(e.g. `InvoiceId` → `Primitives.UuidV7`) when the outer wrapper has no explicit `@[db_default]`. -/
public def resolveTypeDefaultSql (env : Lean.Environment) (typeName : Lean.Name)
    (fuel : Nat := 8) : Option String :=
  match getDbTypeDefault env typeName with
  | some sql => some sql
  | none =>
    match fuel with
    | 0 => none
    | fuel' + 1 =>
      if Lean.isStructure env typeName then
        let fields := Lean.getStructureFields env typeName
        if fields.size == 1 then
          match env.find? (typeName ++ fields[0]!) with
          | some cinfo =>
            match (exprReturnType cinfo.type).getAppFn.constName? with
            | some innerName => resolveTypeDefaultSql env innerName fuel'
            | none => none
          | none => none
        else
          none
      else
        none

/-- Return the field-level `@[db_default]` override for `fieldName` on table `declName`:
`none` means no override, `some (some sql)` sets `DEFAULT sql`, and `some none` unsets any default. -/
public def getDbFieldDefault (env : Lean.Environment) (declName : Lean.Name)
    (fieldName : Lean.Name) : Option (Option String) :=
  ((dbFieldDefaultExt.getState env).find? declName).bind fun entries =>
    (entries.find? fun (f, _) => f == fieldName).map (·.2)

/-- Resolve the explicit PostgreSQL `DEFAULT` expression for `declName.fieldName`:
- a field-level `@[db_default (field := "...")]` overrides any type-level default;
- a field-level `@[db_default (field := none)]` unsets any default;
- foreign-key columns (`isForeignKey := true`) do not inherit type-level defaults. -/
public def resolveDbDefaultSql (env : Lean.Environment) (declName : Lean.Name)
    (fieldName : Lean.Name) (innerTypeName? : Option Lean.Name)
    (isForeignKey : Bool := false) : Option String :=
  match getDbFieldDefault env declName fieldName with
  | some sql? => sql?
  | none =>
    if isForeignKey then
      none
    else
      innerTypeName?.bind (resolveTypeDefaultSql env)

end

namespace Attr
syntax (name := db_primary_key) &"db_primary_key" "(" ident,+ ")" : attr
syntax (name := db_write_guard) &"db_write_guard" "(" ident,+ ")" : attr
declare_syntax_cat dbDefaultEntry
syntax ident ":=" str : dbDefaultEntry
syntax ident ":=" &"none" : dbDefaultEntry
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
    Lean.modifyEnv fun env => dbPrimaryKeyExt.addEntry env (decl, parsed)
}

meta initialize Lean.registerBuiltinAttribute {
  name := `db_write_guard
  descr := "Declare the write-guard fields of a `structure` for `DbTable`, `DbQueryable`, `DbInsertable`, `DbPatchable`, `DbMergeable`, and `DbDeleteable`"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    if (dbWriteGuardExt.getState env).find? decl |>.isSome then
      throwError "@[db_write_guard] may appear at most once on `{decl}`"
    let argStxs := stx[2].getSepArgs
    if argStxs.isEmpty then
      throwError "@[db_write_guard] requires at least one field"
    let mut parsed : Array Lean.Name := #[]
    for arg in argStxs do
      let fname := arg.getId
      ensureStructField env decl fname "@[db_write_guard]"
      if parsed.contains fname then
        throwError "@[db_write_guard] duplicate field `{fname}` on `{decl}`"
      parsed := parsed.push fname
    Lean.modifyEnv fun env => dbWriteGuardExt.addEntry env (decl, parsed)
}

meta initialize Lean.registerBuiltinAttribute {
  name := `db_default
  descr := "Declare a PostgreSQL DEFAULT expression on a column type (`@[db_default \"now()\"]`) or on fields of a `DbTable` structure (`@[db_default (field := \"'draft'\")]` or `@[db_default (field := none)]` to unset)"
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
      let mut parsed : Array (Lean.Name × Option String) := #[]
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
          parsed := parsed.push (fname, some sql)
        | `(dbDefaultEntry| $fnameStx:ident := none) =>
          let fname := fnameStx.getId
          ensureStructField env decl fname "@[db_default]"
          if existing.any (·.1 == fname) || parsed.any (·.1 == fname) then
            throwError "@[db_default] duplicate field `{fname}` on `{decl}`"
          parsed := parsed.push (fname, none)
        | _ => throwError "invalid @[db_default] field entry"
      Lean.modifyEnv fun env => dbFieldDefaultExt.addEntry env (decl, parsed)
    | _ => throwError "invalid @[db_default] syntax"
}

end

end AppFrame.Postgres
