module

public meta import Lean
public import AppFrame.Sql.Table
public meta import AppFrame.Sql.Table

namespace AppFrame.Sql

meta section

/-- Persistent compile-time metadata recorded by `deriving AppFrame.Sql.Table`. -/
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
    Lean.SimplePersistentEnvExtension (Lean.Name × DefaultSpec) (Lean.NameMap DefaultSpec) ←
  Lean.registerSimplePersistentEnvExtension {
    addImportedFn := fun entries =>
      entries.foldl (fun m arr => arr.foldl (fun m' (n, spec) => m'.insert n spec) m) {}
    addEntryFn := fun m (n, spec) => m.insert n spec
  }

private initialize dbFieldDefaultExt :
    Lean.SimplePersistentEnvExtension (Lean.Name × Array (Lean.Name × Option DefaultSpec))
      (Lean.NameMap (Array (Lean.Name × Option DefaultSpec))) ←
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

/-- Return the `DefaultSpec` declared with `@[db_default ...]` on `typeName`. -/
public def getDbTypeDefault (env : Lean.Environment) (typeName : Lean.Name) : Option DefaultSpec :=
  (dbTypeDefaultExt.getState env).find? typeName

/-- Return `true` when `n` follows the `*Id` naming convention (excluding bare `Id`). -/
public def isIdTypeName (n : Lean.Name) : Bool :=
  let s := n.getString!
  s.endsWith "Id" && s.length > 2

private partial def exprReturnType : Lean.Expr → Lean.Expr
  | .forallE _ _ body _ => exprReturnType body
  | e => e

/-- Result of resolving a default for a field: the `DefaultSpec` plus the chain of single-field
wrapper structure names encountered from outermost to innermost before the declaring type. -/
public structure ResolvedDefault where
  spec : DefaultSpec
  wrapperChain : Array Lean.Name := #[]
  deriving Repr, BEq

private partial def resolveTypeDefaultLoop (env : Lean.Environment) (typeName : Lean.Name)
    (visited : Array Lean.Name) (wrappers : Array Lean.Name) :
    Except String (Option ResolvedDefault) := do
  if visited.contains typeName then
    throw s!"cycle detected while resolving @[db_default] through `{typeName}`"
  match getDbTypeDefault env typeName with
  | some spec => return some { spec, wrapperChain := wrappers }
  | none =>
    if Lean.isStructure env typeName then
      let fields := Lean.getStructureFields env typeName
      if fields.size == 1 then
        match env.find? (typeName ++ fields[0]!) with
        | some cinfo =>
          match (exprReturnType cinfo.type).getAppFn.constName? with
          | some innerName =>
            resolveTypeDefaultLoop env innerName (visited.push typeName) (wrappers.push typeName)
          | none => return none
        | none => return none
      else
        return none
    else
      return none

/-- Resolve `@[db_default ...]` on `typeName`, unwrapping single-field wrapper structures
(e.g. `InvoiceId` → `Primitives.UuidV7`) when the outer wrapper has no explicit `@[db_default]`. -/
public def resolveTypeDefault (env : Lean.Environment) (typeName : Lean.Name) :
    Except String (Option ResolvedDefault) :=
  resolveTypeDefaultLoop env typeName #[] #[]

/-- Return the field-level `@[db_default]` override for `fieldName` on table `declName`:
`none` means no override, `some (some spec)` sets `spec`, and `some none` unsets any default. -/
public def getDbFieldDefault (env : Lean.Environment) (declName : Lean.Name)
    (fieldName : Lean.Name) : Option (Option DefaultSpec) :=
  ((dbFieldDefaultExt.getState env).find? declName).bind fun entries =>
    (entries.find? fun (f, _) => f == fieldName).map (·.2)

/-- Resolve the `DefaultSpec` for `declName.fieldName`:
- a field-level `@[db_default (field := ...)]` overrides any type-level default;
- a field-level `@[db_default (field := none)]` unsets any default;
- foreign-key columns and write guards do not inherit type-level defaults. -/
public def resolveDbDefault (env : Lean.Environment) (declName : Lean.Name)
    (fieldName : Lean.Name) (innerTypeName? : Option Lean.Name)
    (isForeignKey : Bool := false) (isWriteGuard : Bool := false) :
    Except String (Option ResolvedDefault) :=
  match getDbFieldDefault env declName fieldName with
  | some (some spec) => .ok (some { spec, wrapperChain := #[] })
  | some none => .ok none
  | none =>
    if isForeignKey || isWriteGuard then
      .ok none
    else
      match innerTypeName? with
      | some tn => resolveTypeDefault env tn
      | none => .ok none

/-- Convert a `DefaultValue` into term syntax for metaprogramming / deriving. -/
public def defaultValueToStx : DefaultValue → Lean.Elab.Command.CommandElabM (Lean.TSyntax `term)
  | .text s => `(AppFrame.Sql.DefaultValue.text $(Lean.Syntax.mkStrLit s))
  | .integer i =>
    if i >= 0 then
      `(AppFrame.Sql.DefaultValue.integer $(Lean.Syntax.mkNumLit (toString i.toNat)))
    else
      let absLit := Lean.Syntax.mkNumLit (toString (-i).toNat)
      `(AppFrame.Sql.DefaultValue.integer (-($absLit : Int)))
  | .boolean true => `(AppFrame.Sql.DefaultValue.boolean true)
  | .boolean false => `(AppFrame.Sql.DefaultValue.boolean false)
  | .now => `(AppFrame.Sql.DefaultValue.now)
  | .uuidV7 => `(AppFrame.Sql.DefaultValue.uuidV7)
  | .app decl =>
    `(AppFrame.Sql.DefaultValue.app (Lean.Name.mkSimple $(Lean.Syntax.mkStrLit decl.toString)))

/-- Convert a `DefaultBranch` into term syntax for metaprogramming / deriving. -/
public def defaultBranchToStx : DefaultBranch → Lean.Elab.Command.CommandElabM (Lean.TSyntax `term)
  | .value v => do
    let vStx ← defaultValueToStx v
    `(AppFrame.Sql.DefaultBranch.value $vStx)
  | .sql s => `(AppFrame.Sql.DefaultBranch.sql $(Lean.Syntax.mkStrLit s))

/-- Convert a `DefaultSpec` into term syntax for metaprogramming / deriving. -/
public def defaultSpecToStx : DefaultSpec → Lean.Elab.Command.CommandElabM (Lean.TSyntax `term)
  | .common v => do
    let vStx ← defaultValueToStx v
    `(AppFrame.Sql.DefaultSpec.common $vStx)
  | .byBackend branches => do
    let entries ← branches.toArray.mapM fun (id, branch) => do
      let value ← defaultBranchToStx branch
      `((AppFrame.Sql.Backend.mk $(Lean.Syntax.mkStrLit id.name), $value))
    `(AppFrame.Sql.DefaultSpec.byBackend [$[$entries],*])

/-- Convert an `Option DefaultSpec` into term syntax for metaprogramming / deriving. -/
public def optDefaultSpecToStx : Option DefaultSpec → Lean.Elab.Command.CommandElabM (Lean.TSyntax `term)
  | some s => do let sStx ← defaultSpecToStx s; `(some $sStx)
  | none => `(none)

/-- Concrete reduced view of `ColumnMeta α` for compile-time validation. -/
public structure ColumnMetaInfo where
  nullable : Bool := false
  supportsTextLiteral : Bool := false
  intLiteralBounds? : Option (Int × Int) := none
  supportsBoolLiteral : Bool := false
  supportsNowDefault : Bool := false
  supportsUuidV7Default : Bool := false
  isText : Bool := false
  isArray : Bool := false
  isComparable : Bool := false
  deriving Repr, BEq

/-- Synthesize `ColumnMeta ty` and reduce its fields for compile-time validation. -/
public def synthColumnMeta (ty : Lean.Expr) : Lean.Meta.MetaM (Option ColumnMetaInfo) := do
  let inst? ← Lean.Meta.synthInstance? (← Lean.Meta.mkAppM ``ColumnMeta #[ty])
  let some inst := inst? | return none
  let evalBool (proj : Lean.Name) : Lean.Meta.MetaM Bool := do
    let e ← Lean.Meta.mkAppOptM proj #[some ty, some inst]
    let e ← Lean.Meta.whnf e
    return e.constName? == some ``Bool.true
  let evalInt (e : Lean.Expr) : Lean.Meta.MetaM (Option Int) := do
    let e ← Lean.Meta.whnf e
    match e with
    | .app (.const ``Int.ofNat _) n =>
      let n ← Lean.Meta.whnf n
      match n with
      | .lit (.natVal k) => return some (Int.ofNat k)
      | _ => return none
    | .app (.const ``Int.negSucc _) n =>
      let n ← Lean.Meta.whnf n
      match n with
      | .lit (.natVal k) => return some (Int.negSucc k)
      | _ => return none
    | .lit (.natVal k) => return some (Int.ofNat k)
    | _ => return none
  let evalBounds : Lean.Meta.MetaM (Option (Int × Int)) := do
    let e ← Lean.Meta.mkAppOptM ``ColumnMeta.intLiteralBounds? #[some ty, some inst]
    let e ← Lean.Meta.whnf e
    if e.isAppOfArity ``Option.some 2 then
      let pair ← Lean.Meta.whnf e.appArg!
      if pair.isAppOfArity ``Prod.mk 4 then
        let args := pair.getAppArgs
        match ← evalInt args[2]!, ← evalInt args[3]! with
        | some lo, some hi => return some (lo, hi)
        | _, _ => return none
      else
        return none
    else
      return none
  return some {
    nullable := ← evalBool ``ColumnMeta.nullable
    supportsTextLiteral := ← evalBool ``ColumnMeta.supportsTextLiteral
    intLiteralBounds? := ← evalBounds
    supportsBoolLiteral := ← evalBool ``ColumnMeta.supportsBoolLiteral
    supportsNowDefault := ← evalBool ``ColumnMeta.supportsNowDefault
    supportsUuidV7Default := ← evalBool ``ColumnMeta.supportsUuidV7Default
    isText := ← evalBool ``ColumnMeta.isText
    isArray := ← evalBool ``ColumnMeta.isArray
    isComparable := ← evalBool ``ColumnMeta.isComparable
  }

end

namespace Attr
syntax (name := db_primary_key) &"db_primary_key" "(" ident,+ ")" : attr
syntax (name := db_write_guard) &"db_write_guard" "(" ident,+ ")" : attr

declare_syntax_cat dbDefaultVal
syntax ident str : dbDefaultVal
syntax ident num : dbDefaultVal
syntax ident "-" num : dbDefaultVal
syntax ident "(" "-" num ")" : dbDefaultVal
syntax ident ident : dbDefaultVal
syntax ident : dbDefaultVal

declare_syntax_cat dbDefaultBranchEntry
syntax ident ":=" dbDefaultVal : dbDefaultBranchEntry

declare_syntax_cat dbDefaultSpec
syntax dbDefaultVal : dbDefaultSpec
syntax ident "(" dbDefaultBranchEntry,* ")" : dbDefaultSpec

declare_syntax_cat dbDefaultEntry
syntax ident ":=" dbDefaultSpec : dbDefaultEntry

declare_syntax_cat dbDefaultArg
syntax dbDefaultSpec : dbDefaultArg
syntax "(" dbDefaultEntry,+ ")" : dbDefaultArg

syntax (name := db_default) &"db_default" dbDefaultArg : attr
end Attr

meta section

open Attr

private def ensureStructField (env : Lean.Environment) (decl : Lean.Name)
    (fieldName : Lean.Name) (attrLabel : String := "@[db_primary_key]") : Lean.CoreM Unit := do
  if !Lean.isStructure env decl then
    throwError "{attrLabel} can only be applied to a `structure` (`{decl}`)"
  if !(Lean.getStructureFields env decl).contains fieldName then
    throwError "{attrLabel} unknown field `{fieldName}` on `{decl}`"

private def unwrapOptionExpr (ty : Lean.Expr) : Lean.Expr × Bool :=
  if ty.isAppOfArity ``Option 1 then
    (ty.appArg!, true)
  else
    (ty, false)

/-- Resolve a backend identifier to an `AppFrame.Sql.Backend` constant and extract its name.
Uses `whnf` so both `@[expose]` imported constants (e.g. `Backend.postgres`) and same-file
definitions (e.g. `private def probe : Backend := ⟨"probe"⟩`) work without `meta`. -/
public def resolveBackendConst (attrLabel : String) (idStx : Lean.Ident) : Lean.CoreM Backend := do
  let resolvedName ← Lean.resolveGlobalConstNoOverload idStx
  let env ← Lean.getEnv
  let some cinfo := env.find? resolvedName
    | throwErrorAt idStx "{attrLabel} backend `{resolvedName}` not found"
  if !cinfo.levelParams.isEmpty then
    throwErrorAt idStx "{attrLabel} backend `{resolvedName}` must be monomorphic"
  let nameStr ← Lean.Meta.MetaM.run' do
    let expectedTy := Lean.mkConst ``AppFrame.Sql.Backend
    if !(← Lean.Meta.isDefEq cinfo.type expectedTy) then
      throwErrorAt idStx "{attrLabel} backend `{resolvedName}` has type `{cinfo.type}`, expected `AppFrame.Sql.Backend`"
    let reduced ← Lean.Meta.whnf (Lean.mkConst resolvedName)
    if !reduced.isAppOfArity ``AppFrame.Sql.Backend.mk 1 then
      throwErrorAt idStx "{attrLabel} backend `{resolvedName}` must reduce to `Backend.mk \"...\"` (if defined in another module, mark it `@[expose]`)"
    let nameExpr ← Lean.Meta.whnf reduced.appArg!
    match nameExpr with
    | .lit (.strVal s) => return s
    | _ =>
      throwErrorAt idStx "{attrLabel} backend `{resolvedName}` must have a string literal name, got `{nameExpr}`"
  if nameStr.isEmpty then
    throwErrorAt idStx "{attrLabel} backend `{resolvedName}` must not have an empty name"
  return ⟨nameStr⟩

/-- Resolve and type-check an `app <ident>` generator against `expectedTy` (`IO expectedTy`). -/
private def resolveAndCheckAppGenerator (declLabel : String) (appIdent : Lean.Ident)
    (expectedTy : Lean.Expr) : Lean.CoreM Lean.Name := do
  let resolvedName ← Lean.resolveGlobalConstNoOverload appIdent
  let env ← Lean.getEnv
  let some cinfo := env.find? resolvedName
    | throwErrorAt appIdent "@[db_default] generator `{resolvedName}` not found for {declLabel}"
  if !cinfo.levelParams.isEmpty then
    throwErrorAt appIdent "@[db_default] generator `{resolvedName}` for {declLabel} must be monomorphic (no universe parameters)"
  Lean.Meta.MetaM.run' do
    if cinfo.type.isForall then
      throwErrorAt appIdent "@[db_default] generator `{resolvedName}` for {declLabel} must be argument-free (`IO α`), got `{cinfo.type}`"
    let expectedIoTy ← Lean.Meta.mkAppM ``IO #[expectedTy]
    if !(← Lean.Meta.isDefEq cinfo.type expectedIoTy) then
      throwErrorAt appIdent "@[db_default] generator `{resolvedName}` for {declLabel} has type `{cinfo.type}`, expected `{expectedIoTy}`"
  return resolvedName

private def parseDefaultVal (declLabel : String) (expectedTy : Lean.Expr)
    (allowSql : Bool) (stx : Lean.TSyntax `dbDefaultVal) : Lean.CoreM DefaultBranch := do
  match stx with
  | `(dbDefaultVal| $kw:ident $s:str) =>
    match kw.getId.toString with
    | "literal" => return .value (.text s.getString)
    | "sql" =>
      if !allowSql then
        throwErrorAt kw "@[db_default] `sql \"...\"` is only allowed inside `byBackend (...)` for {declLabel}"
      let expr := s.getString
      if expr.trimAscii.isEmpty then
        throwErrorAt s "@[db_default] SQL expression for {declLabel} must not be empty"
      return .sql expr
    | other =>
      throwErrorAt kw "@[db_default] unknown default form `{other}` for {declLabel}"
  | `(dbDefaultVal| $kw:ident $n:num) =>
    if kw.getId.toString != "literal" then
      throwErrorAt kw "@[db_default] expected `literal` before number for {declLabel}"
    return .value (.integer (Int.ofNat n.getNat))
  | `(dbDefaultVal| $kw:ident - $n:num) =>
    if kw.getId.toString != "literal" then
      throwErrorAt kw "@[db_default] expected `literal` before negative number for {declLabel}"
    return .value (.integer (-(Int.ofNat n.getNat)))
  | `(dbDefaultVal| $kw:ident (- $n:num)) =>
    if kw.getId.toString != "literal" then
      throwErrorAt kw "@[db_default] expected `literal` before negative number for {declLabel}"
    return .value (.integer (-(Int.ofNat n.getNat)))
  | `(dbDefaultVal| $kw:ident $arg:ident) =>
    match kw.getId.toString with
    | "literal" =>
      match arg.getId.toString with
      | "true" => return .value (.boolean true)
      | "false" => return .value (.boolean false)
      | other =>
        throwErrorAt arg "@[db_default] unsupported literal `{other}` for {declLabel}; expected string, integer, `true`, or `false`"
    | "app" =>
      let resolved ← resolveAndCheckAppGenerator declLabel arg expectedTy
      return .value (.app resolved)
    | other =>
      throwErrorAt kw "@[db_default] unknown default form `{other}` for {declLabel}"
  | `(dbDefaultVal| $kw:ident) =>
    match kw.getId.toString with
    | "now" => return .value .now
    | "uuidV7" => return .value .uuidV7
    | "none" =>
      throwErrorAt kw "@[db_default] `none` is only allowed as a table field override (e.g. `field := none`), not inside a branch or type default for {declLabel}"
    | other =>
      throwErrorAt kw "@[db_default] unknown default `{other}` for {declLabel}"
  | _ =>
    throwErrorAt stx "@[db_default] invalid default value for {declLabel}"

private def parseDefaultSpec (declLabel : String) (expectedTy : Lean.Expr)
    (stx : Lean.TSyntax `dbDefaultSpec) : Lean.CoreM DefaultSpec := do
  match stx with
  | `(dbDefaultSpec| $val:dbDefaultVal) =>
    match ← parseDefaultVal declLabel expectedTy (allowSql := false) val with
    | .value dv => return .common dv
    | .sql _ => throwErrorAt stx "@[db_default] `sql` is only allowed inside `byBackend (...)` for {declLabel}"
  | `(dbDefaultSpec| $kw:ident ($entries:dbDefaultBranchEntry,*)) =>
    if kw.getId.toString != "byBackend" then
      throwErrorAt kw "@[db_default] expected `byBackend (...)` for {declLabel}"
    let elems := entries.getElems
    if elems.isEmpty then
      throwErrorAt stx "@[db_default] `byBackend (...)` for {declLabel} requires at least one backend branch"
    let mut branches : List (Backend × DefaultBranch) := []
    for entry in elems do
      match entry with
      | `(dbDefaultBranchEntry| $engStx:ident := $bval:dbDefaultVal) =>
        let id ← resolveBackendConst "@[db_default]" engStx
        let branch ← parseDefaultVal declLabel expectedTy (allowSql := true) bval
        if (branches.lookup id).isSome then
          throwErrorAt engStx "@[db_default] duplicate branch {id.displayName} for {declLabel}"
        branches := (id, branch) :: branches
      | _ =>
        throwErrorAt entry "@[db_default] invalid `byBackend` entry for {declLabel}"
    return .byBackend branches.reverse
  | _ =>
    throwErrorAt stx "@[db_default] invalid default specification for {declLabel}"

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
  descr := "Declare a semantic default on a column type (`@[db_default uuidV7]`) or on fields of a `DbTable` structure (`@[db_default (status := literal \"draft\", createdAt := now)]` or `@[db_default (field := none)]` to unset)"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    let argStx : Lean.TSyntax `dbDefaultArg := ⟨stx[1]⟩
    match argStx with
    | `(dbDefaultArg| ($entries,*)) =>
      let entryElems := entries.getElems
      if entryElems.isEmpty then
        throwError "@[db_default] requires at least one `field := <spec>` entry"
      let existing := (dbFieldDefaultExt.getState env).find? decl |>.getD #[]
      let mut parsed : Array (Lean.Name × Option DefaultSpec) := #[]
      for entry in entryElems do
        match entry with
        | `(dbDefaultEntry| $fnameStx:ident := $specStx:dbDefaultSpec) =>
          let fname := fnameStx.getId
          ensureStructField env decl fname "@[db_default]"
          if existing.any (·.1 == fname) || parsed.any (·.1 == fname) then
            throwErrorAt fnameStx "@[db_default] duplicate field `{fname}` on `{decl}`"
          match specStx with
          | `(dbDefaultSpec| $v:dbDefaultVal) =>
            match v with
            | `(dbDefaultVal| $kw:ident) =>
              if kw.getId.toString == "none" then
                parsed := parsed.push (fname, none)
                continue
            | _ => pure ()
          | _ => pure ()
          let some cinfo := env.find? (decl ++ fname)
            | throwError "@[db_default] could not find projection `{decl}.{fname}`"
          let expectedTy ← Lean.Meta.MetaM.run' do
            Lean.Meta.forallTelescopeReducing cinfo.type fun _ body => do
              let (inner, _) := unwrapOptionExpr body
              return inner
          let spec ← parseDefaultSpec s!"`{decl}.{fname}`" expectedTy specStx
          parsed := parsed.push (fname, some spec)
        | _ => throwErrorAt entry "invalid @[db_default] field entry"
      Lean.modifyEnv fun env => dbFieldDefaultExt.addEntry env (decl, parsed)
    | `(dbDefaultArg| $specStx:dbDefaultSpec) =>
      if (getDbTypeDefault env decl).isSome then
        throwError "@[db_default] type default already declared on `{decl}`"
      let expectedTy := Lean.mkConst decl
      let spec ← parseDefaultSpec s!"`{decl}`" expectedTy specStx
      Lean.modifyEnv fun env => dbTypeDefaultExt.addEntry env (decl, spec)
    | _ =>
      throwErrorAt argStx "invalid @[db_default] attribute syntax"
}

end

end AppFrame.Sql
