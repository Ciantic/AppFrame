module

public meta import Lean
public import AppFrame.Repository.Queryable.Core
public meta import AppFrame.Repository.Queryable.Core

namespace AppFrame.Repository.Queryable

meta section

private initialize dbOrderExt : Lean.EnvExtension (Lean.NameMap (Array Lean.Name)) ←
  Lean.registerEnvExtension (pure {})

private initialize dbOrderTiebreakerExt : Lean.EnvExtension (Lean.NameMap (Array Lean.Name)) ←
  Lean.registerEnvExtension (pure {})

private initialize dbQueryOpsExt : Lean.EnvExtension (Lean.NameMap (Array (Lean.Name × Array QueryOp))) ←
  Lean.registerEnvExtension (pure {})

private initialize dbSubqueryExt : Lean.EnvExtension (Lean.NameMap String) ←
  Lean.registerEnvExtension (pure {})

private initialize dbQueryPermissionExt : Lean.EnvExtension (Lean.NameMap (Array String)) ←
  Lean.registerEnvExtension (pure {})

/-- Return the list of `@[db_order ...]` field names recorded for `declName`. -/
public def getDbOrderFields (env : Lean.Environment) (declName : Lean.Name) : Array Lean.Name :=
  (dbOrderExt.getState env).find? declName |>.getD #[]

/-- Return the optional `tiebreaker := [...]` field names recorded in `@[db_order ...]` for `declName`. -/
public def getDbOrderTiebreaker (env : Lean.Environment) (declName : Lean.Name) : Option (Array Lean.Name) :=
  (dbOrderTiebreakerExt.getState env).find? declName

/-- Return the per-field `@[db_query_ops ...]` operator lists recorded for `declName`. -/
public def getDbQueryOps (env : Lean.Environment) (declName : Lean.Name) : Array (Lean.Name × Array QueryOp) :=
  (dbQueryOpsExt.getState env).find? declName |>.getD #[]

/-- Return the normalized `@[db_subquery "..."]` SQL recorded for `declName`, if any. -/
public def getDbSubquery (env : Lean.Environment) (declName : Lean.Name) : Option String :=
  (dbSubqueryExt.getState env).find? declName

/-- Return the `@[db_query_permission ...]` overrides recorded for `declName`, if any. -/
public def getDbQueryPermissions (env : Lean.Environment) (declName : Lean.Name) : Array String :=
  (dbQueryPermissionExt.getState env).find? declName |>.getD #[]

end

namespace Attr
syntax (name := db_order) &"db_order" "(" ((&"tiebreaker" ":=" "[" ident,* "]") <|> ident),+ ")" : attr
public syntax dbQueryEntry := ident,+ ":" "(" ident,+ ")"
syntax (name := db_query_ops) &"db_query_ops" "{" dbQueryEntry,+,? "}" : attr
syntax (name := db_subquery) &"db_subquery" str : attr
syntax (name := db_query_permission) &"db_query_permission" ident ":" ident (&"and" ident ":" ident)* : attr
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
  descr := "Mark fields of a `structure` as allowed in `orderBy` (and optional `tiebreaker := [...]`) for `deriving DbQueryable`"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    if ((dbOrderExt.getState env).find? decl).isSome ||
       ((dbOrderTiebreakerExt.getState env).find? decl).isSome then
      throwError "@[db_order] may appear at most once on `{decl}`"
    let argStxs := stx[2].getSepArgs
    let mut parsed : Array Lean.Name := #[]
    let mut tiebreaker? : Option (Array Lean.Name) := none
    for item in argStxs do
      if item.isIdent then
        let fname := item.getId
        ensureStructField env decl "db_order" fname
        if parsed.contains fname then
          throwError "@[db_order] duplicate field `{fname}` on `{decl}`"
        parsed := parsed.push fname
      else
        if tiebreaker?.isSome then
          throwError "@[db_order] duplicate `tiebreaker := [...]` on `{decl}`"
        let tbArgStxs := item[3].getSepArgs
        let mut tbParsed : Array Lean.Name := #[]
        for tbArg in tbArgStxs do
          let fname := tbArg.getId
          ensureStructField env decl "db_order" fname
          if tbParsed.contains fname then
            throwError "@[db_order] duplicate tiebreaker field `{fname}` on `{decl}`"
          tbParsed := tbParsed.push fname
        tiebreaker? := some tbParsed
    Lean.modifyEnv fun env =>
      let env1 := dbOrderExt.modifyState env fun m => m.insert decl parsed
      match tiebreaker? with
      | some tb => dbOrderTiebreakerExt.modifyState env1 fun m => m.insert decl tb
      | none => env1
}

meta initialize Lean.registerBuiltinAttribute {
  name := `db_query_ops
  descr := "Declare allowed filter operators for groups of fields in `deriving DbQueryable`"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    let mut parsed := getDbQueryOps env decl
    for entry in stx[2].getSepArgs do
      let mut ops : Array QueryOp := #[]
      for opStx in entry[3].getSepArgs do
        let opStr := opStx.getId.toString
        let some op := QueryOp.fromWireName? opStr
          | throwErrorAt opStx "@[db_query_ops] unknown operator `{opStr}` on `{decl}`"
        if ops.contains op then
          throwErrorAt opStx "@[db_query_ops] duplicate operator `{opStr}` on `{decl}`"
        ops := ops.push op
      for field in entry[0].getSepArgs do
        let fieldName := field.getId
        Lean.withRef field do
          ensureStructField env decl (attrName := "db_query_ops") (fieldName := fieldName)
        if parsed.any (fun (f, _) => f == fieldName) then
          throwErrorAt field "@[db_query_ops] duplicate declaration for field `{fieldName}` on `{decl}`"
        parsed := parsed.push (fieldName, ops)
    Lean.modifyEnv fun env =>
      dbQueryOpsExt.modifyState env fun m => m.insert decl parsed
}

private partial def skipSqlTrivia : List Char → List Char
  | c :: cs =>
    if c.isWhitespace then
      skipSqlTrivia cs
    else if c == '-' && cs.head? == some '-' then
      skipLineComment cs.tail!
    else if c == '/' && cs.head? == some '*' then
      skipBlockComment cs.tail!
    else
      c :: cs
  | [] => []
where
  skipLineComment : List Char → List Char
    | '\n' :: rest => skipSqlTrivia rest
    | _ :: rest => skipLineComment rest
    | [] => []
  skipBlockComment : List Char → List Char
    | '*' :: '/' :: rest => skipSqlTrivia rest
    | _ :: rest => skipBlockComment rest
    | [] => []

private def startsWithSqlKeyword (cs : List Char) (kw : String) : Bool :=
  let kwChars := kw.toList
  let rec go : List Char → List Char → Bool
    | [], [] => true
    | [], next :: _ => next.isWhitespace || next == '('
    | k :: ks, c :: cs' => c.toUpper == k.toUpper && go ks cs'
    | _ :: _, [] => false
  go kwChars cs

private def normalizeAndValidateSubquerySql (decl : Lean.Name) (raw : String) : Lean.CoreM String := do
  let mut sql := raw.trimAscii.toString
  if sql.endsWith ";" then
    sql := (sql.dropEnd 1).toString.trimAscii.toString
  if sql.isEmpty then
    throwError "@[db_subquery] SQL on `{decl}` must not be empty"
  let headChars := skipSqlTrivia sql.toList
  let validStart :=
    headChars.head? == some '(' ||
    startsWithSqlKeyword headChars "SELECT" ||
    startsWithSqlKeyword headChars "WITH" ||
    startsWithSqlKeyword headChars "VALUES"
  if !validStart then
    throwError "@[db_subquery] SQL on `{decl}` must start with SELECT, WITH, VALUES, or '('"
  return sql

meta initialize Lean.registerBuiltinAttribute {
  name := `db_subquery
  descr := "Bind an inline SQL subquery as the FROM source for `deriving DbQueryable`"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    if !Lean.isStructure env decl then
      throwError "@[db_subquery] can only be applied to a `structure` (`{decl}`)"
    if (dbSubqueryExt.getState env).find? decl |>.isSome then
      throwError "@[db_subquery] may appear at most once on `{decl}`"
    let some rawSql := stx[1].isStrLit?
      | throwError "@[db_subquery] expected a string literal on `{decl}`"
    let sql ← normalizeAndValidateSubquerySql decl rawSql
    Lean.modifyEnv fun env =>
      dbSubqueryExt.modifyState env fun m => m.insert decl sql
}

/-- A permission literal must be lowercase `scope:action` with no whitespace, matching
`AppFrame.UserService.Permission`'s wire validation. -/
public def isValidPermissionLiteral (s : String) : Bool :=
  !s.any Char.isWhitespace &&
  s == s.toLower &&
  match s.splitOn ":" with
  | [scope, action] => !scope.isEmpty && !action.isEmpty
  | _ => false

meta initialize Lean.registerBuiltinAttribute {
  name := `db_query_permission
  descr := "Override the default `{entity}:query` permission that `queryRoute` requires for this model (e.g. `invoice:query and customer:query`), including when it is reached through an `include` relation"
  applicationTime := .afterTypeChecking
  add := fun decl stx _kind => do
    let env ← Lean.getEnv
    if !Lean.isStructure env decl then
      throwError "@[db_query_permission] can only be applied to a `structure` (`{decl}`)"
    let mut perms := (dbQueryPermissionExt.getState env).find? decl |>.getD #[]
    let mut pairs : Array (String × String) := #[(stx[1].getId.toString, stx[3].getId.toString)]
    for item in stx[4].getArgs do
      pairs := pairs.push (item[1].getId.toString, item[3].getId.toString)
    for (scope, action) in pairs do
      let perm := s!"{scope}:{action}"
      if !isValidPermissionLiteral perm then
        throwError "@[db_query_permission] invalid permission `{perm}` on `{decl}`; expected lowercase `scope:action` with no whitespace"
      if perms.contains perm then
        throwError "@[db_query_permission] duplicate permission `{perm}` on `{decl}`"
      perms := perms.push perm
    Lean.modifyEnv fun env =>
      dbQueryPermissionExt.modifyState env fun m => m.insert decl perms
}

end

end AppFrame.Repository.Queryable
