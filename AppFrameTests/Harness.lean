module

public import Lean.Data.Json
public meta import Lean.Elab.Command
meta import Lean

namespace AppFrameTests.Harness

/-- A single test case.

`name` is a stable lowerCamelCase identifier derived from the declaring test
function by `@[test]`; `description` is the human-readable sentence passed to
`@[test "..."]` (or a generated fallback). Keep prose in `description` so the
identifier stays safe to filter and reference. -/
public structure TestCase where
  name : String
  description : String := ""
  run : IO Unit

/-- A group of related cases.

`name` is the production namespace under test (for example
`AppFrame.Repository.Insertable`). Tests registered with `@[test]` derive it from
the enclosing namespace, so moving a test module cannot silently desynchronize
it. -/
public structure TestSuite where
  name : String
  isDb : Bool := false
  cases : List TestCase

/-- Fully qualified test name, used for display and substring filtering. -/
public def TestSuite.fullName (suite : TestSuite) (tc : TestCase) : String :=
  s!"{suite.name}.{tc.name}"

public structure RunOptions where
  filter? : Option String := none
  unitOnly : Bool := false
  dbOnly : Bool := false
  listOnly : Bool := false

public def parseArgs (args : List String) : IO RunOptions := do
  let mut opts : RunOptions := {}
  for arg in args do
    match arg with
    | "--unit" => opts := { opts with unitOnly := true }
    | "--db" => opts := { opts with dbOnly := true }
    | "--list" => opts := { opts with listOnly := true }
    | _ =>
      if arg.startsWith "--" then
        throw <| IO.userError s!"Unknown option '{arg}'"
      else if opts.filter?.isNone then
        opts := { opts with filter? := some arg }
      else
        throw <| IO.userError s!"Unexpected extra argument '{arg}'"
  if opts.unitOnly && opts.dbOnly then
    throw <| IO.userError "Cannot specify both --unit and --db"
  return opts

public def matchesFilter (opts : RunOptions) (suiteName caseName : String) : Bool :=
  match opts.filter? with
  | none => true
  | some f =>
    let full := s!"{suiteName}.{caseName}".toLower
    let needle := f.toLower
    full.contains needle

private def includeSuite (opts : RunOptions) (suite : TestSuite) : Bool :=
  if opts.unitOnly then !suite.isDb
  else if opts.dbOnly then suite.isDb
  else true

public def runSuites (suites : List TestSuite) (opts : RunOptions) : IO Unit := do
  if opts.listOnly then
    let mut matched : Nat := 0
    for suite in suites do
      if includeSuite opts suite then
        for tc in suite.cases do
          if matchesFilter opts suite.name tc.name then
            let desc := if tc.description.isEmpty then "" else s!" — {tc.description}"
            IO.println s!"{suite.fullName tc}{desc}"
            matched := matched + 1
    if matched == 0 then
      throw <| IO.userError "No tests matched the given filter"
    return
  let mut passed : Nat := 0
  let mut failures : Array (String × String) := #[]
  for suite in suites do
    if includeSuite opts suite then
      for tc in suite.cases do
        if matchesFilter opts suite.name tc.name then
          let fullName := suite.fullName tc
          try
            tc.run
            IO.println s!"PASS {fullName}"
            passed := passed + 1
          catch err =>
            let msg := err.toString
            IO.println s!"FAIL {fullName}: {msg}"
            failures := failures.push (fullName, msg)
  let failed := failures.size
  if passed == 0 && failed == 0 then
    throw <| IO.userError "No tests matched the given filter"
  IO.println s!"Passed: {passed}, Failed: {failed}"
  if failed > 0 then
    for (name, msg) in failures do
      IO.eprintln s!"  {name}: {msg}"
    throw <| IO.userError s!"{failed} test(s) failed"

public def assertTrue (label : String) (cond : Bool) : IO Unit := do
  if !cond then
    throw <| IO.userError s!"FAIL [{label}]"

public def assertEq [BEq α] [Repr α] (label : String) (actual expected : α) : IO Unit := do
  if actual != expected then
    throw <| IO.userError s!"FAIL [{label}]: expected {repr expected}, got {repr actual}"

public def assertJsonRoundtrip [Lean.ToJson α] [Lean.FromJson α] [BEq α]
    (label : String) (x : α) : IO Unit := do
  match x |> Lean.toJson |> Lean.fromJson? with
  | .ok y =>
    if y != x then
      throw <| IO.userError s!"FAIL [{label}]: JSON roundtrip mismatch"
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: JSON decode error: {err}"

public def assertThrows (label : String) (action : IO α) : IO Unit := do
  let mut threw := false
  try
    let _ ← action
  catch _ =>
    threw := true
  if !threw then
    throw <| IO.userError s!"FAIL [{label}]: expected exception"

/-! ## Test registration

Hand-maintained suite literals drift: the suite name, the case name, the
declaration name, and the runner's suite list all had to be edited together.
`@[test]` makes the declaration the single source of truth:

* the case name is the declaration name without its `test` prefix,
* the description is the string passed to `@[test "..." ...]`,
* the suite is the enclosing namespace with `AppFrameTests.` mapped to `AppFrame.`,
* `#collectTests` generates the runner's suite lists from the environment,
  so `Main.lean` no longer lists suites by hand.

DB tests take `(pool : AppFrame.SQLx.Pool)` and use `@[test db]`; `#collectTests`
applies the pool when building their closures. -/

/-- Compile-time record produced by `@[test]`. -/
private structure TestEntry where
  suite : String
  isDb : Bool
  name : String
  description : String
  decl : Lean.Name

private meta initialize testEntriesExt :
    Lean.SimplePersistentEnvExtension TestEntry (Array TestEntry) ←
  Lean.registerSimplePersistentEnvExtension {
    addImportedFn := fun entries => entries.foldl (· ++ ·) #[]
    addEntryFn := fun entries entry => entries.push entry
  }

/-- Map a test namespace to the production namespace it exercises. -/
private meta def suiteNameFromNamespace (ns : Lean.Name) : String :=
  let s := ns.toString
  let pref := "AppFrameTests."
  if s.startsWith pref then
    "AppFrame." ++ s.drop pref.length
  else
    s

/-- Test identifiers are lowerCamelCase: letters and digits only, starting lower. -/
private meta def isLowerCamelCase (s : String) : Bool :=
  match s.toList with
  | c :: rest => c.isLower && rest.all (fun c => c.isAlphanum)
  | [] => false

/-- Lowercase the first character, leaving the rest untouched. -/
private meta def lowerFirst (s : String) : String :=
  match s.toList with
  | c :: rest => String.ofList (c.toLower :: rest)
  | [] => s

/-- Test case name for a declaration: `testRouteMetadata` becomes `routeMetadata`,
so the `test` prefix stays out of displayed names while declarations keep the
conventional prefix (and avoid shadowing framework functions of the same name). -/
private meta def testCaseName (decl : Lean.Name) : String :=
  let raw := decl.components.getLast!.toString
  if raw.startsWith "test" then lowerFirst (raw.drop 4).toString else raw

/-- Split a lowerCamelCase identifier into words. -/
private meta def splitCamel (s : String) : List String := Id.run do
  let mut words : Array String := #[]
  let mut current : String := ""
  let mut prevLower := false
  for c in s.toList do
    if c.isUpper && prevLower && !current.isEmpty then
      words := words.push current
      current := ""
    current := current.push c
    prevLower := c.isLower || c.isDigit
  if !current.isEmpty then
    words := words.push current
  return words.toList

private meta def upperFirst (s : String) : String :=
  match s.toList with
  | c :: rest => String.ofList (c.toUpper :: rest)
  | [] => s

/-- Keep well-known acronyms readable in fallback descriptions. -/
private meta def displayWord (w : String) : String :=
  match w.toLower with
  | "http" => "HTTP" | "json" => "JSON" | "sdk" => "SDK" | "sql" => "SQL"
  | "sqlx" => "SQLx" | "ts" => "TS" | "api" => "API" | "dto" => "DTO"
  | "pkv" => "PKV" | "uuid" => "UUID" | "id" => "ID" | "ids" => "IDs"
  | "db" => "DB" | "ffi" => "FFI"
  | other => other

/-- Describe a camelCase identifier as a short sentence, used when a test does
not pass an explicit description. -/
private meta def humanize (s : String) : String :=
  let words := s |> splitCamel |>.map displayWord
  let joined := words |> String.intercalate " " |> upperFirst
  if joined.isEmpty then s else joined ++ "."

private meta def addTestEntry (decl : Lean.Name) (stx : Lean.Syntax)
    (_kind : Lean.AttributeKind) : Lean.AttrM Unit := do
  let isDb : Bool ←
    if stx[1].isNone then
      pure false
    else if stx[1][0].isIdent then
      let arg := stx[1][0].getId
      if arg == `db then pure true
      else throwError "unknown `@[test ...]` argument `{arg}`; expected `db`"
    else
      throwError "malformed `@[test]` attribute"
  if Lean.isPrivateName decl then
    throwError "test case `{decl}` must be `public` so `#collectTests` can reference it"
  let ns ← Lean.getCurrNamespace
  let suite := suiteNameFromNamespace ns
  let name := testCaseName decl
  let raw := decl.components.getLast!.toString
  unless raw.startsWith "test" && isLowerCamelCase name do
    throwError "test case `{decl}` must be named `test` plus lowerCamelCase \
      (for example `testRouteMetadata`); got `{raw}`"
  let description ←
    if stx[2].isNone then
      pure (humanize name)
    else
      match stx[2][0].isStrLit? with
      | some description => pure description
      | none => throwError "malformed `@[test]` description; expected a string literal"
  let env ← Lean.getEnv
  if (testEntriesExt.getState env).any
      (fun e => e.suite == suite && e.isDb == isDb && e.name == name) then
    throwError "duplicate test case `{suite}.{name}`"
  Lean.modifyEnv fun env =>
    testEntriesExt.addEntry env { suite, isDb, name, description, decl }

syntax (name := testAttr) "test" (ppSpace ident)? (ppSpace str)? : attr

meta initialize Lean.registerBuiltinAttribute {
  name := `testAttr
  descr := "Register a test case; `@[test db]` for a case taking a `SQLx.Pool`"
  applicationTime := .afterTypeChecking
  add := addTestEntry
}

open Lean Elab Command

/-- Emit the `unitSuites` and `dbSuites pool` definitions from all imported
`@[test]` declarations. Run once, after the test module imports. -/
elab "#collectTests" : command => do
  let env ← getEnv
  let entries := testEntriesExt.getState env
  if entries.isEmpty then
    throwError "no `@[test]` declarations found; did `Main.lean` import the test modules?"
  -- Re-check duplicates across all imported modules; the attribute can only see
  -- the entries in its own import environment, so sibling modules need this pass.
  let mut seen : Array (String × Bool × String) := #[]
  for entry in entries do
    let key := (entry.suite, entry.isDb, entry.name)
    if seen.contains key then
      throwError "duplicate test case `{entry.suite}.{entry.name}` \
        (isDb: {entry.isDb}) across test modules"
    seen := seen.push key
  let mut keys : Array (String × Bool) := #[]
  for entry in entries do
    unless keys.contains (entry.suite, entry.isDb) do
      keys := keys.push (entry.suite, entry.isDb)
  -- Build generated names with `mkIdent` so they resolve unhygienically in the
  -- calling module (`Main.lean` refers to them by their plain names).
  let poolId := mkIdent `pool
  let mkCase (withPool : Bool) (entry : TestEntry) : CommandElabM (TSyntax `term) := do
    let nameLit := Syntax.mkStrLit entry.name
    let descLit := Syntax.mkStrLit entry.description
    let fn := mkIdent entry.decl
    if withPool then
      `(TestCase.mk $nameLit $descLit ($fn $poolId))
    else
      `(TestCase.mk $nameLit $descLit $fn)
  let mut unitCases : Array (TSyntax `term) := #[]
  let mut dbCases : Array (TSyntax `term) := #[]
  for (ns, isDb) in keys do
    let entries := entries.filter fun e => e.suite == ns && e.isDb == isDb
    let cases ← entries.mapM (mkCase isDb)
    let nsLit := Syntax.mkStrLit ns
    let casesTerm ← `([$cases,*])
    let suiteTerm : TSyntax `term ←
      if isDb then `(TestSuite.mk $nsLit true $casesTerm)
      else `(TestSuite.mk $nsLit false $casesTerm)
    if isDb then
      dbCases := dbCases.push suiteTerm
    else
      unitCases := unitCases.push suiteTerm
  let unitSuitesId := mkIdent `unitSuites
  let dbSuitesId := mkIdent `dbSuites
  let poolTy := mkIdent `AppFrame.SQLx.Pool
  elabCommand (← `(private def $unitSuitesId : List TestSuite := [$unitCases,*]))
  elabCommand (← `(private def $dbSuitesId ($poolId : $poolTy) :
      List TestSuite := [$dbCases,*]))

end AppFrameTests.Harness
