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

public inductive DbBackendFilter where
  | postgres
  | sqlite
  | both
  deriving BEq, Repr

public inductive DbTestBackend where
  | both
  | postgres
  | sqlite
  deriving BEq, Repr

/-- A group of related cases.

`name` is the production namespace under test (for example
`AppFrame.Repository.Insertable`). Tests registered with `@[test]` derive it from
the enclosing namespace, so moving a test module cannot silently desynchronize
it. -/
public structure TestSuite where
  name : String
  isDb : Bool := false
  backend? : Option String := none
  cases : List TestCase

/-- Fully qualified test name, used for display and substring filtering. -/
public def TestSuite.fullName (suite : TestSuite) (tc : TestCase) : String :=
  match suite.backend? with
  | some b => s!"{suite.name}[{b}].{tc.name}"
  | none => s!"{suite.name}.{tc.name}"

public structure RunOptions where
  filter? : Option String := none
  unitOnly : Bool := false
  dbOnly : Bool := false
  listOnly : Bool := false
  backend : DbBackendFilter := .both

private def parseBackendArg (raw : String) : IO DbBackendFilter :=
  match raw.toLower with
  | "postgres" => pure .postgres
  | "sqlite" => pure .sqlite
  | "both" => pure .both
  | other => throw <| IO.userError s!"Unknown --backend value '{other}'; expected postgres, sqlite, or both"

public def parseArgs (args : List String) : IO RunOptions := do
  let mut opts : RunOptions := {}
  let mut backendExplicit := false
  let mut remaining := args
  while !remaining.isEmpty do
    match remaining with
    | [] => break
    | arg :: rest =>
      remaining := rest
      match arg with
      | "--unit" => opts := { opts with unitOnly := true }
      | "--db" => opts := { opts with dbOnly := true }
      | "--list" => opts := { opts with listOnly := true }
      | "--backend" =>
        match remaining with
        | val :: rest2 =>
          remaining := rest2
          opts := { opts with backend := ← parseBackendArg val }
          backendExplicit := true
        | [] =>
          throw <| IO.userError "Missing value for --backend (expected postgres, sqlite, or both)"
      | _ =>
        if arg.startsWith "--backend=" then
          let val := (arg.drop "--backend=".length).toString
          opts := { opts with backend := ← parseBackendArg val }
          backendExplicit := true
        else if arg.startsWith "--" then
          throw <| IO.userError s!"Unknown option '{arg}'"
        else if opts.filter?.isNone then
          opts := { opts with filter? := some arg }
        else
          throw <| IO.userError s!"Unexpected extra argument '{arg}'"
  if opts.unitOnly && opts.dbOnly then
    throw <| IO.userError "Cannot specify both --unit and --db"
  if opts.unitOnly && backendExplicit then
    throw <| IO.userError "Cannot specify --backend with --unit"
  return opts

public def matchesFilter (opts : RunOptions) (fullName : String) : Bool :=
  match opts.filter? with
  | none => true
  | some f => fullName.toLower.contains f.toLower

private def includeSuite (opts : RunOptions) (suite : TestSuite) : Bool :=
  if opts.unitOnly then !suite.isDb
  else if opts.dbOnly then
    if !suite.isDb then false
    else
      match opts.backend, suite.backend? with
      | .both, _ => true
      | .postgres, some "postgres" => true
      | .sqlite, some "sqlite" => true
      | _, none => true
      | _, _ => false
  else
    if !suite.isDb then true
    else
      match opts.backend, suite.backend? with
      | .both, _ => true
      | .postgres, some "postgres" => true
      | .sqlite, some "sqlite" => true
      | _, none => true
      | _, _ => false

public def hasMatchingTests (suites : List TestSuite) (opts : RunOptions) : Bool :=
  suites.any fun suite =>
    includeSuite opts suite &&
      suite.cases.any fun tc => matchesFilter opts (suite.fullName tc)

public structure RunSummary where
  passed : Nat := 0
  failures : Array (String × String) := #[]

public def runSuitesAccum (suites : List TestSuite) (opts : RunOptions)
    (summary : RunSummary := {}) : IO RunSummary := do
  let mut passed := summary.passed
  let mut failures := summary.failures
  for suite in suites do
    if includeSuite opts suite then
      for tc in suite.cases do
        let fullName := suite.fullName tc
        if matchesFilter opts fullName then
          try
            tc.run
            IO.println s!"PASS {fullName}"
            passed := passed + 1
          catch err =>
            let msg := err.toString
            IO.println s!"FAIL {fullName}: {msg}"
            failures := failures.push (fullName, msg)
  return { passed, failures }

public def finishSummary (summary : RunSummary) : IO Unit := do
  let failed := summary.failures.size
  if summary.passed == 0 && failed == 0 then
    throw <| IO.userError "No tests matched the given filter"
  IO.println s!"Passed: {summary.passed}, Failed: {failed}"
  if failed > 0 then
    for (name, msg) in summary.failures do
      IO.eprintln s!"  {name}: {msg}"
    throw <| IO.userError s!"{failed} test(s) failed"

public def runSuites (suites : List TestSuite) (opts : RunOptions) : IO Unit := do
  if opts.listOnly then
    let mut matched : Nat := 0
    for suite in suites do
      if includeSuite opts suite then
        for tc in suite.cases do
          let fullName := suite.fullName tc
          if matchesFilter opts fullName then
            let desc := if tc.description.isEmpty then "" else s!" — {tc.description}"
            IO.println s!"{fullName}{desc}"
            matched := matched + 1
    if matched == 0 then
      throw <| IO.userError "No tests matched the given filter"
    return
  let summary ← runSuitesAccum suites opts
  finishSummary summary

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

DB tests take `(db : AppFrame.Db)` and use `@[test db]`; `#collectTests`
applies the database handle when building their closures. -/

/-- Compile-time record produced by `@[test]`. -/
private structure TestEntry where
  suite : String
  isDb : Bool
  dbBackend : DbTestBackend := .both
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
  let dbBackend : DbTestBackend ←
    if stx[2].isNone then
      pure .both
    else if !isDb then
      throwError "backend qualifier is only valid on `@[test db ...]`"
    else if stx[2][0].isIdent then
      let arg := stx[2][0].getId
      if arg == `postgres then pure .postgres
      else if arg == `sqlite then pure .sqlite
      else throwError "unknown `@[test db ...]` backend `{arg}`; expected `postgres` or `sqlite`"
    else
      throwError "malformed `@[test db ...]` backend qualifier"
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
    if stx[3].isNone then
      pure (humanize name)
    else
      match stx[3][0].isStrLit? with
      | some description => pure description
      | none => throwError "malformed `@[test]` description; expected a string literal"
  let env ← Lean.getEnv
  if (testEntriesExt.getState env).any
      (fun e => e.suite == suite && e.isDb == isDb && e.name == name) then
    throwError "duplicate test case `{suite}.{name}`"
  Lean.modifyEnv fun env =>
    testEntriesExt.addEntry env { suite, isDb, dbBackend, name, description, decl }

syntax (name := testAttr) "test" (ppSpace ident)? (ppSpace ident)? (ppSpace str)? : attr

meta initialize Lean.registerBuiltinAttribute {
  name := `testAttr
  descr := "Register a test case; `@[test db]` / `@[test db postgres]` / `@[test db sqlite]` for DB cases"
  applicationTime := .afterTypeChecking
  add := addTestEntry
}

open Lean Elab Command

/-- Emit `unitSuites`, `postgresDbSuites`, `sqliteDbSuites`, and list-only stubs
from all imported `@[test]` declarations. Run once, after the test module imports. -/
elab "#collectTests" : command => do
  let env ← getEnv
  let entries := testEntriesExt.getState env
  if entries.isEmpty then
    throwError "no `@[test]` declarations found; did `Main.lean` import the test modules?"
  let mut seen : Array (String × Bool × String) := #[]
  for entry in entries do
    let key := (entry.suite, entry.isDb, entry.name)
    if seen.contains key then
      throwError "duplicate test case `{entry.suite}.{entry.name}` \
        (isDb: {entry.isDb}) across test modules"
    seen := seen.push key
  let dbId := mkIdent `db
  let mkCase (withDb : Bool) (stub : Bool) (entry : TestEntry) : CommandElabM (TSyntax `term) := do
    let nameLit := Syntax.mkStrLit entry.name
    let descLit := Syntax.mkStrLit entry.description
    let fn := mkIdent entry.decl
    if stub then
      `(TestCase.mk $nameLit $descLit (pure ()))
    else if withDb then
      `(TestCase.mk $nameLit $descLit ($fn $dbId))
    else
      `(TestCase.mk $nameLit $descLit $fn)
  let buildSuites (filtered : Array TestEntry) (isDb : Bool) (backendName? : Option String)
      (stub : Bool) : CommandElabM (Array (TSyntax `term)) := do
    let mut namespaces : Array String := #[]
    for e in filtered do
      unless namespaces.contains e.suite do
        namespaces := namespaces.push e.suite
    let mut out : Array (TSyntax `term) := #[]
    for ns in namespaces do
      let nsEntries := filtered.filter (·.suite == ns)
      let cases ← nsEntries.mapM (mkCase isDb stub)
      let nsLit := Syntax.mkStrLit ns
      let casesTerm ← `([$cases,*])
      let suiteTerm : TSyntax `term ←
        match backendName? with
        | none => `(TestSuite.mk $nsLit false none $casesTerm)
        | some b =>
          let bLit := Syntax.mkStrLit b
          `(TestSuite.mk $nsLit true (some $bLit) $casesTerm)
      out := out.push suiteTerm
    pure out
  let unitEntries := entries.filter (!·.isDb)
  let pgEntries := entries.filter fun e => e.isDb && match e.dbBackend with | .both | .postgres => true | .sqlite => false
  let sqEntries := entries.filter fun e => e.isDb && match e.dbBackend with | .both | .sqlite => true | .postgres => false
  let unitCases ← buildSuites unitEntries false none false
  let pgCases ← buildSuites pgEntries true (some "postgres") false
  let sqCases ← buildSuites sqEntries true (some "sqlite") false
  let pgListCases ← buildSuites pgEntries true (some "postgres") true
  let sqListCases ← buildSuites sqEntries true (some "sqlite") true
  let unitSuitesId := mkIdent `unitSuites
  let pgSuitesId := mkIdent `postgresDbSuites
  let sqSuitesId := mkIdent `sqliteDbSuites
  let pgListId := mkIdent `postgresDbListSuites
  let sqListId := mkIdent `sqliteDbListSuites
  let dbTy := mkIdent `AppFrame.Db
  let pgBackend := mkIdent `AppFrame.Sql.Backend.postgres
  let sqBackend := mkIdent `AppFrame.Sql.Backend.sqlite
  elabCommand (← `(private def $unitSuitesId : List TestSuite := [$unitCases,*]))
  elabCommand (← `(private def $pgSuitesId ($dbId : $dbTy $pgBackend) : List TestSuite := [$pgCases,*]))
  elabCommand (← `(private def $sqSuitesId ($dbId : $dbTy $sqBackend) : List TestSuite := [$sqCases,*]))
  elabCommand (← `(private def $pgListId : List TestSuite := [$pgListCases,*]))
  elabCommand (← `(private def $sqListId : List TestSuite := [$sqListCases,*]))

end AppFrameTests.Harness
