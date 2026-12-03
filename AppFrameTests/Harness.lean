module

public import Lean.Data.Json

namespace AppFrameTests.Harness

public structure TestCase where
  name : String
  run : IO Unit

public structure TestSuite where
  name : String
  isDb : Bool := false
  cases : List TestCase

public structure RunOptions where
  filter? : Option String := none
  unitOnly : Bool := false
  dbOnly : Bool := false

public def parseArgs (args : List String) : IO RunOptions := do
  let mut opts : RunOptions := {}
  for arg in args do
    match arg with
    | "--unit" => opts := { opts with unitOnly := true }
    | "--db" => opts := { opts with dbOnly := true }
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

public def runSuites (suites : List TestSuite) (opts : RunOptions) : IO Unit := do
  let mut passed : Nat := 0
  let mut failures : Array (String × String) := #[]
  for suite in suites do
    let includeSuite :=
      if opts.unitOnly then !suite.isDb
      else if opts.dbOnly then suite.isDb
      else true
    if includeSuite then
      for tc in suite.cases do
        if matchesFilter opts suite.name tc.name then
          let fullName := s!"{suite.name}.{tc.name}"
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

end AppFrameTests.Harness
