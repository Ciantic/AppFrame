module

private def runSuite (exeName : String) : IO Unit := do
  let child ← IO.Process.spawn {
    cmd := "lake"
    args := #["exe", exeName]
  }
  let exitCode ← child.wait
  if exitCode != 0 then
    throw <| IO.userError s!"Test suite '{exeName}' failed with exit code {exitCode}"

public def main : IO Unit := do
  for suite in ["appframe-tests", "invoicing-service-tests", "user-service-tests", "runner-tests", "permissions-tests"] do
    runSuite suite
  IO.println "All package tests passed."
