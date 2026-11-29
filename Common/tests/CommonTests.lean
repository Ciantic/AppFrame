import Common

def main : IO Unit := do
  if Common.appName != "AppFrame" then
    throw <| IO.userError s!"FAIL [Common.appName]: expected 'AppFrame', got '{Common.appName}'"
  IO.println "Common tests passed."
