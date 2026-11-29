import UserService

def main : IO Unit := do
  let expected := "UserService ready (AppFrame)"
  if UserService.status != expected then
    throw <| IO.userError s!"FAIL [UserService.status]: expected '{expected}', got '{UserService.status}'"
  IO.println "UserService tests passed."
