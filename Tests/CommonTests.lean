import Common

def main : IO Unit := do
  if Common.appName != "AppFrame" then
    throw <| IO.userError s!"FAIL [Common.appName]: expected 'AppFrame', got '{Common.appName}'"
  let uuid : Common.Uuid := { value := "01950000-0000-7000-8000-000000000001" }
  let email : Common.EmailAddress := { value := "billing@example.com" }
  let lang : Common.LanguageCode := { value := "en" }
  if uuid != { value := "01950000-0000-7000-8000-000000000001" } then
    throw <| IO.userError "FAIL [Common.Uuid]"
  if email != { value := "billing@example.com" } then
    throw <| IO.userError "FAIL [Common.EmailAddress]"
  if lang != { value := "en" } then
    throw <| IO.userError "FAIL [Common.LanguageCode]"
  IO.println "Common tests passed."
