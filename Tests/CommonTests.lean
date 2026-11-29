import Common

def main : IO Unit := do
  if Common.appName != "AppFrame" then
    throw <| IO.userError s!"FAIL [Common.appName]: expected 'AppFrame', got '{Common.appName}'"
  let uuid : Common.Uuid := { value := "01950000-0000-7000-8000-000000000001" }
  let email : Common.EmailAddress := { value := "billing@example.com" }
  let lang : Common.LanguageCode := { value := "en" }
  let version : Common.Version := {}
  let ts := Std.Time.Timestamp.ofSecondsSinceUnixEpoch 0
  let createdAt : Common.CreatedAt := { value := ts }
  let updatedAt : Common.UpdatedAt := { value := ts }
  let deletedAt : Common.DeletedAt := {}
  let deletedAtSet : Common.DeletedAt := { value := some ts }
  if uuid != { value := "01950000-0000-7000-8000-000000000001" } then
    throw <| IO.userError "FAIL [Common.Uuid]"
  if email != { value := "billing@example.com" } then
    throw <| IO.userError "FAIL [Common.EmailAddress]"
  if lang != { value := "en" } then
    throw <| IO.userError "FAIL [Common.LanguageCode]"
  if version != { value := 0 } then
    throw <| IO.userError "FAIL [Common.Version]"
  if createdAt != { value := ts } || updatedAt != { value := ts } ||
     deletedAt != { value := none } || deletedAtSet != { value := some ts } then
    throw <| IO.userError "FAIL [Common timestamps]"
  IO.println "Common tests passed."
