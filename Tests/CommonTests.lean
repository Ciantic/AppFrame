import Common

private def assertJsonRoundtrip [Lean.ToJson α] [Lean.FromJson α] [BEq α]
    (label : String) (x : α) : IO Unit := do
  match Lean.fromJson? (Lean.toJson x) with
  | .ok y =>
    if y != x then
      throw <| IO.userError s!"FAIL [{label}]: JSON roundtrip mismatch"
  | .error err =>
    throw <| IO.userError s!"FAIL [{label}]: JSON decode error: {err}"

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
  if Lean.toJson uuid != Lean.Json.str "01950000-0000-7000-8000-000000000001" ||
     Lean.toJson version != Lean.toJson (0 : Int) ||
     Lean.toJson createdAt != Lean.Json.str "1970-01-01T00:00:00Z" ||
     Lean.toJson deletedAt != Lean.Json.null ||
     Lean.toJson deletedAtSet != Lean.Json.str "1970-01-01T00:00:00Z" then
    throw <| IO.userError "FAIL [Common transparent JSON encoding]"
  let date := Std.Time.PlainDate.ofYearMonthDayClip 2026 11 29
  assertJsonRoundtrip "Common.Uuid" uuid
  assertJsonRoundtrip "Common.EmailAddress" email
  assertJsonRoundtrip "Common.LanguageCode" lang
  assertJsonRoundtrip "Common.Version" version
  assertJsonRoundtrip "Common.CreatedAt" createdAt
  assertJsonRoundtrip "Common.UpdatedAt" updatedAt
  assertJsonRoundtrip "Common.DeletedAt (none)" deletedAt
  assertJsonRoundtrip "Common.DeletedAt (some)" deletedAtSet
  assertJsonRoundtrip "Std.Time.PlainDate" date
  IO.println "Common tests passed."
