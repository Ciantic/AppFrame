module

public import AppFrame

namespace AppFrame.UserService

-- TODO:
-- - Add CSPRNG token generation for issuing raw session cookies.
-- - Add hashing helper (e.g. SHA-256) so raw cookie tokens are hashed into `UserSession.tokenHash` before storage/lookup.
-- - Add validation/format constraints (e.g. minimum length / allowed encoding) via `Validatable`.
-- - Add a unique index on `user_sessions.tokenHash` when unique index support is added to `AppFrame.Postgres.Table`.
public structure SessionToken where
  value : String
  deriving AppFrame.DbColumn

public instance : AppFrame.Validation.Validatable SessionToken where
  validate t := (fun v => ⟨v⟩) <$> AppFrame.Validation.nonEmpty t.value

public instance : AppFrame.Schema.Schema SessionToken where
  schema := AppFrame.Schema.SchemaExpr.min .string 1 |>.branded "SessionToken"

end AppFrame.UserService
