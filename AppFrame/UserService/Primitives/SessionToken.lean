module

public import AppFrame.Common

namespace AppFrame.UserService

-- TODO:
-- - Add CSPRNG token generation for issuing raw session cookies.
-- - Add hashing helper (e.g. SHA-256) so raw cookie tokens are hashed into `UserSession.tokenHash` before storage/lookup.
-- - Add validation/format constraints (e.g. minimum length / allowed encoding) via `Validatable`.
-- - Add a unique index on `user_sessions.tokenHash` when unique index support is added to `AppFrame.Postgres.Table`.
public structure SessionToken where
  value : String
  deriving AppFrame.Common.Primitive

end AppFrame.UserService
