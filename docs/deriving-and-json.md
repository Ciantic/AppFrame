# Deriving and JSON Serialization

`AppFrame.Common` uses custom Lean 4 deriving handlers in [Common/Deriving/](../AppFrame/Common/Deriving.lean) and scalar JSON instances in [Common/Json.lean](../AppFrame/Common/Json.lean) so primitives and models stay concise.

## Composite Derivers

- **`AppFrame.Common.Primitive`** ([Common/Deriving/Primitive.lean](../AppFrame/Common/Deriving/Primitive.lean)) — For single-field wrapper structures (`Uuid`, `EmailAddress`, `CreatedAt`, `*Id`, `Money`, etc.). Expands to:
  - `Repr`, `BEq`
  - `AppFrame.Common.ToJsonTransparent`, `AppFrame.Common.FromJsonTransparent` ([Common/Deriving/JsonTransparent.lean](../AppFrame/Common/Deriving/JsonTransparent.lean)) — serializes and deserializes directly as the inner field value rather than `{"value": ...}`.
  - `AppFrame.Postgres.PgType` ([Postgres/Deriving/PgType.lean](../AppFrame/Postgres/Deriving/PgType.lean)) — forwards `pgType` and `nullable` from the inner field type.
  - `AppFrame.Common.Validation.Validatable` ([Common/Deriving/Validatable.lean](../AppFrame/Common/Deriving/Validatable.lean)) — forwarded transparently when the inner field type is already `Validatable`.
  - `DecidableEq` and `Hashable` when supported.
- **`AppFrame.Common.Model`** ([Common/Deriving/Model.lean](../AppFrame/Common/Deriving/Model.lean)) — For multi-field domain models (`Tenant`, `User`, `Invoice`, etc.). Expands to:
  - `Repr`, `BEq`
  - `Lean.ToJson`, `Lean.FromJson`
  - `AppFrame.Common.Validation.ValidateFields` ([Common/Deriving/Validatable.lean](../AppFrame/Common/Deriving/Validatable.lean)) — validates any fields with a `Validatable` instance and passes others through.
  - `DecidableEq` and `Hashable` when supported.
- **`AppFrame.Common.Deriving.tryDerive`** ([Common/Deriving/Basic.lean](../AppFrame/Common/Deriving/Basic.lean)) — Attempts `deriving instance <Class>` and snapshots/restores the environment and message log if it fails (so structures containing non-supported fields, such as `Float` in `Money` or `Invoice`, cleanly skip `DecidableEq` / `Hashable` without compiler errors).

## Scalar JSON Instances ([Common/Json.lean](../AppFrame/Common/Json.lean))

Lean 4.36.0 does not include built-in `Lean.ToJson` / `Lean.FromJson` instances for `Int64`, `Std.Time.Timestamp`, or `Std.Time.PlainDate`, so `Common/Json.lean` provides:
- `Int64` — JSON number (preserving signed 64-bit integer range).
- `Std.Time.Timestamp` — ISO-8601 UTC string (`YYYY-MM-DDTHH:MM:SSZ` / fractional seconds).
- `Std.Time.PlainDate` — ISO-8601 date string (`YYYY-MM-DD`).
