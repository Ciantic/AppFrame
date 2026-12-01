# Deriving and JSON Serialization

`AppFrame` uses custom Lean 4 deriving handlers in [AppFrame/Deriving/](../AppFrame/Deriving.lean) and scalar JSON instances in [AppFrame/Json.lean](../AppFrame/Json.lean) so primitives and models stay concise.

## Composite Derivers

- **`AppFrame.Primitive`** ([AppFrame/Primitive.lean](../AppFrame/Primitive.lean)) — For single-field wrapper structures (`Uuid`, `EmailAddress`, `CreatedAt`, `*Id`, `Money`, etc.). Expands to:
  - `Repr`, `BEq`
  - `AppFrame.Deriving.ToJsonTransparent`, `AppFrame.Deriving.FromJsonTransparent` ([AppFrame/Deriving/JsonTransparent.lean](../AppFrame/Deriving/JsonTransparent.lean)) — serializes and deserializes directly as the inner field value rather than `{"value": ...}`.
  - `AppFrame.Postgres.PgType` ([Postgres/Deriving/PgType.lean](../AppFrame/Postgres/Deriving/PgType.lean)) — forwards `pgType` and `nullable` from the inner field type.
  - `AppFrame.Validation.Validatable` ([AppFrame/Validation/Deriving.lean](../AppFrame/Validation/Deriving.lean)) — forwarded transparently when the inner field type is already `Validatable`.
  - `DecidableEq` and `Hashable` when supported.
- **`AppFrame.Model`** ([AppFrame/Model.lean](../AppFrame/Model.lean)) — For multi-field domain models (`Tenant`, `User`, `Invoice`, etc.). Expands to:
  - `Repr`, `BEq`
  - `Lean.ToJson`, `Lean.FromJson`
  - `AppFrame.Validation.ValidateFields` ([AppFrame/Validation/Deriving.lean](../AppFrame/Validation/Deriving.lean)) — validates any fields with a `Validatable` instance and passes others through.
  - `DecidableEq` and `Hashable` when supported.
- **`AppFrame.Deriving.tryDerive`** ([AppFrame/Deriving/Basic.lean](../AppFrame/Deriving/Basic.lean)) — Attempts `deriving instance <Class>` and snapshots/restores the environment and message log if it fails (so structures containing non-supported fields, such as `Float` in `Money` or `Invoice`, cleanly skip `DecidableEq` / `Hashable` without compiler errors).

## Scalar JSON Instances ([AppFrame/Json.lean](../AppFrame/Json.lean))

Lean 4.36.0 does not include built-in `Lean.ToJson` / `Lean.FromJson` instances for `Int64`, `Std.Time.Timestamp`, or `Std.Time.PlainDate`, so `AppFrame/Json.lean` provides:
- `Int64` — JSON number (preserving signed 64-bit integer range).
- `Std.Time.Timestamp` — ISO-8601 UTC string (`YYYY-MM-DDTHH:MM:SSZ` / fractional seconds).
- `Std.Time.PlainDate` — ISO-8601 date string (`YYYY-MM-DD`).
