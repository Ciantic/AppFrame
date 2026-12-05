# Validation

`AppFrame.Validation` ([AppFrame/Validation.lean](../AppFrame/Validation.lean)) provides error-accumulating validation for primitives, domain models, and HTTP inputs.

## Why `Validate` Is `Applicative`, Not `Monad`

When validating a request payload or form, stopping at the first invalid field forces callers to fix one error at a time. `Validate α` ([AppFrame/Validation/Core.lean](../AppFrame/Validation/Core.lean)) has `.ok (value : α)` and `.errors (errs : Array ValidationError)` constructors, and intentionally implements `Functor` and `Applicative` **without** `Monad`.

Combining checks with `<$>` and `<*>` runs every branch and concatenates all `ValidationError` values (`{ field : Option String, code : String, message : String }`). When a later check genuinely depends on an earlier value succeeding, use `Validate.andThen` explicitly.

## Two-Class Design: `ValidateFields` and `Validatable`

Validation splits into two typeclasses so models get automatic per-field checks without blocking custom cross-field rules:

- **`AppFrame.Payload` (and `AppFrame.DbTable` / `AppFrame.DbColumn`) derives `ValidateFields α`** ([AppFrame/Validation/Deriving.lean](../AppFrame/Validation/Deriving.lean)) for structures. For each field, the deriver checks whether `Validatable <FieldType>` exists. Fields that have one are checked with `Validation.field "<name>" (validate x.<name>)`; fields without one (such as bare `String`, `CreatedAt`, or `Std.Time.PlainDate`) pass through as `pure x.<name>`.
- **`Validatable α` is the single entry point** (`AppFrame.Validation.validate`). A `low`-priority fallback instance delegates `Validatable α` to `ValidateFields α`.

Because the fallback is `low` priority, any model can define its own `Validatable` instance that runs `validateFields` and adds cross-field rules—without overlapping instances and without callers needing to know which models have custom rules:

```lean
instance : AppFrame.Validation.Validatable InvoiceSent where
  validate x :=
    (fun valid _ => valid)
      <$> AppFrame.Validation.validateFields x
      <*> AppFrame.Validation.field "dueDate"
            (AppFrame.Validation.check (x.issueDate <= x.dueDate)
              "invalid_due_date" "dueDate must be on or after issueDate" x)
```

For single-field wrappers, `AppFrame.Transparent` forwards `Validatable` transparently (without adding `".value"` to the error field path) when the wrapped type is already `Validatable`. When the inner type has no `Validatable` instance—such as `EmailAddress` wrapping `String`—`Transparent` skips deriving `Validatable`, leaving room for a custom validator ([AppFrame/Primitives/EmailAddress.lean](../AppFrame/Primitives/EmailAddress.lean)):

```lean
instance : AppFrame.Validation.Validatable EmailAddress where
  validate := EmailAddress.validate
```

## Combinators and HTTP Integration

[AppFrame/Validation/Combinators.lean](../AppFrame/Validation/Combinators.lean) provides `check`, `field`, string helpers (`nonEmpty`, `trimmedNonEmpty`, `minLength`, `maxLength`), and `optional` / `each` (which tags array element errors with `"[i]"`), along with `Validatable` instances for `Option α` and `Array α`.

When used with `AppFrame.HTTP`, JSON body and query extractors automatically run `AppFrame.Validation.validate` after decoding and return `422 Unprocessable Entity` with `{"error": "validationFailed", "details": [...]}` on failure (see [http-server.md](http-server.md) and [error-handling.md](error-handling.md)).

## Practical Caveats

- Bare fields whose types have no `Validatable` instance (such as `String`) pass `ValidateFields` unchecked. Wrap constrained scalars in a validated `Transparent` wrapper (like `EmailAddress` or `UserService.Permission`) or write a `Validatable` instance on the struct using `Validation.field` and combinators.
- Because `Validate` does not implement `Monad`, `do` notation is not available on `Validate`; compose independent checks with `<$>` / `<*>` and dependent checks with `Validate.andThen`.
