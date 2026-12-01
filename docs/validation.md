# Validation

`AppFrame.Validation` provides applicative, error-accumulating input and model validation in [AppFrame/Validation/](../AppFrame/Validation.lean), integrated with `AppFrame.Model` and `AppFrame.Primitive` deriving in [AppFrame/Validation/Deriving.lean](../AppFrame/Validation/Deriving.lean).

## Core Types ([AppFrame/Validation/Core.lean](../AppFrame/Validation/Core.lean))

- **`ValidationError`** — Structured error with `field : Option String := none`, `code : String`, and `message : String` (deriving `Repr`, `BEq`, `DecidableEq`, `Inhabited`, `Lean.ToJson`, `Lean.FromJson`).
- **`Validate α`** — Result type with `.ok (value : α)` and `.errors (errs : Array ValidationError)`:
  - Implements `Functor` and `Applicative` so independent checks combined with `<$>` / `<*>` accumulate all errors instead of short-circuiting.
  - Intentionally does not implement `Monad`; use `Validate.andThen` when a subsequent check depends on an earlier one succeeding.
  - Helpers: `Validate.error`, `Validate.isOk`, `Validate.toExcept`, `Validate.toOption`, `Validate.mapErrors`, `Validate.withField`.
- **`Validatable α`** — Main validation entry point (`AppFrame.Validation.validate : α → Validate α`).
- **`ValidateFields α`** — Derived per-field validation (`AppFrame.Validation.validateFields : α → Validate α`), paired with a low-priority fallback `instance (priority := low) [ValidateFields α] : Validatable α`.

## Combinators ([AppFrame/Validation/Combinators.lean](../AppFrame/Validation/Combinators.lean))

- `check (cond : Bool) (code message : String) (x : α) : Validate α`
- `field (name : String) (v : Validate α) : Validate α` — tags errors with `name` (or `name.sub` when nested).
- String checks: `nonEmpty`, `trimmedNonEmpty`, `minLength`, `maxLength`.
- Collection/optional helpers: `optional`, `each` (tags element errors with `"[i]"`), plus `Validatable` instances for `Option α` and `Array α`.

## Deriving Integration ([AppFrame/Validation/Deriving.lean](../AppFrame/Validation/Deriving.lean))

- **`AppFrame.Model`** derives `AppFrame.Validation.ValidateFields`:
  - For each field, the macro checks `Lean.Meta.synthInstance?` for `Validatable <FieldType>`.
  - Fields with a `Validatable` instance are validated via `field "<name>" (validate x.<name>)` and combined with `<$>` / `<*>`.
  - Fields without a `Validatable` instance (e.g. `String`, `CreatedAt`, `Std.Time.PlainDate`) pass through as `pure x.<name>`.
- **`AppFrame.Primitive`** runs `tryDeriveForwardValidatable`:
  - If the wrapped inner type already has a `Validatable` instance, `Validatable` is derived transparently (validating `.value` without adding `".value"` to the field path).
  - If the inner type has no `Validatable` instance (e.g. `EmailAddress` wrapping `String`), `Primitive` skips deriving `Validatable` so the type can define its own `instance : AppFrame.Validation.Validatable ...`.

## Examples

### Primitive Validation ([AppFrame/Primitives/EmailAddress.lean](../AppFrame/Primitives/EmailAddress.lean))

```lean
instance : AppFrame.Validation.Validatable EmailAddress where
  validate := EmailAddress.validate
```

### Cross-Field Model Validation ([InvoicingService/Models/InvoiceSent.lean](../ExampleBackend/InvoicingService/Models/InvoiceSent.lean))

Because `AppFrame.Model` derives `ValidateFields` and `Validatable` falls back to it at `low` priority, any model can define a `Validatable` instance that composes `validateFields` with cross-field rules while keeping `AppFrame.Validation.validate` as the single entry point:

```lean
instance : AppFrame.Validation.Validatable InvoiceSent where
  validate x :=
    (fun valid _ => valid)
      <$> AppFrame.Validation.validateFields x
      <*> AppFrame.Validation.field "dueDate"
            (AppFrame.Validation.check (x.issueDate <= x.dueDate)
              "invalid_due_date" "dueDate must be on or after issueDate" x)
```
