# Validation

`Common.Validation` provides applicative, error-accumulating input and model validation in [Common/Validation/](../Common/Validation.lean), integrated with `Common.Model` and `Common.Primitive` deriving in [Common/Deriving/Validatable.lean](../Common/Deriving/Validatable.lean).

## Core Types ([Common/Validation/Core.lean](../Common/Validation/Core.lean))

- **`ValidationError`** — Structured error with `field : Option String := none`, `code : String`, and `message : String` (deriving `Repr`, `BEq`, `DecidableEq`, `Inhabited`, `Lean.ToJson`, `Lean.FromJson`).
- **`Validate α`** — Result type with `.ok (value : α)` and `.errors (errs : Array ValidationError)`:
  - Implements `Functor` and `Applicative` so independent checks combined with `<$>` / `<*>` accumulate all errors instead of short-circuiting.
  - Intentionally does not implement `Monad`; use `Validate.andThen` when a subsequent check depends on an earlier one succeeding.
  - Helpers: `Validate.error`, `Validate.isOk`, `Validate.toExcept`, `Validate.toOption`, `Validate.mapErrors`, `Validate.withField`.
- **`Validatable α`** — Main validation entry point (`Common.Validation.validate : α → Validate α`).
- **`ValidateFields α`** — Derived per-field validation (`Common.Validation.validateFields : α → Validate α`), paired with a low-priority fallback `instance (priority := low) [ValidateFields α] : Validatable α`.

## Combinators ([Common/Validation/Combinators.lean](../Common/Validation/Combinators.lean))

- `check (cond : Bool) (code message : String) (x : α) : Validate α`
- `field (name : String) (v : Validate α) : Validate α` — tags errors with `name` (or `name.sub` when nested).
- String checks: `nonEmpty`, `trimmedNonEmpty`, `minLength`, `maxLength`.
- Collection/optional helpers: `optional`, `each` (tags element errors with `"[i]"`), plus `Validatable` instances for `Option α` and `Array α`.

## Deriving Integration ([Common/Deriving/Validatable.lean](../Common/Deriving/Validatable.lean))

- **`Common.Model`** derives `Common.Validation.ValidateFields`:
  - For each field, the macro checks `Lean.Meta.synthInstance?` for `Validatable <FieldType>`.
  - Fields with a `Validatable` instance are validated via `field "<name>" (validate x.<name>)` and combined with `<$>` / `<*>`.
  - Fields without a `Validatable` instance (e.g. `String`, `CreatedAt`, `Std.Time.PlainDate`) pass through as `pure x.<name>`.
- **`Common.Primitive`** runs `tryDeriveForwardValidatable`:
  - If the wrapped inner type already has a `Validatable` instance, `Validatable` is derived transparently (validating `.value` without adding `".value"` to the field path).
  - If the inner type has no `Validatable` instance (e.g. `EmailAddress` wrapping `String`), `Primitive` skips deriving `Validatable` so the type can define its own `instance : Common.Validation.Validatable ...`.

## Examples

### Primitive Validation ([Common/Primitives/EmailAddress.lean](../Common/Primitives/EmailAddress.lean))

```lean
instance : Common.Validation.Validatable EmailAddress where
  validate := EmailAddress.validate
```

### Cross-Field Model Validation ([InvoicingService/Models/InvoiceSent.lean](../InvoicingService/Models/InvoiceSent.lean))

Because `Common.Model` derives `ValidateFields` and `Validatable` falls back to it at `low` priority, any model can define a `Validatable` instance that composes `validateFields` with cross-field rules while keeping `Common.Validation.validate` as the single entry point:

```lean
instance : Common.Validation.Validatable InvoiceSent where
  validate x :=
    (fun valid _ => valid)
      <$> Common.Validation.validateFields x
      <*> Common.Validation.field "dueDate"
            (Common.Validation.check (x.issueDate <= x.dueDate)
              "invalid_due_date" "dueDate must be on or after issueDate" x)
```
