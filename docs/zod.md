# Zod Schema Generation (`AppFrame.Zod`)

`AppFrame.Zod` ([AppFrame/Zod.lean](../AppFrame/Zod.lean)) maps Lean types—primitives, domain models, containers, and nullary enums—to **Zod v4** schema expressions. It gives you a single source of truth on the Lean side so future TypeScript SDK generation can emit runtime validators and branded types directly from your domain and route types.

## Why an AST Instead of Raw Strings

A `ZodSchema` instance returns a `ZodExpr` ([AppFrame/Zod/Core.lean](../AppFrame/Zod/Core.lean)) rather than an opaque `String`. Keeping the schema structured lets the same definition serve two purposes:

- **Immediate string inspection** via `AppFrame.Zod.toZodString α` (a self-contained inline Zod expression) or `AppFrame.Zod.toZodRefString α` (a top-level definition that references nested `<Name>Schema` symbols).
- **Future SDK emission** via `ZodExpr.collectNamed` (which gathers named schemas in dependency order) and `ZodExpr.usesBrand` (which detects whether the TypeScript file needs a `Brand` helper import).

When you need a Zod feature that has no dedicated constructor yet (such as `.transform(...)` or `.refine(...)`), `ZodExpr.raw` provides an escape hatch.

## Primitives, `ZodSpec`, and `Validatable`

Every domain primitive in `AppFrame` implements both `AppFrame.Validation.Validatable` (for server-side validation) and `AppFrame.Zod.ZodSchema` (for client-side/SDK schemas):

```lean
#eval AppFrame.Zod.toZodString AppFrame.Primitives.EmailAddress
-- z.email().brand<"EmailAddress">()

#eval AppFrame.Zod.toZodString AppFrame.UserService.UserId
-- z.uuid().brand<"UserId">()
```

For constrained primitives, `ZodSpec α` ([AppFrame/Zod/Spec.lean](../AppFrame/Zod/Spec.lean)) pairs a `ZodExpr` with its Lean `Validate α` function so validation rules and Zod schemas cannot drift apart:

```lean
public instance : AppFrame.Zod.HasZodSpec Version where
  spec := AppFrame.Zod.ZodSpec.int64
    |>.minInt64 0 "invalid_version" "version must be non-negative"
    |>.brand "Version"
    |>.wrap (·.value) (fun v => ⟨v⟩)
```

`HasZodSpec α` automatically supplies both `ZodSchema α` and `Validatable α`, overriding the `low`-priority derived instances from `AppFrame.Primitive`.

For regex-constrained strings, `ZodSpec.pattern` uses `AppFrame.Runner.RegEx` ([AppFrame/Runner/RegEx.lean](../AppFrame/Runner/RegEx.lean))—an FFI binding to Rust's `corvus-regex-ecma262` crate—so the exact same ECMA-262 pattern and flags run in Lean validation and in Zod/TypeScript without duplicating predicates:

```lean
public instance : AppFrame.Zod.HasZodSpec LanguageCode where
  spec := AppFrame.Zod.ZodSpec.string
    |>.pattern "^[a-zA-Z]{2}$"
        "invalid_language_code" "must be a 2-letter ISO 639-1 language code"
    |>.brand "LanguageCode"
    |>.wrap (·.value) (fun v => ⟨v⟩)
```

When a primitive has no extra constraints (such as `UserId` wrapping `Uuid`), `AppFrame.Primitive` automatically derives `ZodSchema` at `low` priority via `ZodExpr.brandPrimitive`—stripping any outer `.named` or `.brand` from the inner field so `UserId` becomes `z.uuid().brand<"UserId">()` rather than double-branding `Uuid`—and forwards `Validatable` from `Uuid`.

## Models, `Option`, and Enums

`AppFrame.Model` derives `ZodSchema` for multi-field structures using `.named` and `.object`:

```lean
#eval AppFrame.Zod.toZodRefString AppFrame.UserService.User
-- z.object({
--   id: UserIdSchema,
--   userName: z.string(),
--   email: z.exactOptional(EmailAddressSchema),
--   displayName: z.exactOptional(z.string()),
-- })
```

`Option α` renders as `z.exactOptional(<inner>)` rather than `.nullable()`. Explicit `null` values are reserved for future `{Model}Patch` request types.

Nullary `inductive` types can also derive `AppFrame.Zod.ZodSchema` directly, emitting `z.enum([...])`.

## Practical Caveats

- **Cross-field rules are not translated automatically**: `ZodSchema` mirrors field types and primitive constraints. Model-level `Validatable` rules (such as date-range comparisons) still run on the server unless you attach a custom `ZodExpr.raw` schema.
- **No `Present α` or route SDK emitter yet**: `AppFrame.Zod` provides the schema AST, deriving, and string rendering foundation; generating TypeScript files from `@[http_route]` endpoints is a separate iteration.
- **FFI in `AppFrame.Runner.RegEx`**: `ZodSpec.pattern` calls into `runner_ffi` (`corvus-regex-ecma262`), so compiled binaries link it automatically, while interactive `#eval` in the Lean IDE cannot execute `@[extern]` regex calls without the shared library loaded.
