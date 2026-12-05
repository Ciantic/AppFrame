# Zod Schema Generation (`AppFrame.Zod`)

`AppFrame.Zod` ([AppFrame/Zod.lean](../AppFrame/Zod.lean)) maps Lean types—primitives, domain models, containers, and nullary enums—to **Zod v4** schema expressions. It is strictly a TypeScript/Zod schema emitter: Lean-side validation lives in `AppFrame.Validation`, and JSON wire encoding/decoding lives in `Lean.ToJson` / `Lean.FromJson` (with wire helpers in [AppFrame/Json.lean](../AppFrame/Json.lean)).

## Why an AST Instead of Raw Strings

A `ZodSchema` instance returns a `ZodExpr` ([AppFrame/Zod/Core.lean](../AppFrame/Zod/Core.lean)) rather than an opaque `String`. Keeping the schema structured lets the same definition serve two purposes:

- **Immediate string inspection** via `AppFrame.Zod.toZodString α` (a self-contained inline Zod expression), `AppFrame.Zod.toZodRefString α` (a top-level definition referencing nested `<Name>Schema` symbols), or `ZodExpr.renderRef` (a reference expression such as `UserSchema` or `z.array(UserSchema)`).
- **Schema registry and TypeScript emission** via `SchemaRegistry` ([AppFrame/Zod/Registry.lean](../AppFrame/Zod/Registry.lean)), `emitModule` / `SchemaRegistry.emitTs` ([AppFrame/Zod/Emit.lean](../AppFrame/Zod/Emit.lean)), and `Router` extraction ([AppFrame/HTTP/Zod.lean](../AppFrame/HTTP/Zod.lean)).

When you need a Zod feature that has no dedicated constructor yet (such as `.transform(...)` or `.refine(...)`), `ZodExpr.raw` provides an escape hatch.

## Primitives: Orthogonal Concerns

Every domain wrapper in `AppFrame` derives sensible defaults via `AppFrame.Transparent` (at `low` priority) and overrides only the specific typeclasses it needs:

1. **`Lean.ToJson` / `Lean.FromJson`**: Wire JSON representation (defaults to transparent forwarding of the single field).
2. **`AppFrame.Validation.Validatable`**: Server-side Lean validation (using combinators from [AppFrame/Validation/Combinators.lean](../AppFrame/Validation/Combinators.lean), including `AppFrame.FFI.RegEx` for ECMA-262 patterns).
3. **`AppFrame.Zod.ZodSchema`**: Client-side Zod v4 schema (`ZodExpr`).

```lean
public instance : AppFrame.Validation.Validatable Version where
  validate v := (fun n => ⟨n⟩) <$>
    AppFrame.Validation.minInt64 0 "invalid_version" "version must be non-negative" v.value

public instance : AppFrame.Zod.ZodSchema Version where
  schema := .min .int 0 |>.branded "Version"
```

When a wrapper has no extra constraints (such as `UserId` wrapping `Uuid`), `AppFrame.Transparent` automatically derives `ZodSchema` at `low` priority via `ZodExpr.brandPrimitive`—stripping any outer `.named` or `.brand` from the inner field so `UserId` becomes `z.uuid().brand<"UserId">()` rather than double-branding `Uuid`—and forwards `Validatable` from `Uuid`.

## Codecs: Different Wire vs. JS Representations

JSON has no `bigint` or `Date` type, and JavaScript `number` loses precision above `2^53 - 1`. When a Lean type needs a different runtime representation in JavaScript than on the JSON wire—for example `Nat`, `Int`, or `Int64` serialized as a JSON decimal string and decoded to `bigint` in JS—pair the wire `ToJson`/`FromJson` helpers from `AppFrame.Json` with a `ZodExpr.codec` helper (`ZodExpr.natAsBigInt`, `ZodExpr.intAsBigInt`, or `ZodExpr.int64AsBigInt`):

```lean
public structure Money where
  amount : Int64
  deriving DbColumn

public instance : Lean.ToJson Money where
  toJson m := AppFrame.Json.int64AsStringToJson m.amount

public instance : Lean.FromJson Money where
  fromJson? j := Money.mk <$> AppFrame.Json.int64AsStringFromJson? j

public instance : AppFrame.Validation.Validatable Money where
  validate := pure

public instance : AppFrame.Zod.ZodSchema Money where
  schema := AppFrame.Zod.ZodExpr.int64AsBigInt |>.branded "Money"
```

See [Money.lean](../ExampleBackend/InvoicingService/Primitives/Money.lean) for the full example.

Why `z.codec(...)` instead of `.transform(...)`?
- `.transform()` in Zod is one-way (`wire → js`), so a TypeScript client cannot serialize a `bigint` back to a JSON string before `JSON.stringify` (which throws on raw `bigint`).
- `z.codec(wireSchema, targetSchema, { decode, encode })` is bidirectional and composes inside `z.object`, `z.array`, and `z.exactOptional`. A generated TypeScript client calls `schema.decode(json)` on responses (`string → bigint`) and `schema.encode(payload)` before `JSON.stringify` on requests (`bigint → string`).

## Models, `Option`, and Enums

`AppFrame.Payload` (and `AppFrame.DbTable` / `AppFrame.DbColumn`) derives `ZodSchema` for structures using `.named` and `.object`:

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

Nullary `inductive` types derive `z.enum([...])`, and non-recursive structural inductives (tagged unions with named fields) derive `z.discriminatedUnion("kind", [...])` matching `AppFrame.Deriving.ToJsonTagged`/`FromJsonTagged` (`{ kind: "<branchName>", ... }`). Both work directly via `deriving AppFrame.Payload` (or `AppFrame.DbColumn`) or `deriving AppFrame.Zod.ZodSchema` at `low` priority; for recursive unions or payloads without `ZodSchema`, `AppFrame.Payload` skips `ZodSchema` so you can provide a custom instance.

## Registry and Route-Driven TypeScript Emission

When building a TypeScript SDK, you want every shared primitive (such as `EmailAddress` or `UserId`) and every model/input type to be emitted **once**, in dependency order, with all enclosing schemas referencing `<Name>Schema`.

Because `RouteMeta` stores `ZodExpr` ASTs rather than pre-rendered strings, every named primitive and model inside a route's query, body, and output schemas is preserved automatically. `SchemaRegistry` ([AppFrame/Zod/Registry.lean](../AppFrame/Zod/Registry.lean)) walks those ASTs in post-order, deduplicates identical definitions, and fails with `SchemaRegistryError.nameConflict` if two different types collide on the same short name.

### Single Router

```lean
match appRouter.emitZodTs with
| .ok ts => IO.println ts
| .error err => IO.eprintln s!"Schema generation failed: {err}"
```

### Multiple Routers (Across Services)

`RouterSchemas` ([AppFrame/HTTP/Zod.lean](../AppFrame/HTTP/Zod.lean)) is state-erased, so you can accumulate routes from multiple service routers—even when they have different state types `S`—while checking for both schema name conflicts and duplicate `operationId`s:

```lean
let combined ←
  match AppFrame.HTTP.RouterSchemas.empty.addRouter userRouter
      >>= (·.addRouter invoicingRouter) with
  | .ok s => pure s
  | .error err => throw <| IO.userError (toString err)

let ts := combined.emitZodTs (opts := { emitWireTypes := true })
```

Each registered `NamedZodDef` emits an optional JSDoc comment (from its `description`), `export const <Name>Schema = ...;`, `export type <Name> = z.infer<typeof <Name>Schema>;`, and—when `emitWireTypes := true` and the schema uses `z.codec`—`export type <Name>Wire = z.input<typeof <Name>Schema>;`. You can also register standalone types directly via `SchemaRegistry.registerType` or `RouterSchemas.registerType`.

### How an SDK Client Uses the Emitted Schemas

Generated client functions accept and return the decoded domain types (`z.infer`), using Zod v4's bidirectional `encode`/`decode` at the HTTP JSON boundary:

```ts
export async function createCustomer(body: CreateCustomerInput): Promise<CustomerDto> {
  const wireBody = CreateCustomerInputSchema.encode(body); // e.g. bigint -> string, Date -> ISO string

  // Real SDK will not use fetch like this, but this is an example:
  const res = await fetch(`${baseUrl}/api/customers`, {
    method: "POST",
    headers: { "content-type": "application/json" },
    body: JSON.stringify(wireBody),
  });
  return CustomerDtoSchema.decode(await res.json()); // e.g. string -> bigint, ISO string -> Date
}
```

Client methods do not need `*Wire` types directly; `emitWireTypes := true` is opt-in for callers that work with raw wire JSON (such as typed HTTP mocks/test fixtures or JSON-only serialization boundaries like SSR loaders or `localStorage`).

See [ExampleZodEmit/Main.lean](../ExampleZodEmit/Main.lean) for a runnable example (`lake exe example-zod-emit --routes --wire-types`).

## Practical Caveats

- **Cross-field rules are not translated automatically**: `ZodSchema` mirrors field types and primitive constraints. Model-level `Validatable` rules (such as date-range comparisons) still run on the server unless you attach a custom `ZodExpr.raw` schema.
- **Short-name collisions fail loudly**: Derived `ZodSchema` instances use the unqualified type name (e.g. `CreateInput`). If two services expose different types with the same short name, `SchemaRegistry` returns `.nameConflict`; give them distinct names (e.g. `CreateUserInput`) or a custom `ZodSchema` instance.
- **TS SDK client generation is next**: `AppFrame.Zod` and `AppFrame.HTTP.Zod` now extract both the deduplicated `SchemaRegistry` and per-route `RouteSchemaSpec`s; generating typed HTTP client functions on top of them is the next step.
- **FFI in `AppFrame.FFI.RegEx`**: `AppFrame.Validation.pattern` calls into `appframe_ffi` (`corvus-regex-ecma262`), so compiled binaries link it automatically, while interactive `#eval` in the Lean IDE cannot execute `@[extern]` regex calls without the shared library loaded.
