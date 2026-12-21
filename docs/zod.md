# Schemas & Zod / TypeScript SDK (`AppFrame.Schema` & `AppFrame.SDK`)

AppFrame separates **target-neutral schema definitions** from **client emitters**:

- **`AppFrame.Schema`** ([AppFrame/Schema.lean](../AppFrame/Schema.lean)) defines a target-neutral `SchemaExpr` AST ([AppFrame/Schema/Core.lean](../AppFrame/Schema/Core.lean)), the `Schema` / `OptSchema` typeclasses, automatic deriving ([AppFrame/Schema/Deriving.lean](../AppFrame/Schema/Deriving.lean)), and the deduplicated `SchemaRegistry` ([AppFrame/Schema/Registry.lean](../AppFrame/Schema/Registry.lean)). Core models, primitives, and `AppFrame.HTTP` depend only on `AppFrame.Schema`—never on any target emitter—so additional targets like JSON Schema or OpenAPI can be added alongside Zod without touching domain types or HTTP routes.
- **`AppFrame.SDK`** ([AppFrame/SDK.lean](../AppFrame/SDK.lean)) contains the target emitters and HTTP route extraction:
  - **`AppFrame.SDK.Zod`** ([AppFrame/SDK/Zod.lean](../AppFrame/SDK/Zod.lean)) renders `SchemaExpr` and `SchemaRegistry` to **Zod v4** runtime schemas (`schemas.ts`).
  - **`AppFrame.SDK.JsonSchema`** ([AppFrame/SDK/JsonSchema.lean](../AppFrame/SDK/JsonSchema.lean)) compiles `SchemaExpr`, `SchemaRegistry`, and `ApiSpec` directly to Draft 2020-12 **JSON Schema** (`Lean.Json`).
  - **`AppFrame.SDK.Spec`** ([AppFrame/SDK/Spec.lean](../AppFrame/SDK/Spec.lean)) extracts a state-erased `ApiSpec` (`SchemaRegistry` + `RouteSpec`s) from one or more `Api.Router`s.
  - **`AppFrame.SDK.TypeScript`** ([AppFrame/SDK/TypeScript.lean](../AppFrame/SDK/TypeScript.lean)) renders pure TypeScript types (`types.ts`) and emits typed TypeScript SDK files (`types.ts`, `schemas.ts`, `operations.ts`, `index.ts`).

Lean-side validation lives in `AppFrame.Validation`, and JSON wire encoding/decoding lives in `Lean.ToJson` / `Lean.FromJson` (with wire helpers in [AppFrame/Json.lean](../AppFrame/Json.lean)).

## Why a Neutral AST Instead of Raw Strings

A `Schema` instance returns a `SchemaExpr` rather than an opaque `String`. Keeping the schema structured lets the same definition serve multiple purposes:

- **Immediate Zod inspection** via `AppFrame.SDK.Zod.toZodString α` (a self-contained inline Zod expression), `AppFrame.SDK.Zod.toZodRefString α` (a top-level definition referencing nested `<Name>Schema` symbols), or `AppFrame.SDK.Zod.renderRef` (a reference expression such as `UserSchema` or `z.array(UserSchema)`).
- **Schema registry and multi-target emission** via `SchemaRegistry` ([AppFrame/Schema/Registry.lean](../AppFrame/Schema/Registry.lean)), `SDK.emitTsTypesModule` ([AppFrame/SDK/TypeScript.lean](../AppFrame/SDK/TypeScript.lean)), `SDK.Zod.emitSchemasModule` ([AppFrame/SDK/Zod.lean](../AppFrame/SDK/Zod.lean)), `SDK.JsonSchema` ([AppFrame/SDK/JsonSchema.lean](../AppFrame/SDK/JsonSchema.lean)), and `ApiSpec` extraction ([AppFrame/SDK/Spec.lean](../AppFrame/SDK/Spec.lean)).

## Primitives: Orthogonal Concerns

Every domain wrapper in `AppFrame` derives sensible defaults via `AppFrame.Transparent` (at `low` priority) and overrides only the specific typeclasses it needs:

1. **`Lean.ToJson` / `Lean.FromJson`**: Wire JSON representation (defaults to transparent forwarding of the single field).
2. **`AppFrame.Validation.Validatable`**: Server-side Lean validation (using combinators from [AppFrame/Validation/Combinators.lean](../AppFrame/Validation/Combinators.lean), including `AppFrame.FFI.RegEx` for ECMA-262 patterns).
3. **`AppFrame.Schema.Schema`**: Target-neutral wire/domain schema (`SchemaExpr`).

```lean
public instance : AppFrame.Validation.Validatable Version where
  validate v := (fun n => ⟨n⟩) <$>
    AppFrame.Validation.minInt64 0 "invalid_version" "version must be non-negative" v.value

public instance : AppFrame.Schema.Schema Version where
  schema := .min .int 0 |>.branded "Version"
```

When a wrapper has no extra constraints (such as `UserId` wrapping `UuidV7`), `AppFrame.Transparent` automatically derives `Schema` at `low` priority via `SchemaExpr.brandPrimitive`—stripping any outer `.named` or `.brand` from the inner field so `UserId` renders as `z.uuidv7().brand<"UserId">()` rather than double-branding `UuidV7`—and forwards `Validatable` from `UuidV7`.

## Wire-Encoded Integers & Timestamps (Zod Codecs)

JSON has no `bigint` or `Date` type, and JavaScript `number` loses precision above `2^53 - 1`. Rather than embedding raw JS code inside `SchemaExpr`, `AppFrame.Schema` represents these semantically:

- **Decimal-string integers**: pair the wire `ToJson`/`FromJson` helpers from `AppFrame.Json` with `SchemaExpr.natAsString`, `SchemaExpr.intAsString`, `SchemaExpr.int64AsString`, or `SchemaExpr.bigIntString (min := ...) (max := ...)`.
- **Offset timestamps**: `Std.Time.Timestamp` uses `SchemaExpr.isoDatetime true`. In `AppFrame.SDK.Zod.EmitOptions`, `timestampTarget` controls whether TypeScript decodes timestamps to `Date` (`.date`, the default), `Temporal.Instant` (`.temporalInstant`), or leaves them as ISO strings (`.isoString`).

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

public instance : AppFrame.Schema.Schema Money where
  schema := AppFrame.Schema.SchemaExpr.int64AsString |>.branded "Money"
```

See [Money.lean](../ExampleBackend/InvoicingService/Primitives/Money.lean) for the full example.

When `AppFrame.SDK.Zod` renders these nodes, it emits Zod v4 `z.codec(wireSchema, targetSchema, { decode, encode })` rather than `.transform(...)`:
- `.transform()` in Zod is one-way (`wire → js`), so a TypeScript client cannot serialize a `bigint` back to a JSON string before `JSON.stringify` (which throws on raw `bigint`).
- `z.codec(...)` is bidirectional and composes inside `z.object`, `z.array`, and `z.exactOptional`. A generated TypeScript client calls `schema.decode(json)` on responses (`string → bigint`) and `schema.encode(payload)` before `JSON.stringify` on requests (`bigint → string`).

## Models, `Option`, and Enums

`AppFrame.Payload` (and `AppFrame.DbTable` / `AppFrame.DbColumn`) derives `Schema` for structures using `.named` and `.object`:

```lean
#eval AppFrame.SDK.Zod.toZodRefString AppFrame.UserService.User
-- z.object({
--   id: UserIdSchema,
--   userName: z.string(),
--   email: z.exactOptional(EmailAddressSchema),
--   displayName: z.exactOptional(z.string()),
-- })
```

`Option α` renders as `z.exactOptional(<inner>)` rather than `.nullable()`. Explicit `null` values are reserved for future `{Model}Patch` request types.

Insert schemas (alongside query projections and inputs) are an intentional exception: `deriving DbInsertable` emits `M.Insert` with `z.exactOptional(<inner>.nullable())` for columns whose JSON decoders accept `null` (nullable optionals, `DeletedAt`, and DB-defaulted `id`/timestamps), so the schema describes exactly what the server accepts. See [inserting.md](./inserting.md#why-derive-minsert-instead-of-using-m-directly).

Nullary `inductive` types derive `.enum [...]` (`z.enum([...])`), and structural inductives—including recursive tagged unions with named fields—derive `.discriminatedUnion "kind" [...]` (`z.discriminatedUnion("kind", [...])`) matching `AppFrame.Deriving.ToJsonTagged`/`FromJsonTagged` (`{ kind: "<branchName>", ... }`). Self-references are encoded as `SchemaExpr.recursiveRef "<Name>"`, emitted as Zod v4 `get` properties (`get inner() { return FooSchema; }`) and Draft 2020-12 JSON Schema `$ref`s (`{ "$ref": "#/$defs/Foo" }`). Both work directly via `deriving AppFrame.Payload` (or `AppFrame.DbColumn`) or `deriving AppFrame.Schema.Schema` at `low` priority; for payloads whose fields lack `Schema`, `AppFrame.Payload` skips `Schema` so you can provide a custom instance.

## `ApiSpec` and Route-Driven TypeScript Emission

When building a TypeScript SDK, you want every shared primitive (such as `EmailAddress` or `UserId`) and every model/input type to be emitted **once**, in dependency order, with all enclosing schemas referencing `<Name>Schema`.

Because `RouteMeta` stores `SchemaExpr` ASTs rather than pre-rendered strings, every named primitive and model inside a route's query, body, output, and error schemas is preserved automatically. `SchemaRegistry` ([AppFrame/Schema/Registry.lean](../AppFrame/Schema/Registry.lean)) walks those ASTs in post-order, deduplicates identical definitions, and fails with `SchemaRegistryError.nameConflict` if two different types collide on the same short name.

### Single Router

```lean
match SDK.emitTs appRouter with
| .ok files =>
  IO.println files.typesTs
  IO.println files.schemasTs
| .error err => IO.eprintln s!"Schema generation failed: {err}"
```

### Multiple Routers (Across Services)

`ApiSpec` ([AppFrame/SDK/Spec.lean](../AppFrame/SDK/Spec.lean)) is state-erased, so you can accumulate routes from multiple service routers—even when they have different state types `S`—while checking for schema name conflicts, duplicate `operationId`s, and duplicate error codes per route:

```lean
let spec ←
  match AppFrame.SDK.ApiSpec.empty.addRouter userRouter
      >>= (·.addRouter invoicingRouter) with
  | .ok s => pure s
  | .error err => throw <| IO.userError (toString err)

-- Emit Draft 2020-12 JSON Schema ($defs + $ref):
let jsonSchema := spec.emitJsonSchema
-- Emit the full TypeScript SDK (types.ts, schemas.ts, operations.ts, index.ts):
spec.writeTs "sdk-ts/src/generated" (opts := { zod := { emitWireTypes := true } })
```

### Split `types.ts` and `schemas.ts`

Generated TypeScript definitions are split across two modules so type-only consumers can import `./types.ts` with zero runtime `zod` dependency:

- **`types.ts`** contains pure TypeScript type aliases, optional JSDoc comments (from `description`), and—when `emitWireTypes := true` and a schema uses a `z.codec`—`<Name>Wire` types. Branded primitives use `import type { $brand } from "zod"`, which is erased at runtime and matches Zod's `.brand<"...">()` output type exactly.
- **`schemas.ts`** imports `z` from `"zod"` and `import type { ... } from "./types.ts"`, emitting `export const <Name>Schema = ... satisfies z.core.$ZodType<<Name>, unknown>;` for non-cyclic schemas (preserving concrete Zod types and `z.input` codec types) and `export const <Name>Schema: z.ZodType<<Name>, unknown> = ...;` with `z.lazy(...)` for self-recursive or mutually cyclic schemas.
- **`index.ts`** re-exports `./types.ts`, `./schemas.ts`, and `./operations.ts`. You can also register standalone types directly via `SchemaRegistry.registerType` or `ApiSpec.registerType`.

### Permissions in Generated Operations

`RouteMeta` already records authentication and authorization requirements while routes are assembled: `authenticate` sets `requireAuth`, and `@[global_permission]` / `@[tenant_permission]` (or `requirePerm` / `requirePerms` and repository authorizers) append `scope:action` strings to `permissions` and `scopedPermissions`. The TypeScript emitter mirrors that metadata into `operations.ts` so a frontend can see what a call needs without reading the Lean sources:

```ts
/**
 * `GET /api/invoices`
 *
 * Requires authentication (`401` when unauthenticated).
 * Tenant permissions: `invoice:query` (held globally or in every owner tenant).
 */
export function queryInvoice<...>(...): HttpOperation<...> {
  return {
    kind: "request",
    operationId: "queryInvoice",
    method: "GET",
    path: "/api/invoices",
    batchable: true,
    transactional: true,
    requireAuth: true,
    scopedPermissions: ["invoice:query"],
    // ...
  };
}
```

The JSDoc block is emitted for every operation, including those produced by a `TsExtension` such as `AppFrame.Repository.Queryable.SDK`—the wrapper inserts it directly above the `export function` line, so it attaches to the function even when local schema `const`s come first. Descriptor fields (`requireAuth`, `permissions`, `scopedPermissions`) are emitted only when non-default, and the matching `HttpOperation` members are optional; that keeps public routes free of noise and lets hand-written descriptors in tests omit them.

Treat these as documentation and UI hints, not as a security boundary: the server decides access, and permission checks use the configured checker and its database session (see [Permissions](permissions.md)). Extensions that emit their own object literals should call `AppFrame.SDK.permissionDescriptorFields` to stay consistent.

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

See [ExampleBackend/MainSdkGenerator.lean](../ExampleBackend/MainSdkGenerator.lean) for a runnable example (`lake exe example-backend-generator --wire-types`).

## Practical Caveats

- **Cross-field rules are not translated automatically**: `Schema` mirrors field types and primitive constraints. Model-level `Validatable` rules (such as date-range comparisons) remain enforced on the server.
- **Short-name collisions fail loudly**: Derived `Schema` instances use the unqualified type name (e.g. `CreateInput`). If two services expose different types with the same short name, `SchemaRegistry` returns `.nameConflict`; give them distinct names (e.g. `CreateUserInput`) or a custom `Schema` instance.
- **TS SDK client generation**: `AppFrame.SDK.Spec` and `AppFrame.SDK.TypeScript` extract the deduplicated `SchemaRegistry` and per-route `RouteSpec`s and emit typed TypeScript operations (`SDK.emitTs` / `SDK.writeTs`).
- **FFI in `AppFrame.FFI.RegEx`**: `AppFrame.Validation.pattern` calls into `appframe_ffi` (`corvus-regex-ecma262`), so compiled binaries link it automatically, while interactive `#eval` in the Lean IDE cannot execute `@[extern]` regex calls without the shared library loaded.
