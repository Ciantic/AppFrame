# Future: `SchemaExpr` Improvements

> [!NOTE]
> This note outlines potential future improvements to `AppFrame.Schema.SchemaExpr` ([Core.lean](../../AppFrame/Schema/Core.lean)) and its deriving/emitter pipeline, ordered from **highest-value, most obvious additions** down to **nice-to-haves** with narrower payoff.

## Why Evolve `SchemaExpr` Carefully

`SchemaExpr` is intentionally a small, target-neutral AST shared by `AppFrame.SDK.Zod`, `AppFrame.SDK.JsonSchema`, and `AppFrame.SDK.TypeScript`. Every new constructor or metadata field has to be handled by `beqSchemaExpr`, `describe`, `SchemaRegistry.register`, and every target emitter—so additions should earn their keep across multiple targets rather than mirroring one emitter's quirks.

---

## High-Value, Obvious Improvements

### 1. Field-Level Metadata & Documentation

Today, `SchemaExpr.named` carries `description : Option String := none` for top-level definitions, while `SchemaExpr.object` stores fields as raw `(String × SchemaExpr × Bool)` tuples. Individual fields cannot carry descriptions, deprecation flags, or examples—even though both TypeScript (JSDoc on object properties) and JSON Schema (`properties.<field>.description`) support them directly.

```lean
-- Current
| object (fields : Array (String × SchemaExpr × Bool)) (catchall : Option SchemaExpr)

-- Possible evolution
public structure ObjectField where
  name : String
  schema : SchemaExpr
  optional : Bool := false
  description : Option String := none
  deprecated : Bool := false
```

Alternatively (or in addition), a general `.annotated` wrapper node (carrying `description`, `title`, `deprecated`, `examples`) would let non-object nodes—such as union variants or array elements—carry metadata too.

### 2. Auto-Populating Descriptions from Lean Docstrings

`AppFrame.Schema.Deriving` ([Deriving.lean](../../AppFrame/Schema/Deriving.lean)) inspects structures and inductives to emit `.named` and `.object`/`.enum`/`.discriminatedUnion` schemas, but currently ignores Lean docstrings. Reading `Lean.findDocString?` for the type and its fields/constructors during `deriving Schema` would automatically populate `description` for both JSON Schema and generated TypeScript JSDoc without duplicating prose in manual `Schema` instances.

### 3. Recursive / Self-Referential Schemas

`SchemaExpr.lazy` exists in [Core.lean](../../AppFrame/Schema/Core.lean#L40), and [docs/zod.md](../zod.md) notes that recursive inductives currently opt out of `Schema` deriving. The missing piece is **cycle-safe references**:

- `Schema.schema α` is an eager value, so a self-referential Lean type cannot construct an infinite `SchemaExpr` tree.
- `SchemaRegistry.register` ([Registry.lean](../../AppFrame/Schema/Registry.lean)) and `collectNamed` walk `SchemaExpr` without a visited set.

Adding a `.ref (name : String)` node (emitted as `z.lazy(() => FooSchema)` in Zod and `{ "$ref": "#/$defs/Foo" }` in JSON Schema) alongside cycle-aware registration in `SchemaRegistry` would unlock recursive domain types (trees, nested comments, recursive filter ASTs).

### 4. Collision-Safe Naming and Human Titles

`Deriving.lean` currently sets `named.name` to `shortTypeName` (e.g. `"User"`, `"Status"`), which is used directly as the TypeScript symbol (`UserSchema`, `type User`) and `$defs` key. If two modules define different types with the same short name, `SchemaRegistry.register` fails with `SchemaRegistryError.nameConflict`.

Two complementary fixes:
- Allow `SchemaExpr.named` (or an emitter option) to carry an optional qualified/disambiguating namespace so `SDK.Zod` / `SDK.JsonSchema` can disambiguate collisions when needed.
- Keep `name` strictly as the machine identifier and use `title : Option String` for human-readable display labels (such as JSON Schema `"title"`), rather than overloading `name` or `brand`.

### 5. Exact Integer Widths and Numeric Bounds

Right now, `Int8`/`Int16`/`Int32`/`Int64` all map to `.int`, and `UInt8`/`UInt16`/`UInt32`/`UInt64` all map to `.min .int 0`. That drops known range constraints (for example `UInt8` being `0..255` or `Int32` being `-2147483648..2147483647`).

In addition, `.min` and `.max` only accept `Int` (not `Float`), and cannot express:
- Exclusive bounds (`exclusiveMinimum` / `exclusiveMaximum`, e.g. `> 0`)
- Divisibility / step constraints (`multipleOf`)

Supporting `Float` bounds (or dedicated `gt`/`lt`/`multipleOf` nodes) and emitting exact bounds for fixed-width integer types improves both JSON Schema precision and Zod validation.

---

## Moderate-Value Improvements

### 6. Common String Formats & Collection Constraints

`SchemaExpr` covers `email`, `uuid`, `isoDatetime`, `isoDate`, and `isoTime`, but lacks a few common wire formats and collection rules:
- **String formats**: `url` / `uri`, `hostname`, `ipv4` / `ipv6`, `base64`
- **String normalization / invariants**: `nonempty` (or `min 1` shorthand)
- **Array constraints**: `uniqueItems : Bool` (for `Set`-like arrays)

### 7. OpenAPI / Form-Tooling Annotations (`default`, `examples`, `readOnly`, `writeOnly`)

If AppFrame adds an OpenAPI 3.1 emitter or feeds JSON Schemas into form/documentation generators, standard annotation keywords like `default`, `examples`, `readOnly`, and `writeOnly` become useful. They are harmless to ignore in Zod (or emit as JSDoc tags) while enriching JSON Schema output.

### 8. Explicit `oneOf` vs `anyOf` for Unions

`SchemaExpr.union` currently emits `anyOf` in JSON Schema and `z.union` in Zod, while `discriminatedUnion` emits `oneOf` + `discriminator`. An explicit exclusive union (or a flag on `union`) lets JSON Schema consumers express mutually exclusive branches even when there is no single string `"kind"` discriminator.

---

## Nice-to-Haves (Lower Value / Higher Complexity)

### 9. Cross-Field / Dependent Constraints (`if`/`then`/`else`, `refine`)

Cross-field rules currently live in Lean `AppFrame.Validation.Validatable` and are intentionally omitted from `SchemaExpr`. Modeling arbitrary cross-field predicates in a target-neutral AST has sharp diminishing returns: Zod uses arbitrary TypeScript `.refine()` callbacks, whereas JSON Schema uses declarative `if`/`then`/`else` and `dependentRequired`. Keeping complex business rules on the server (or writing custom Zod refinements when needed) is usually simpler.

### 10. Algebraic Schema Combinators (`pick`, `omit`, `partial`, `merge`)

In hand-written TypeScript, `UserSchema.omit({ id: true })` or `UserSchema.partial()` avoids repeating fields. In Lean, payload shapes are already separate structures (or future `Present α` patch types) with their own `ToJson`/`FromJson`/`Validatable`/`Schema` instances. Adding `pick`/`omit`/`partial` nodes to `SchemaExpr` would force every emitter (including JSON Schema, which has no native `omit`) to evaluate or lower object transformations.

### 11. Per-Node `$id` URIs

JSON Schema's `$id` is useful when schemas are published as separate, cross-file documents with relative `$ref`s. While AppFrame emits a single self-contained document with `#/$defs/<Name>` (or a single `types.ts` module), `$id` adds little value.

### 12. Raw Target Escape Hatches

An escape-hatch node like `custom (zod : String) (jsonSchema : Lean.Json)` undermines target neutrality, complicates `BEq`/structural equality, and tends to rot when emitters evolve. Prefer extending `SchemaExpr` semantically if a real use case arises.
