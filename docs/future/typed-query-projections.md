# Typed Query Projections (Avoiding `Present` in Static Lean Queries)

## Why `Present` Exists Today

`AppFrame.Query` currently uses a single generated projection type `M.Projection` where every scalar field is wrapped in `Present α` (`.absent | .present v`). This is **essential for runtime-driven features** such as HTTP query endpoints (`?q=...` / `Query.fromJson?`), where the client—not the Lean compiler—chooses which columns to `select` and which relations to `include`. Because the selected column set is only known at runtime, the endpoint handler needs one uniform return type that can represent:

- `.absent` for columns the client did not request (omitted from JSON),
- `.present none` for nullable columns that were requested and had SQL `NULL` (serialized as JSON `null`), and
- `.present (some v)` for present values.

When writing **static Lean queries** inside application code, however, the selected columns *are* known at compile time. Having to unwrap `.present` on every field in a `for p in rows do` loop adds boilerplate, and Lean cannot statically reject accessing an unselected field on `M.Projection`.

## Two Complementary Ways to Avoid `Present` in Static Queries

### 1. Type-Indexed `select` (`SelectedRow M sel` / Extensible Records)

Because Lean functions can compute types from values, a static query builder can track the selected field list at the type level—for example `TypedQuery M (sel : List (Queryable.Field M))`—and compute the exact row type from `sel`:

- **Tuple / `HList` unpacking**: `SelectedRow Invoice [.id, .number, .totalAmount]` reduces to `InvoiceId × Option String × Money`, letting callers destructure directly:
  ```lean
  for (id, number, total) in rows do
    IO.println s!"{id.value.value}: {total.amount}"
  ```
- **Proof-indexed field access (`row.get .number`)**: an extensible record or `HList` with an automatic membership proof (`mem : f ∈ sel := by decide`) returns `Option String` directly without `Present`, and attempting `row.get .notes` when `.notes` was not selected fails to compile.

### 2. Custom DTO Projection (`selectInto` / Derived Projection Structs)

For most backend business logic, defining a small local struct for the projection shape is simpler and more readable than `HList` indexing:

```lean
structure InvoiceSummary where
  id : InvoiceId
  number : Option String
  totalAmount : Money
```

A `selectInto` helper or deriving handler can inspect `InvoiceSummary`'s field names against `Queryable Invoice` (verifying at compile time that each field exists on `Invoice` and has a compatible type), automatically populate `SELECT "id", "number", "totalAmount"`, and decode rows directly into `Array InvoiceSummary`:

```lean
for s in summaries do
  IO.println s!"{s.id.value.value}: {s.totalAmount.amount}"
```

#### Extending DTOs to `include` Navigations

The same DTO pattern extends cleanly to `include` navigations, eliminating `List (String × Lean.Json)` extraction on `includes` as well. A DTO struct can mix scalar columns and relation fields whose names match `Relation.name` and whose wrapper types match `Relation.cardinality`:

```lean
structure InvoiceRowSummary where
  id : InvoiceRowId
  description : Option String
  totalAmount : Money

structure CustomerSummary where
  id : CustomerId
  name : String

structure InvoiceSummary where
  id : InvoiceId
  number : Option String
  totalAmount : Money
  customer : Option CustomerSummary  -- cardinality .optionalOne
  rows : Array InvoiceRowSummary       -- cardinality .many
```

Under the hood:

1. **Compile-time shape check**: Each DTO field is validated against either a scalar column on `M` (automatically added to `select`) or an includable `Relation` whose `name` matches the field name, checking cardinality (`.one` → `ChildDto`, `.optionalOne` → `Option ChildDto`, `.many` → `Array ChildDto` / `List ChildDto`).
2. **Query clauses stay orthogonal**: The DTO fixes *which* columns and relations are projected, while the query still provides `filters`, `orderBy`, `limit`, and `offset` (both on the root model and inside `includeMany` for per-parent filtering/paging).
3. **Direct `SqlRow` decoding**: Split-query batching (`collectJoinColsForIncludes` + `renderChildBatchSelect`) stays identical, except child `SqlRow`s decode directly into `ChildDto` without serializing through `Lean.Json` first:

```lean
for inv in summaries do
  for row in inv.rows do
    IO.println s!"{inv.number.getD "-"}: {row.description.getD ""} ({row.totalAmount.amount})"
```

## Coexistence with Runtime Query Endpoints

Neither static approach replaces `Present α` or `M.Projection`:

- **Runtime endpoints (`?q=` / `Query.fromJson?`)** continue to decode into `Query M` and return `M.Projection` (with `Present α`), because the column list is dynamic.
- **Static Lean queries** can layer `TypedQuery` or `selectInto` on top of the exact same `RawQuery` AST and `renderSelect` / split-query `include` machinery without changing the wire format or SQLx execution core.
