# Future: Navigations & Includes

Ideas for evolving `AppFrame/Relations.lean` from a flat `List (IncludeSpec Src)` into a full SQL join/include and SDK-typing system.

## Enriching `AppFrame.Relations.Relation`

Currently `Relation Src Dst` only stores `name`, `cardinality`, and `includable`. Adding join keys allows the same definition to drive both SQL `JOIN` / lateral subqueries and DDL foreign keys:

```lean
structure Relation (Src Dst : Type) where
  name : String
  cardinality : Cardinality
  includable : Bool := false
  joinColumns : List (String × String) := []  -- (srcCol, dstCol), e.g. [("TenantId", "TenantId"), ("CustomerId", "Id")]
  inverse : Option String := none
```

## Nested Includes (`IncludeTree`)

`ExampleInvoicingApp` supports nested includes (e.g., `Customer → Invoices → Rows`). Replace the flat list with a recursive tree:

```lean
inductive IncludeTree (Src : Type) where
  | nil
  | cons {Dst : Type} (rel : Relation Src Dst) (nested : IncludeTree Dst) (rest : IncludeTree Src)
```

- `WithIncludes Src tree` still computes the exact Lean result type at compile time, including nested children.
- In PostgreSQL, `.many` includes can be fetched via `LEFT JOIN LATERAL (SELECT json_agg(...) ...)` or batched `WHERE id = ANY($1)` queries and decoded directly into `WithIncludes`.

## Ergonomic Accessors

Tuple indexing (`.1`, `.2`) gets awkward beyond 2 includes. Two ways to improve it:
- **Membership proof lookup**: `withIncludes.get Invoice.rowsRel` using a `List.Mem` / `Elem` proof synthesized automatically by `by decide` or `simp`.
- **Named view structs**: for common shapes (e.g., `InvoiceWithRows`), generate or define a flat record alias.

## Revisiting Cyclic Relation Placement

If defining `Customer.invoicesRel` inside `Invoice.lean` feels backwards later:
- Moving `inverse : Option String` onto `Invoice.customerRel` avoids defining `Customer.*` symbols in `Invoice.lean`.
- Or a single `InvoicingService/Models.lean` / `schema` block keeps all entities and both directions of every relation together.
