# Future: Navigations & Includes

> [!NOTE]
> This note outlines unimplemented design ideas for extending [AppFrame/Relations.lean](../../AppFrame/Relations.lean) from flat `WithIncludes` metadata into nested includes and SQL join loading.

## Enriching `Relation` with Join Keys

Currently `AppFrame.Relations.Relation Src Dst` stores `name`, `cardinality`, and `includable`. Adding explicit `joinColumns : List (String × String)` (such as `[("tenantId", "tenantId"), ("customerId", "id")]`) and `inverse : Option String` would let the same relation definition drive both `LEFT JOIN` / lateral subqueries and `AppFrame.Postgres.ForeignKey` metadata.

## Nested `IncludeTree` and Ergonomic Accessors

Replacing the flat `List (IncludeSpec Src)` with a recursive tree (`IncludeTree Src`) would let callers express multi-level shapes like `Customer → Invoices → Rows` while still computing the exact Lean result type at compile time. In PostgreSQL, `.many` branches can be loaded via `LEFT JOIN LATERAL (SELECT json_agg(...) ...)` or batched `ANY($1)` queries.

Beyond two includes, tuple indexing (`.1`, `.2`) becomes awkward; a membership-proof accessor (`withIncludes.get Invoice.rowsRel` synthesized by `by decide`) or named view structs would keep call sites readable.

## Revisiting Inverse Relation Placement

Right now, Lean's acyclic import rules require inverse relations like `Customer.invoicesRel` to live in the child file (`Invoice.lean`). Storing `inverse : Option String` directly on `Invoice.customerRel`—or grouping a service's models and relations into a single module—would avoid defining `Customer.*` symbols inside child modules.
