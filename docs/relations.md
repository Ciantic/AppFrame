# Relations and Navigation

Database models in `AppFrame` stay flat—tables store foreign-key IDs rather than nested objects or cyclic references. To describe navigable associations and loaded relationships without polluting table structs, [AppFrame/Relations.lean](../AppFrame/Relations.lean) models relations as values.

## `Relation` and `WithIncludes`

A `Relation Src Dst` pairs a name with a `Cardinality` (`.one`, `.optionalOne`, or `.many`) and an `includable` flag. `WithIncludes Src includes` takes a list of `IncludeSpec Src` values and computes the exact Lean type of the loaded navigations at compile time:

- `.one` → `Dst`
- `.optionalOne` → `Option Dst`
- `.many` → `List Dst`

```lean
let invoiceWithDetails : AppFrame.Relations.WithIncludes InvoicingService.Invoice
    [⟨InvoicingService.Invoice.customerRel⟩, ⟨InvoicingService.Invoice.rowsRel⟩] := {
  entity := invoice
  included := (some customer, [row])
}

let customerWithInvoices : AppFrame.Relations.WithIncludes InvoicingService.Customer
    [⟨InvoicingService.Customer.invoicesRel⟩] := {
  entity := customer
  included := [invoice]
}
```

## Where Relations Live (Import-Cycle Constraint)

Lean forbids circular module imports. Because `Invoice.lean` imports `Customer.lean` (for `CustomerId`), `Customer.lean` cannot import `Invoice.lean`. As a result, both `Invoice.customerRel` and the inverse `Customer.invoicesRel` currently live in the foreign-key-owning child file ([Invoice.lean](../ExampleBackend/InvoicingService/Models/Invoice.lean)), and `User.membershipsRel` similarly lives in [Membership.lean](../AppFrame/UserService/Models/Membership.lean).

## Current Limitations

- `WithIncludes` currently models a flat list of immediate relations rather than nested include trees (e.g. `Customer → Invoices → Rows`).
- `Relation` now supports `joinColumns : List (String × String)` for batched split-query `include` execution via `QueryGraph` and `queryProjections` (see [querying.md](querying.md)). Typed `WithIncludes` SQL loading is still planned in [future/navigations-and-includes.md](future/navigations-and-includes.md).
