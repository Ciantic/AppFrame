# Relations and Navigation

Table structures are kept flat (foreign-key IDs only) and navigation properties are modeled declaratively using `AppFrame.Relations.Relation` and `AppFrame.Relations.WithIncludes` in `AppFrame/Relations.lean`.

## Core Types (`AppFrame/Relations.lean`)

- `Cardinality`: `.one`, `.optionalOne`, `.many`
- `Cardinality.ResultType (Dst : Type)`: maps `.one => Dst`, `.optionalOne => Option Dst`, `.many => List Dst`
- `Relation (Src Dst : Type)`: `{ name : String, cardinality : Cardinality, includable : Bool := false }`
- `IncludeSpec (Src : Type)`: existential wrapper `{ {Dst : Type}, rel : Relation Src Dst }`
- `IncludedValues {Src : Type} : List (IncludeSpec Src) → Type`: computes the tuple/single type for a list of included relations
- `WithIncludes (Src : Type) (includes : List (IncludeSpec Src))`: `{ entity : Src, included : IncludedValues includes }`

### Example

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

## Currently Defined Relations

Relations are currently placed in the FK-owning (child) model file:

- `UserService/Models/Membership.lean`:
  - `Membership.userRel` (`Membership → User`, `.one`)
  - `Membership.tenantRel` (`Membership → Tenant`, `.one`)
  - `User.membershipsRel` (`User → Membership`, `.many`)
- `InvoicingService/Models/Invoice.lean`:
  - `Invoice.tenantRel` (`Invoice → AppFrame.UserService.Tenant`, `.one`)
  - `Invoice.customerRel` (`Invoice → Customer`, `.optionalOne`, `includable := true`)
  - `Customer.invoicesRel` (`Customer → Invoice`, `.many`, `includable := true`)
  - `Invoice.sellerRel` (`Invoice → Seller`, `.optionalOne`)
- `InvoicingService/Models/InvoiceRow.lean`:
  - `Invoice.rowsRel` (`Invoice → InvoiceRow`, `.many`, `includable := true`)
- `InvoicingService/Models/InvoiceSent.lean`:
  - `InvoiceSent.tenantRel` (`InvoiceSent → AppFrame.UserService.Tenant`, `.one`)
  - `InvoiceSent.invoiceRel` (`InvoiceSent → Invoice`, `.one`)
- `InvoicingService/Models/InvoiceRowSent.lean`:
  - `InvoiceSent.rowsRel` (`InvoiceSent → InvoiceRowSent`, `.many`, `includable := true`)

## Import-Cycle Constraint & Open Placement Options

Because Lean forbids circular imports and `Invoice.lean` imports `Customer.lean` (for `CustomerId`), `Customer.lean` cannot import `Invoice.lean`. Consequently, `Customer.invoicesRel` cannot live in `Customer.lean` as long as `Customer` and `Invoice` are in separate files (and similarly for `User.membershipsRel`).

Options to revisit later:
1. **Current (FK-owning file holds both directions)**: Simple, no extra files, though inverse relations (`Customer.invoicesRel`) live in the child file (`Invoice.lean`).
2. **Inverse metadata on the FK relation**: Keep only `Invoice.customerRel` in `Invoice.lean` with an `inverse : Option String` (or `Relation.reverse` helper) instead of defining `Customer.*` symbols inside `Invoice.lean`.
3. **One `Models.lean` per service (or a separate `Relations.lean`)**: All models and relations for a service live in a single file so neither entity file is polluted by the other's definitions.
4. **Extract `*Id` wrappers into `Ids.lean`**: Breaks the `CustomerId` dependency so the aggregate root can import the child, though whichever direction is chosen, the other direction still has to live in the importing file.
