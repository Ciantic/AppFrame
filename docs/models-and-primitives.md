# Models and Primitives

All models and primitives are plain Lean 4 `structure`s without database, validation, or endpoint attributes. JSON serialization/deserialization and standard instances are derived directly on every primitive and model via composite derivers in [Common/Deriving/](../Common/Deriving.lean):

- Single-field primitives and `*Id` wrappers derive `Common.Primitive` (`Repr`, `BEq`, `Common.ToJsonTransparent`, `Common.FromJsonTransparent`, plus `DecidableEq` and `Hashable` when supported), so they serialize as their inner scalar value rather than `{"value": ...}`.
- Multi-field models derive `Common.Model` (`Repr`, `BEq`, `Lean.ToJson`, `Lean.FromJson`, plus `DecidableEq` and `Hashable` when supported).
- [Common/Json.lean](../Common/Json.lean) provides `Lean.ToJson` / `Lean.FromJson` instances for `Int64`, `Std.Time.Timestamp` (ISO-8601 UTC), and `Std.Time.PlainDate` (`YYYY-MM-DD`).

## Primitives

### `Common` (`Common/Primitives/`)
- `Common.Uuid` (`value : String`) — `deriving Repr, BEq, DecidableEq`
- `Common.EmailAddress` (`value : String`) — `deriving Repr, BEq, DecidableEq`
- `Common.LanguageCode` (`value : String`) — `deriving Repr, BEq, DecidableEq`
- `Common.Version` (`value : Int64 := 0`) — `deriving Repr, BEq, DecidableEq`
- `Common.CreatedAt` (`value : Std.Time.Timestamp`) — `deriving Repr, BEq, DecidableEq`
- `Common.UpdatedAt` (`value : Std.Time.Timestamp`) — `deriving Repr, BEq, DecidableEq`
- `Common.DeletedAt` (`value : Option Std.Time.Timestamp := none`) — `deriving Repr, BEq, DecidableEq`

### `UserService` (`UserService/Primitives/`)
- `UserService.SessionToken` (`value : String`) — `deriving Common.Primitive`

### `InvoicingService` (`InvoicingService/Primitives/`)
- `InvoicingService.Money` (`amount : Float`) — `deriving Repr, BEq`
- `InvoicingService.TaxRate` (`value : Float`) — `deriving Repr, BEq`

## Models

### `UserService` (`UserService/Models/`)
- `Tenant.lean`: `TenantId` (`value : Common.Uuid`), `Tenant` (`id`, `name`)
- `User.lean`: `UserId` (`value : Common.Uuid`), `User` (`id`, `userName`, `email`, `displayName`)
- `Role.lean`: `RoleId` (`value : Common.Uuid`), `Role` (`id`, `name`)
- `Membership.lean`: `Membership` (`userId`, `tenantId`, `permissions : List String`)
- `UserSession.lean`: `UserSessionId` (`value : Common.Uuid`), `UserSession` (`id`, `userId`, `tokenHash`, `expiresAt`, `revokedAt`, `createdAt`, `updatedAt`)

### `InvoicingService` (`InvoicingService/Models/`)
- `Seller.lean`: `SellerId`, `Seller`
- `Customer.lean`: `CustomerId`, `Customer`
- `Invoice.lean`: `InvoiceId`, `Invoice`
- `InvoiceRow.lean`: `InvoiceRowId`, `InvoiceRow`
- `InvoiceSent.lean`: `InvoiceSentId`, `InvoiceSent`
- `InvoiceRowSent.lean`: `InvoiceRowSentId`, `InvoiceRowSent`

## Current Simplifications (First Pass)

- **No attributes / annotations**: EF Core, validation, JSON, and endpoint attributes from `ExampleInvoicingApp` are omitted for now.
- **Numeric types use `Float`**: `Money.amount`, `TaxRate.value`, `InvoiceRow.quantity`, and `InvoiceRowSent.quantity` use `Float` instead of fixed-point `Int` scaling. Because `Float` does not have `DecidableEq` in Lean 4, structures containing `Float` derive `Repr, BEq` only.
- **`Uuid` as `String`**: `Common.Uuid` wraps `String` rather than a 128-bit representation.
- **Dates, timestamps, and versions**:
  - Audit timestamps use `Common.CreatedAt`, `Common.UpdatedAt`, and `Common.DeletedAt` (wrapping `Std.Time.Timestamp`); other timestamps (`sentAt`, `InvoiceSent.issueDate`, `InvoiceSent.dueDate`) use `Std.Time.Timestamp`.
  - Calendar dates (`Invoice.issueDate`, `Invoice.dueDate`) use `Std.Time.PlainDate`.
  - Optimistic concurrency `version` uses `Common.Version` (`value : Int64 := 0`).
- **Minimal `User` and `Role`**: ASP.NET Identity columns are omitted; `User` has only `id`, `userName`, `email`, and `displayName`, and `Role` has `id` and `name`.
- **No direct navigation fields**: Cyclic/EF navigation properties are represented separately via `Common.Relation` (see [relations.md](relations.md)).
