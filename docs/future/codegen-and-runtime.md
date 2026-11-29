# Future: Codegen, Auth, Batching & Primitives

Ideas for the remaining `ExampleInvoicingApp` capabilities (`sdk-ts`, authorization, batching, and primitive hardening).

## TypeScript / Zod SDK Emitter

In `ExampleInvoicingApp`, `TypeScriptEmitter` inspects `ITypeScriptType` and model metadata to generate `sdk-ts/src/generated/types.ts` and `operations.ts`.
- In Lean, a pure executable (or `lake` script) can walk the `TableSchema`, `Relation`, and primitive metadata to emit TypeScript types, branded primitives (`Brand<"Money">`, `Brand<"EmailAddress">`), and Zod schemas deterministically.

## Tenant-Scoped Authorization

`Membership.permissions` already holds `{entity}:{action}` strings (e.g., `invoice:patch`, `invoice:query`).
- Define an `Action` inductive (`insert | patch | query`) and typed `Permission` value.
- Endpoint handlers can require a proof or runtime check `HasTenantPermission userId tenantId entity action` before executing SQL.

## Batching & Transactions

`ExampleInvoicingApp` supports multi-operation `/batch` requests inside a single DB transaction:
- Represent a batch as a list of typed operations (`insert`, `patch`, `query`) with `$ref` placeholders for IDs created earlier in the same batch.
- Execute inside `BEGIN ... COMMIT` / `ROLLBACK` on the Postgres connection.

## Hardening Primitives (Replacing First-Pass Simplifications)

- **Fixed-point numerics**: Replace `Float` in `Money`, `TaxRate`, and `Quantity` with integer-scaled `Decimal` types (`cents : Int` for `numeric(14,2)`, `scaled : Int` for `numeric(5,4)`, `milli : Int` for `numeric(12,3)`), restoring `DecidableEq` and exact arithmetic.
- **Validated constructors**: Add smart constructors / `FromJson` decoders for `Uuid`, `EmailAddress`, and `LanguageCode` (trimming, lowercasing, regex/format checks) returning `Except String α`.
- **Unit tests for pure logic**: Because DDL generation, SQL building, TypeScript emission, and validation are pure functions, they can all be tested (and even formally proven) in Lean without external dependencies.
