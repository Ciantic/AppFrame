# Project Layout

`AppFrame` uses a **single root Lake package** (`lakefile.toml`) with multiple `[[lean_lib]]` and `[[lean_exe]]` targets.

## Why a Single Root Package

In Lean 4 / Lake, module names map 1-to-1 to file paths relative to `srcDir`:

- `import Common` → `Common.lean`
- `import Common.Primitives.Uuid` → `Common/Primitives/Uuid.lean`

When `Common`, `UserService`, and `InvoicingService` were separate Lake sub-packages with `srcDir = "src"`, this caused a `Common/src/Common/...` directory stutter and separate `.lake` caches/manifests. Flattening to a single root package removes the extra nesting and keeps one `lakefile.toml`, `lean-toolchain`, and `.lake/` cache.

**Trade-off:** Lake does not enforce inter-library import direction between `[[lean_lib]]` targets inside the same package (e.g., preventing `Common` from importing `InvoicingService`), unlike separate Lake packages.

## Targets (`lakefile.toml`)

- **Libraries (`[[lean_lib]]`)**: `Common`, `Postgres`, `UserService`, `InvoicingService`
- **Executables (`[[lean_exe]]`)**:
  - `test-backend` (`TestBackend.Main`)
  - `common-tests` (`Tests.CommonTests`)
  - `invoicing-service-tests` (`Tests.InvoicingServiceTests`)
  - `user-service-tests` (`Tests.UserServiceTests`)
  - `tests` (`Tests`, test driver running all suites)

## Directory Tree

```text
AppFrame/
├── lakefile.toml
├── lean-toolchain          # leanprover/lean4:v4.36.0
├── run.sh
├── Common.lean
├── Common/
│   ├── Json.lean
│   ├── Deriving.lean
│   ├── Deriving/
│   │   ├── Basic.lean
│   │   ├── JsonTransparent.lean
│   │   ├── Primitive.lean
│   │   └── Model.lean
│   ├── Relations.lean
│   ├── Primitives.lean
│   └── Primitives/
│       ├── Uuid.lean
│       ├── EmailAddress.lean
│       ├── LanguageCode.lean
│       ├── Version.lean
│       ├── CreatedAt.lean
│       ├── UpdatedAt.lean
│       └── DeletedAt.lean
├── Postgres.lean
├── Postgres/
│   ├── PgType.lean
│   ├── PgTypes.lean
│   ├── PgTypes/          # 35 base PostgreSQL type wrappers
│   ├── Column.lean
│   ├── Table.lean
│   ├── Deriving.lean
│   └── Deriving/
│       ├── PgType.lean
│       └── Table.lean
├── UserService.lean
├── UserService/
│   ├── Models.lean
│   └── Models/
│       ├── Tenant.lean
│       ├── User.lean
│       ├── Role.lean
│       └── Membership.lean
├── InvoicingService.lean
├── InvoicingService/
│   ├── Primitives.lean
│   ├── Primitives/
│   │   ├── Money.lean
│   │   └── TaxRate.lean
│   ├── Models.lean
│   └── Models/
│       ├── Seller.lean
│       ├── Customer.lean
│       ├── Invoice.lean
│       ├── InvoiceRow.lean
│       ├── InvoiceSent.lean
│       └── InvoiceRowSent.lean
├── TestBackend/
│   └── Main.lean
├── Tests.lean
├── Tests/
│   ├── CommonTests.lean
│   ├── UserServiceTests.lean
│   └── InvoicingServiceTests.lean
└── docs/
```
