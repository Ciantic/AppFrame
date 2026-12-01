# Project Layout

`AppFrame` uses a single root Lake package defined in `lakefile.lean`.

## Module and Namespace Convention

Lean module names map directly to file paths relative to the repository root:

- `import AppFrame.Common` → `AppFrame/Common.lean`
- `import AppFrame.Common.Primitives.Uuid` → `AppFrame/Common/Primitives/Uuid.lean`
- `import AppFrame.Runner.HTTPServer` → `AppFrame/Runner/HTTPServer.lean`

Public declarations follow the same hierarchy as their modules. For example:

- `AppFrame/Common/Deriving/Model.lean` declares `AppFrame.Common.Model`.
- `AppFrame/Postgres/Table.lean` declares `AppFrame.Postgres.Table`.
- `AppFrame/Runner/SQLx.lean` declares `AppFrame.Runner.SQLx.Pool`.
- `AppFrame/UserService/Permissions/Core.lean` declares
  `AppFrame.UserService.Permissions.Principal`.

Consumers can keep source concise with namespace opens:

```lean
open AppFrame
open AppFrame.Runner

def schema := Postgres.Table.schema ExampleModel
def server := HTTPServer.Server.new
```

## Targets

The core `lean_lib` targets are:

- `AppFrame.Common`
- `AppFrame.Postgres`
- `AppFrame.UserService`
- `AppFrame.Runner`
- `ExampleBackend.InvoicingService`, which is an independently removable example

The package also builds the example executables and test driver. The
`InvoicingService` example is not a dependency of the framework libraries or
their tests.

## Directory Overview

```text
AppFrame/
├── lakefile.lean
├── lean-toolchain
├── AppFrame/
│   ├── Common.lean
│   ├── Common/
│   ├── Postgres.lean
│   ├── Postgres/
│   ├── Runner.lean
│   ├── Runner/
│   ├── UserService.lean
│   └── UserService/
├── ExampleBackend/
│   ├── Main.lean
│   └── InvoicingService/
├── ExampleHttpAndDb/
├── ExampleHttpMinimal/
├── ExampleSQLxMinimal/
├── ExampleUserService/
├── Tests.lean
└── docs/
```

Keeping the package root above the `AppFrame/` module directory aligns import
paths, declaration namespaces, and the package name.
