# Migrating `AppFrame` to Lean 4 `module`s

`AppFrame` currently uses legacy (non-`module`) Lean files on `leanprover/lean4:v4.36.0`, where all top-level declarations are public by default and all `import`s are re-exported transitively. This guide describes how to migrate the codebase incrementally to Lean 4's modern `module` system.

## Why Migrate

- **Private by default**: Internal helpers, FFI bindings, and implementation details stay encapsulated unless explicitly marked `public`.
- **Explicit public API & imports**: Downstream modules only see what you `public import` and declare `public`, preventing accidental coupling to internal helpers or transitive dependencies.
- **Phase separation (`meta`)**: Metaprogramming (`Lean` compiler imports, deriving handlers, `@[http_route]` elaborators) is isolated to the `meta` phase rather than leaking into runtime binaries.
- **Faster incremental rebuilds**: Changing the body of a non-`@[expose]` `public def` or `private` helper does not invalidate downstream `.olean`s.

---

## Lean 4 `module` Quick Reference

A file opts in to the module system by starting with `module` before any `import`:

```lean
module

public import AppFrame.Common.Validation.Core   -- re-exported to importers
import AppFrame.Runner.HTTPServer.Helpers       -- private to this file
meta import Lean                                -- available only in meta/elaboration code
```

| Construct | Meaning |
| --- | --- |
| `module` | Enables private-by-default visibility and scoped imports for this file. |
| `import M` | Imports `M` privately (not visible in `public` signatures or to downstream importers). |
| `public import M` | Re-exports `M` and allows `M`'s types in this file's `public` signatures. |
| `meta import M` | Imports `M` for compile-time / `meta` code only. |
| `public meta import M` | Needed when `public meta` declarations expose types from `M`. |
| `import all M` | Imports `M` including its `private` declarations (useful for white-box tests). |
| `public def` / `structure` / `class` / `instance` | Exported to importers. |
| `public section ... end` | Marks a block of declarations `public` at once (or use `public:` where appropriate). |
| `@[expose] public def ...` | Exposes the definition body (needed for `abbrev`-like transparency or `decide`/kernel reduction across modules). |
| `meta def` / `public meta def` | Compile-time-only definitions (syntax/macro/attribute/deriving helpers). |

---

## `AppFrame`-Specific Migration Details

### 1. Umbrella Re-Export Modules

Umbrella files only re-export submodules and must switch `import` to `public import`:

- `AppFrame/Common.lean`
- `AppFrame/Common/Primitives.lean`
- `AppFrame/Common/Validation.lean`
- `AppFrame/Common/Deriving.lean`
- `AppFrame/Postgres.lean`
- `AppFrame/Postgres/PgTypes.lean`
- `AppFrame/Postgres/Deriving.lean`
- `AppFrame/Runner.lean`
- `AppFrame/Runner/State.lean`
- `AppFrame/Runner/HTTPServer.lean`
- `AppFrame/UserService.lean`
- `AppFrame/UserService/Models.lean`
- `AppFrame/UserService/Primitives.lean`
- `ExampleBackend/InvoicingService.lean`
- `ExampleBackend/InvoicingService/Models.lean`
- `ExampleBackend/InvoicingService/Primitives.lean`

### 2. `@[http_route]` in `AppFrame/Runner/HTTPServer/Attributes.lean`

Currently, `bindExtract`, `bindExtractJson`, `bindExtractJsonUnvalidated`, `pureText`, `ioText`, `pureJson`, `ioJson`, and `mkRoute` in [Attributes.lean](../AppFrame/Runner/HTTPServer/Attributes.lean) are `private def`. That works in legacy mode because Lean does not block cross-module kernel references to `private` symbols.

Under `module`, cross-module `private` access is strictly enforced:

1. **Move codegen helpers to a `public` `Internal` namespace**:
   Wrap `bindExtract`, `bindExtractJson`, `bindExtractJsonUnvalidated`, `pureText`, `ioText`, `pureJson`, `ioJson`, and `mkRoute` in `public section` inside `namespace HTTPServer.Internal` (or `public def` in `namespace Internal`) so `<decl>.handler` and `<decl>.route` generated in downstream modules can reference them.
2. **Mark elaborator code `meta`**:
   - Use `meta import Lean` (and `public import` for `Core`, `Helpers`, `Json`).
   - Mark `isIOType`, `withExtractorInstances`, `buildDerivedHandler`, `parseHttpRouteConfig`, and `withHandlerBinders` as `meta` (`private meta def` or `meta` section).
   - Keep `syntax (name := http_route) ... : attr` `public` (or inside `public section`) so downstream files can use `@[http_route ...]`.
3. **Preserve target declaration visibility on generated `<decl>.handler` / `<decl>.route`**:
   When `<decl>` is `public` (or `private`), `Lean.addAndCompile` for `<decl>.handler` and `<decl>.route` should match (or mark `<decl>.route` `public` when `<decl>` is exported to another module).

### 3. Custom Deriving Handlers

`AppFrame` registers several deriving handlers via `initialize Lean.Elab.registerDerivingHandler`:

- `AppFrame/Common/Deriving/Basic.lean`, `JsonTransparent.lean`, `Validatable.lean`, `Primitive.lean`, `Model.lean`
- `AppFrame/Postgres/Deriving/PgType.lean`, `Table.lean`
- `AppFrame/Runner/State/Deriving.lean`, `SQLx.lean`

When migrating these files:

1. Use `meta import Lean` and `meta import Lean.Elab.Deriving.Basic`.
2. Mark the `mk*` deriving functions and helper `MetaM`/`CommandElabM` functions as `meta`.
3. **Emit `public instance` when appropriate**:
   For example, `deriving Common.Model`, `deriving Common.Validation.ValidateFields`, `deriving Postgres.Table`, `deriving State.FromState`, and `deriving SQLx.WithTxNestable` use `Lean.Elab.Command.elabCommand` with syntax quotations like `` `(instance : ... where ...) ``. Under `module`, an unannotated `instance` is `private` and invisible outside the defining file!
   - Either emit `public instance` in the deriving handler, or inspect whether the target `declName` is private (`Lean.isPrivateName` / visibility check) and emit `public instance` whenever the type is public.
   - The same applies to `mkModel` in [Model.lean](../AppFrame/Common/Deriving/Model.lean), which runs `` `(deriving instance Repr, BEq, Lean.ToJson, Lean.FromJson, Common.Validation.ValidateFields for $declId) ``.

### 4. FFI Modules

In [SQLx.lean](../AppFrame/Runner/SQLx.lean), [PgtestServer.lean](../AppFrame/Runner/PgtestServer.lean), and [HTTPServer/Core.lean](../AppFrame/Runner/HTTPServer/Core.lean):

- Keep `@[extern "..."]` opaque/private bindings `private` (the default under `module`).
- Mark the safe wrapper types (`Pool`, `TxNestable`, `SqlParam`, `Request`, `Response`, `Server`, `Route`, `FromRequest`, etc.) and safe functions `public`.

### 5. Executables & Tests

- **Executables** (`ExampleHttpMinimal/Main.lean`, `ExampleHttpAndDb/Main.lean`, `ExampleSQLxMinimal/Main.lean`, `ExampleBackend/Main.lean`):
  Only `public def main : IO Unit` needs to be `public`; route handlers and `AppState` can stay `private` (default) unless shared.
- **Tests** (`AppFrame/Common/Tests.lean`, `AppFrame/Runner/Tests.lean`, `AppFrame/UserService/Tests.lean`, `ExampleBackend/InvoicingService/Tests.lean`, `Tests.lean`):
  Only `public def main : IO Unit` needs to be `public`. If a test exercises `private` internals of a module, use `import all <Module>` instead of making internals `public`.

---

## Recommended Migration Order (Bottom-Up)

Lean allows `module` files and legacy non-`module` files to coexist in the same package, so migrate **bottom-up** along the dependency graph:

1. **`AppFrame.Postgres`**: `PgType.lean` → `PgTypes/*.lean` → `Column.lean`, `Ddl.lean`, `Table.lean` → `Deriving/*.lean` → `Postgres.lean`.
2. **`AppFrame.Common`**: `Validation/Core.lean`, `Validation/Combinators.lean`, `Json.lean`, `Relations.lean` → `Deriving/*.lean` → `Primitives/*.lean` → `Common.lean`.
3. **`AppFrame.Runner`**: `State/Core.lean`, `State/Deriving.lean` → `SQLx.lean`, `PgtestServer.lean`, `State/SQLx.lean` → `HTTPServer/Core.lean`, `Helpers.lean`, `Json.lean`, `Attributes.lean`, `Deriving.lean` → `Runner.lean`.
4. **`AppFrame.UserService`**: `Primitives/*.lean` → `Models/*.lean` → `UserService.lean`.
5. **`ExampleBackend.InvoicingService`** and **`Example*` executables**.
6. **Test executables** (`common-tests`, `runner-tests`, `user-service-tests`, `invoicing-service-tests`, `tests`).

---

## Per-File Checklist & Common Errors

For each file:
1. Add `module` as the first line.
2. Change re-exported imports (types appearing in `public` signatures or re-exported by umbrella modules) to `public import`.
3. Change `Lean` / `Lean.Elab` imports used only by macros, attributes, or deriving handlers to `meta import`.
4. Add `public` (or `public section ... end`) to the file's exported types, typeclasses, instances, and functions.
5. Run `lake build` after each small batch of files.

### Common Errors

- **`unknown identifier` / `typeclass instance problem is stuck` in downstream file**:
  A type, function, or `instance` (including derived instances) was left `private` by default, or an umbrella module used `import` instead of `public import`.
- **`invalid reference to private declaration` in `@[http_route]`**:
  A codegen helper in `Attributes.lean` is still `private` instead of `public` in `HTTPServer.Internal`.
- **`declaration is not meta` / phase error**:
  A deriving helper or attribute helper is missing `meta`, or a `Lean` import needs `meta import Lean`.
- **`private` structure fields accessed outside the module**:
  Add `public` to the `structure` (and ensure any field types are `public import`ed); if a `public def` body needs to be unfolded in another module's type/proof, add `@[expose]`.

### Verification

After each migration step and at the end:

```bash
lake build
lake test
```
