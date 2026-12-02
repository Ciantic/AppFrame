import Lake
open Lake DSL

package AppFrame where
  version := v!"0.1.0"

extern_lib runner_ffi pkg := do
  Job.async do
    proc {
      cmd := "cargo"
      args := #["build", "--frozen", "--quiet", "--release", "-p", "runner_ffi"]
      cwd := some pkg.dir
    }
    return pkg.dir / "target" / "release" / nameToStaticLib "runner_ffi"

@[default_target]
lean_lib AppFrame.Postgres

@[default_target]
lean_lib AppFrame

@[default_target]
lean_lib AppFrame.UserService

@[default_target]
lean_lib AppFrame.Runner

@[default_target]
lean_lib ExampleBackend.InvoicingService

@[default_target]
lean_exe «example-backend» where
  root := `ExampleBackend.Main

@[default_target]
lean_exe «example-http-minimal» where
  root := `ExampleHttpMinimal.Main

@[default_target]
lean_exe «example-sqlx-minimal» where
  root := `ExampleSQLxMinimal.Main

@[default_target]
lean_exe «example-http-and-db» where
  root := `ExampleHttpAndDb.Main

@[default_target]
lean_exe «example-transactional-batching» where
  root := `ExampleTransactionalBatching.Main

@[default_target]
lean_exe «example-user-service» where
  root := `ExampleUserService.Main

lean_exe «appframe-tests» where
  root := `AppFrame.Tests

lean_exe «invoicing-service-tests» where
  root := `ExampleBackend.InvoicingService.Tests

lean_exe «user-service-tests» where
  root := `AppFrame.UserService.Tests

lean_exe «runner-tests» where
  root := `AppFrame.Runner.Tests

lean_exe «permissions-tests» where
  root := `AppFrame.UserService.Permissions.Tests

@[test_driver]
lean_exe tests where
  root := `Tests
