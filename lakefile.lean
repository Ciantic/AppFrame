import Lake
open Lake DSL

package AppFrame where
  version := v!"0.1.0"

extern_lib http_server pkg := do
  Job.async do
    proc {
      cmd := "cargo"
      args := #["build", "--release", "-p", "http_server"]
      cwd := some pkg.dir
    }
    return pkg.dir / "target" / "release" / nameToStaticLib "http_server"

extern_lib sqlx_lean_lib pkg := do
  Job.async do
    proc {
      cmd := "cargo"
      args := #["build", "--release", "-p", "sqlx_lean_lib"]
      cwd := some pkg.dir
    }
    return pkg.dir / "target" / "release" / nameToStaticLib "sqlx_lean_lib"

extern_lib pgtest_server pkg := do
  Job.async do
    proc {
      cmd := "cargo"
      args := #["build", "--release", "-p", "pgtest-server"]
      cwd := some pkg.dir
    }
    return pkg.dir / "target" / "release" / nameToStaticLib "pgtest_server"

@[default_target]
lean_lib AppFrame.Postgres

@[default_target]
lean_lib AppFrame.Common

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

lean_exe «common-tests» where
  root := `AppFrame.Common.Tests

lean_exe «invoicing-service-tests» where
  root := `ExampleBackend.InvoicingService.Tests

lean_exe «user-service-tests» where
  root := `AppFrame.UserService.Tests

lean_exe «runner-tests» where
  root := `AppFrame.Runner.Tests

@[test_driver]
lean_exe tests where
  root := `Tests
