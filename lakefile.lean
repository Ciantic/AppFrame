import Lake
open Lake DSL

package AppFrame where
  version := v!"0.1.0"

-- Downstream drivers can omit the SQLx adapter and its native database dependencies.
private def includeSqlx := (get_config? sqlx) != some "false"

extern_lib appframe_ffi pkg := do
  let features := if !includeSqlx then #[] else
    if pkg.isRoot then #["--features", "sqlx,test-server"] else #["--features", "sqlx"]
  Job.async do
    proc {
      cmd := "cargo"
      args := #["build", "--frozen", "--quiet", "--release", "-p", "appframe_ffi"] ++ features
      cwd := some pkg.dir
    }
    return pkg.dir / "target" / "release" / nameToStaticLib "appframe_ffi"

@[default_target]
lean_lib AppFrame.Sql

@[default_target]
lean_lib AppFrame.Postgres

@[default_target]
lean_lib AppFrame.Sqlite

@[default_target]
lean_lib AppFrame.Planning

@[default_target]
lean_lib AppFrame

@[default_target]
lean_lib AppFrame.UserService

@[default_target]
lean_lib AppFrame.FFI

@[default_target]
lean_lib AppFrame.State

@[default_target]
lean_lib AppFrame.Api

@[default_target]
lean_lib AppFrame.HTTP

@[default_target]
lean_lib AppFrame.SDK

@[default_target]
lean_lib AppFrame.SQLx

@[default_target]
lean_lib AppFrame.Batching

@[default_target]
lean_lib ExampleBackend.InvoicingService

@[default_target]
lean_lib ExampleBackend.Database

@[default_target]
lean_lib ExampleBackend.Mockdata

@[default_target]
lean_lib ExampleBackend.Router

@[default_target]
lean_exe «example-backend» where
  root := `ExampleBackend.Main

@[default_target]
lean_exe «example-backend-generator» where
  root := `ExampleBackend.MainSdkGenerator

@[default_target]
lean_exe «example-backend-queries» where
  root := `ExampleBackend.MainQueries

@[default_target]
lean_exe «example-backend-repository» where
  root := `ExampleBackend.MainRepository

@[default_target]
lean_exe «example-http-minimal» where
  root := `ExampleHttpMinimal.Main

@[default_target]
lean_exe «example-http-middlewares» where
  root := `ExampleHttpMiddlewares.Main

@[default_target]
lean_exe «example-sqlx-minimal» where
  root := `ExampleSQLxMinimal.Main

@[default_target]
lean_exe «example-sqlite-minimal» where
  root := `ExampleSqliteMinimal.Main

@[default_target]
lean_exe «example-http-and-db» where
  root := `ExampleHttpAndDb.Main

@[default_target]
lean_exe «example-transactional-batching» where
  root := `ExampleTransactionalBatching.Main

@[default_target]
lean_exe «example-user-service» where
  root := `ExampleUserService.Main

lean_lib ExampleCustomRepositoryPermissions where
  globs := #[.submodules `ExampleCustomRepositoryPermissions]

@[default_target]
lean_exe «example-custom-repository-permissions» where
  root := `ExampleCustomRepositoryPermissions.Main

@[default_target]
lean_exe «example-http-error-handling» where
  root := `ExampleHttpErrorHandling.Main

lean_lib AppFrameTests

@[test_driver]
lean_exe «appframe-tests» where
  root := `AppFrameTests.Main

lean_lib ExampleBackend.InvoicingServiceTests

lean_exe «invoicing-service-tests» where
  root := `ExampleBackend.InvoicingServiceTests.Main
