module

import AppFrame.FFI.PgtestServer
import AppFrame.Postgres
import AppFrame.Sqlite
import AppFrame.SQLx
import AppFrameTests.Harness
import AppFrameTests.Primitives
import AppFrameTests.Json
import AppFrameTests.Validation
import AppFrameTests.Schema
import AppFrameTests.SDK.Zod
import AppFrameTests.SDK.JsonSchema
import AppFrameTests.SDK.TypeScript
import AppFrameTests.InductivePrimitives
import AppFrameTests.Postgres
import AppFrameTests.Repository.Queryable
import AppFrameTests.Repository.Queryable.SQLx
import AppFrameTests.Repository.Queryable.Api
import AppFrameTests.Repository.Insertable
import AppFrameTests.Repository.Insertable.SQLx
import AppFrameTests.Repository.Insertable.Api
import AppFrameTests.Repository.Patchable
import AppFrameTests.Repository.Patchable.SQLx
import AppFrameTests.Repository.Patchable.Api
import AppFrameTests.Repository.Mergeable
import AppFrameTests.Repository.Mergeable.SQLx
import AppFrameTests.Repository.Mergeable.Api
import AppFrameTests.Repository.Deleteable
import AppFrameTests.Repository.Deleteable.SQLx
import AppFrameTests.Repository.Deleteable.Api
import AppFrameTests.Repository.CustomPermissions
import AppFrameTests.FFI.RegEx
import AppFrameTests.State
import AppFrameTests.HTTP
import AppFrameTests.SQLx
import AppFrameTests.Batching
import AppFrameTests.Database
import AppFrameTests.UserService.Models
import AppFrameTests.UserService.Permissions
import AppFrameTests.UserService.Permissions.SQLx
import AppFrameTests.ModelIsolation
import AppFrameTests.Defaults
import AppFrameTests.Sqlite
import AppFrameTests.SqlColumnOverride

-- Every `@[test]` declaration in the imported modules becomes a suite case;
-- `#collectTests` emits `unitSuites` and `dbSuites pool` from the environment.
#collectTests

public def main (args : List String) : IO Unit := do
  let opts ← AppFrameTests.Harness.parseArgs args
  if opts.listOnly then
    AppFrameTests.Harness.runSuites (unitSuites ++ sqliteDbListSuites ++ postgresDbListSuites) opts
    return
  let needUnit := AppFrameTests.Harness.hasMatchingTests unitSuites opts
  let needSqlite := AppFrameTests.Harness.hasMatchingTests sqliteDbListSuites opts
  let needPostgres := AppFrameTests.Harness.hasMatchingTests postgresDbListSuites opts
  let mut summary : AppFrameTests.Harness.RunSummary := {}
  if needUnit then
    summary ← AppFrameTests.Harness.runSuitesAccum unitSuites opts summary
  if needSqlite then
    summary ← AppFrame.SQLx.withPool "sqlite::memory:" (target := .sqlite) fun pool =>
      AppFrameTests.Harness.runSuitesAccum (sqliteDbSuites pool) opts summary
  if needPostgres then
    let url ← AppFrame.FFI.PgtestServer.start
    summary ← AppFrame.SQLx.withPool url (target := .postgres) (config := { maxConnections := some 4, minConnections := 1 }) fun pool =>
      AppFrameTests.Harness.runSuitesAccum (postgresDbSuites pool) opts summary
  AppFrameTests.Harness.finishSummary summary
