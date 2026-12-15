module

import AppFrame.FFI.PgtestServer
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
import AppFrameTests.Repository.Queryable.HTTP
import AppFrameTests.Repository.Insertable
import AppFrameTests.Repository.Insertable.SQLx
import AppFrameTests.Repository.Insertable.HTTP
import AppFrameTests.Repository.Patchable
import AppFrameTests.Repository.Patchable.SQLx
import AppFrameTests.Repository.Patchable.HTTP
import AppFrameTests.Repository.Mergeable
import AppFrameTests.Repository.Mergeable.SQLx
import AppFrameTests.Repository.Mergeable.HTTP
import AppFrameTests.Repository.Deleteable
import AppFrameTests.Repository.Deleteable.SQLx
import AppFrameTests.Repository.Deleteable.HTTP
import AppFrameTests.Repository.CustomPermissions
import AppFrameTests.FFI.RegEx
import AppFrameTests.State
import AppFrameTests.HTTP
import AppFrameTests.SQLx
import AppFrameTests.Batching
import AppFrameTests.UserService.Models
import AppFrameTests.UserService.Permissions
import AppFrameTests.UserService.Permissions.SQLx

-- Every `@[test]` declaration in the imported modules becomes a suite case;
-- `#collectTests` emits `unitSuites` and `dbSuites pool` from the environment.
#collectTests

public def main (args : List String) : IO Unit := do
  let opts ← AppFrameTests.Harness.parseArgs args
  if opts.unitOnly then
    AppFrameTests.Harness.runSuites unitSuites opts
  else
    let url ← AppFrame.FFI.PgtestServer.start
    AppFrame.SQLx.withPool url (config := { maxConnections := 4, minConnections := 1 }) fun pool =>
      AppFrameTests.Harness.runSuites (unitSuites ++ dbSuites pool) opts
