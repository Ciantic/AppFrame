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
import AppFrameTests.Query
import AppFrameTests.QueryDb
import AppFrameTests.QueryHttp
import AppFrameTests.Insert
import AppFrameTests.InsertDb
import AppFrameTests.InsertHttp
import AppFrameTests.FFI.RegEx
import AppFrameTests.State
import AppFrameTests.HTTP
import AppFrameTests.SQLx
import AppFrameTests.Batching
import AppFrameTests.UserService.Models
import AppFrameTests.UserService.Permissions
import AppFrameTests.UserService.PermissionsDb

private def unitSuites : List AppFrameTests.Harness.TestSuite := [
  AppFrameTests.Primitives.suite,
  AppFrameTests.Json.suite,
  AppFrameTests.Validation.suite,
  AppFrameTests.Schema.suite,
  AppFrameTests.SDK.Zod.suite,
  AppFrameTests.SDK.JsonSchema.suite,
  AppFrameTests.SDK.TypeScript.suite,
  AppFrameTests.InductivePrimitives.suite,
  AppFrameTests.Postgres.suite,
  AppFrameTests.Query.suite,
  AppFrameTests.QueryHttp.suite,
  AppFrameTests.Insert.suite,
  AppFrameTests.InsertHttp.suite,
  AppFrameTests.FFI.RegEx.suite,
  AppFrameTests.State.suite,
  AppFrameTests.HTTP.suite,
  AppFrameTests.UserService.Models.suite,
  AppFrameTests.UserService.Permissions.suite
]

private def dbSuites (pool : AppFrame.SQLx.Pool) : List AppFrameTests.Harness.TestSuite := [
  AppFrameTests.SQLx.dbSuite pool,
  AppFrameTests.QueryDb.dbSuite pool,
  AppFrameTests.QueryHttp.dbSuite pool,
  AppFrameTests.InsertDb.dbSuite pool,
  AppFrameTests.InsertHttp.dbSuite pool,
  AppFrameTests.Batching.dbSuite pool,
  AppFrameTests.UserService.PermissionsDb.dbSuite pool
]

public def main (args : List String) : IO Unit := do
  let opts ← AppFrameTests.Harness.parseArgs args
  if opts.unitOnly then
    AppFrameTests.Harness.runSuites unitSuites opts
  else
    let url ← AppFrame.FFI.PgtestServer.start
    AppFrame.SQLx.withPool url (config := { maxConnections := 4, minConnections := 1 }) fun pool =>
      AppFrameTests.Harness.runSuites (unitSuites ++ dbSuites pool) opts
