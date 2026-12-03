module

import AppFrame.Runner.PgtestServer
import AppFrame.Runner.SQLx
import AppFrameTests.Harness
import AppFrameTests.Primitives
import AppFrameTests.Json
import AppFrameTests.Validation
import AppFrameTests.Zod
import AppFrameTests.InductivePrimitives
import AppFrameTests.Postgres
import AppFrameTests.Runner.RegEx
import AppFrameTests.Runner.State
import AppFrameTests.Runner.HTTPServer
import AppFrameTests.Runner.SQLx
import AppFrameTests.Runner.Batching
import AppFrameTests.UserService.Models
import AppFrameTests.UserService.Permissions
import AppFrameTests.UserService.PermissionsDb

private def unitSuites : List AppFrameTests.Harness.TestSuite := [
  AppFrameTests.Primitives.suite,
  AppFrameTests.Json.suite,
  AppFrameTests.Validation.suite,
  AppFrameTests.Zod.suite,
  AppFrameTests.InductivePrimitives.suite,
  AppFrameTests.Postgres.suite,
  AppFrameTests.Runner.RegEx.suite,
  AppFrameTests.Runner.State.suite,
  AppFrameTests.Runner.HTTPServer.suite,
  AppFrameTests.UserService.Models.suite,
  AppFrameTests.UserService.Permissions.suite
]

private def dbSuites (pool : AppFrame.Runner.SQLx.Pool) : List AppFrameTests.Harness.TestSuite := [
  AppFrameTests.Runner.SQLx.dbSuite pool,
  AppFrameTests.Runner.Batching.dbSuite pool,
  AppFrameTests.UserService.PermissionsDb.dbSuite pool
]

public def main (args : List String) : IO Unit := do
  let opts ← AppFrameTests.Harness.parseArgs args
  if opts.unitOnly then
    AppFrameTests.Harness.runSuites unitSuites opts
  else
    let url ← AppFrame.Runner.PgtestServer.start
    AppFrame.Runner.SQLx.withPool url (config := { maxConnections := 4, minConnections := 1 }) fun pool =>
      AppFrameTests.Harness.runSuites (unitSuites ++ dbSuites pool) opts
