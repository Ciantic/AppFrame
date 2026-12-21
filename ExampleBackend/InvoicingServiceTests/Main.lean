module

import AppFrameTests.Harness
import ExampleBackend.InvoicingServiceTests.Primitives
import ExampleBackend.InvoicingServiceTests.Models
import ExampleBackend.InvoicingServiceTests.Postgres
import ExampleBackend.InvoicingServiceTests.Mockdata
import AppFrame.FFI.PgtestServer
import AppFrame.Postgres
import AppFrame.SQLx

private def suites : List AppFrameTests.Harness.TestSuite := [
  ExampleBackend.InvoicingServiceTests.Primitives.suite,
  ExampleBackend.InvoicingServiceTests.Models.suite,
  ExampleBackend.InvoicingServiceTests.Postgres.suite
]

public def main (args : List String) : IO Unit := do
  let opts ← AppFrameTests.Harness.parseArgs args
  if opts.dbOnly then
    let url ← AppFrame.FFI.PgtestServer.start
    AppFrame.SQLx.withPool (target := .postgres) url fun pool =>
      AppFrameTests.Harness.runSuites [ExampleBackend.InvoicingServiceTests.Mockdata.dbSuite pool] opts
  else
    AppFrameTests.Harness.runSuites suites opts
