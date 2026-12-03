module

import AppFrameTests.Harness
import ExampleBackend.InvoicingServiceTests.Primitives
import ExampleBackend.InvoicingServiceTests.Models
import ExampleBackend.InvoicingServiceTests.Postgres

private def suites : List AppFrameTests.Harness.TestSuite := [
  ExampleBackend.InvoicingServiceTests.Primitives.suite,
  ExampleBackend.InvoicingServiceTests.Models.suite,
  ExampleBackend.InvoicingServiceTests.Postgres.suite
]

public def main (args : List String) : IO Unit := do
  let opts ← AppFrameTests.Harness.parseArgs args
  AppFrameTests.Harness.runSuites suites opts
