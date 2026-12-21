module

public import AppFrame.Postgres
public import AppFrame.UserService
public import ExampleBackend.InvoicingService.Database

namespace ExampleBackend

/-- Invoice foreign keys reference tenants, so both services share one pool. -/
public abbrev BusinessDb := AppFrame.Database `business .postgres
  [AppFrame.UserService.schema .postgres, InvoicingService.schema]

end ExampleBackend
