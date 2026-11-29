import Common
import InvoicingService
import UserService

def main : IO Unit := do
  IO.println Common.appName
  IO.println InvoicingService.status
  IO.println UserService.status
