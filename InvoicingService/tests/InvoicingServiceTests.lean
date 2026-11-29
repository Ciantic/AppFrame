import InvoicingService

def main : IO Unit := do
  let expected := "InvoicingService ready (AppFrame) 2"
  if InvoicingService.status != expected then
    throw <| IO.userError s!"FAIL [InvoicingService.status]: expected '{expected}', got '{InvoicingService.status}'"
  IO.println "InvoicingService tests passed."
