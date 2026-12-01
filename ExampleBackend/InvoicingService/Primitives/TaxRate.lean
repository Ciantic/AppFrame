module

public import AppFrame

open AppFrame

namespace InvoicingService

public structure TaxRate where
  value : Float
  deriving Primitive

end InvoicingService
