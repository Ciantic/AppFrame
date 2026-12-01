module

public import AppFrame

open AppFrame

namespace InvoicingService

public structure Money where
  amount : Float
  deriving Primitive

end InvoicingService
