module

public import AppFrame

open AppFrame

namespace InvoicingService

public structure Money where
  amount : Float
  deriving Primitive

public instance : AppFrame.Zod.HasZodSpec Money where
  spec := AppFrame.Zod.ZodSpec.float
    |>.finite "invalid_money" "must be a finite number"
    |>.brand "Money"
    |>.wrap (·.amount) (fun v => ⟨v⟩)

end InvoicingService
