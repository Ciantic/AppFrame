module

public import AppFrame

open AppFrame

namespace InvoicingService

public structure TaxRate where
  value : Float
  deriving Primitive

public instance : AppFrame.Zod.HasZodSpec TaxRate where
  spec := AppFrame.Zod.ZodSpec.float
    |>.finite "invalid_tax_rate" "must be a finite number"
    |>.minFloat 0 "invalid_tax_rate" "must be a non-negative number"
    |>.brand "TaxRate"
    |>.wrap (·.value) (fun v => ⟨v⟩)

end InvoicingService
