module

public import AppFrame.Validation
public import AppFrame.Primitive

namespace AppFrame.Primitives
public structure LanguageCode where
  value : String
  deriving Primitive

namespace LanguageCode

public instance : AppFrame.Zod.HasZodSpec LanguageCode where
  spec := AppFrame.Zod.ZodSpec.string
    |>.pattern "^[a-zA-Z]{2}$"
        "invalid_language_code" "must be a 2-letter ISO 639-1 language code"
    |>.brand "LanguageCode" (some "ISO 639-1 language code.")
    |>.wrap (·.value) (fun v => ⟨v⟩)

public def validate (lc : LanguageCode) : AppFrame.Validation.Validate LanguageCode :=
  AppFrame.Validation.validate lc

public def parse (s : String) : AppFrame.Validation.Validate LanguageCode :=
  AppFrame.Validation.validate ({ value := s } : LanguageCode)

end LanguageCode

end AppFrame.Primitives