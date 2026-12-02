module

namespace AppFrame.Runner.RegEx

private opaque RegExPointed : NonemptyType

/-- Opaque compiled ECMA-262 regular expression backed by `corvus-regex-ecma262`. -/
public def RegEx : Type := RegExPointed.type

public instance : Nonempty RegEx := RegExPointed.property

/-- Compile an ECMA-262 regular expression pattern with optional JS flags (e.g. `"i"`, `"u"`). -/
@[extern "ecma_regex_compile"]
public opaque compile (pattern : @& String) (flags : @& String := "") : Except String RegEx

/-- Test whether `input` matches the compiled `RegEx`. -/
@[extern "ecma_regex_is_match"]
public opaque RegEx.isMatch (re : @& RegEx) (input : @& String) : Bool

/-- Compile `pattern` (cached in FFI) and test whether `input` matches it. -/
public def isMatch (pattern : String) (input : String) (flags : String := "") : Except String Bool :=
  (·.isMatch input) <$> compile pattern flags

end AppFrame.Runner.RegEx
