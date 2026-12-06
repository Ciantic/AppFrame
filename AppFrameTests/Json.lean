module

import AppFrame
public import AppFrameTests.Harness

namespace AppFrameTests.Json

open AppFrameTests.Harness

private structure BigNat where
  value : Nat
  deriving Repr, BEq

private instance : Lean.ToJson BigNat where
  toJson b := AppFrame.Json.natAsStringToJson b.value

private instance : Lean.FromJson BigNat where
  fromJson? j := BigNat.mk <$> AppFrame.Json.natAsStringFromJson? j

private instance : AppFrame.Validation.Validatable BigNat where
  validate := pure

private instance : AppFrame.Schema.Schema BigNat where
  schema := AppFrame.Schema.SchemaExpr.natAsString |>.branded "BigNat"

private structure BigNatModel where
  label : String
  amount : BigNat
  deriving AppFrame.Payload

private def testNatAsStringCodec : IO Unit := do
  let hugeNat : BigNat := ⟨123456789012345678901234567890⟩
  assertTrue "BigNat ToJson string" (Lean.toJson hugeNat == Lean.Json.str "123456789012345678901234567890")
  assertJsonRoundtrip "BigNat" hugeNat
  assertTrue "BigNat FromJson rejects empty" ((Lean.fromJson? (α := BigNat) (Lean.Json.str "")).isOk == false)
  assertTrue "BigNat FromJson rejects negative" ((Lean.fromJson? (α := BigNat) (Lean.Json.str "-1")).isOk == false)
  assertTrue "BigNat FromJson rejects alpha" ((Lean.fromJson? (α := BigNat) (Lean.Json.str "12a")).isOk == false)
  assertTrue "BigNat FromJson rejects space" ((Lean.fromJson? (α := BigNat) (Lean.Json.str " 1")).isOk == false)
  assertTrue "BigNat FromJson rejects number" ((Lean.fromJson? (α := BigNat) (Lean.toJson (42 : Nat))).isOk == false)
  let bigModel : BigNatModel := { label := "tx", amount := hugeNat }
  assertJsonRoundtrip "BigNatModel" bigModel

private def testIntAsStringCodecs : IO Unit := do
  assertTrue "intAsString encode" (AppFrame.Json.intAsStringToJson (-42) == Lean.Json.str "-42")
  assertTrue "intAsString decode" ((AppFrame.Json.intAsStringFromJson? (Lean.Json.str "-42")).toOption == some (-42))
  assertTrue "intAsString reject dash" ((AppFrame.Json.intAsStringFromJson? (Lean.Json.str "-")).isOk == false)
  assertTrue "intAsString reject plus" ((AppFrame.Json.intAsStringFromJson? (Lean.Json.str "+1")).isOk == false)

  assertTrue "int64AsString encode min" (AppFrame.Json.int64AsStringToJson Int64.minValue == Lean.Json.str "-9223372036854775808")
  assertTrue "int64AsString decode min" ((AppFrame.Json.int64AsStringFromJson? (Lean.Json.str "-9223372036854775808")).toOption == some Int64.minValue)
  assertTrue "int64AsString reject overflow" ((AppFrame.Json.int64AsStringFromJson? (Lean.Json.str "9223372036854775808")).isOk == false)

public def suite : TestSuite := {
  name := "AppFrame.Json"
  cases := [
    { name := "natAsStringCodec", run := testNatAsStringCodec },
    { name := "intAsStringCodecs", run := testIntAsStringCodecs }
  ]
}

end AppFrameTests.Json
