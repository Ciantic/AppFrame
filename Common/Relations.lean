namespace Common

inductive Cardinality where
  | one
  | optionalOne
  | many
  deriving Repr, BEq, DecidableEq

def Cardinality.ResultType (Dst : Type) : Cardinality → Type
  | .one => Dst
  | .optionalOne => Option Dst
  | .many => List Dst

structure Relation (Src Dst : Type) where
  name : String
  cardinality : Cardinality
  includable : Bool := false
  deriving Repr, BEq, DecidableEq

structure IncludeSpec (Src : Type) where
  {Dst : Type}
  rel : Relation Src Dst

abbrev IncludeSpec.Result {Src : Type} (spec : IncludeSpec Src) : Type :=
  spec.rel.cardinality.ResultType spec.Dst

def IncludedValues {Src : Type} : List (IncludeSpec Src) → Type
  | [] => Unit
  | [spec] => spec.Result
  | spec :: rest => spec.Result × IncludedValues rest

structure WithIncludes (Src : Type) (includes : List (IncludeSpec Src)) where
  entity : Src
  included : IncludedValues includes

end Common
