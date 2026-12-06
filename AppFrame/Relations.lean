module

namespace AppFrame.Relations

public inductive Cardinality where
  | one
  | optionalOne
  | many
  deriving Repr, BEq, DecidableEq

@[expose]
public def Cardinality.ResultType (Dst : Type) : Cardinality → Type
  | .one => Dst
  | .optionalOne => Option Dst
  | .many => List Dst

public structure Relation (Src Dst : Type) where
  name : String
  cardinality : Cardinality
  includable : Bool := false
  joinColumns : List (String × String) := []
  deriving Repr, BEq, DecidableEq

public structure IncludeSpec (Src : Type) where
  {Dst : Type}
  rel : Relation Src Dst

public abbrev IncludeSpec.Result {Src : Type} (spec : IncludeSpec Src) : Type :=
  spec.rel.cardinality.ResultType spec.Dst

@[expose]
public def IncludedValues {Src : Type} : List (IncludeSpec Src) → Type
  | [] => Unit
  | [spec] => spec.Result
  | spec :: rest => spec.Result × IncludedValues rest

public structure WithIncludes (Src : Type) (includes : List (IncludeSpec Src)) where
  entity : Src
  included : IncludedValues includes

end AppFrame.Relations
