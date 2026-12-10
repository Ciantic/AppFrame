module

namespace AppFrame.Relations

/-- Referential action for foreign keys. -/
public inductive OnDeleteAction where
  | noAction
  | restrict
  | cascade
  | setNull
  | setDefault
  deriving Repr, BEq, DecidableEq

namespace OnDeleteAction

public def toSql : OnDeleteAction → String
  | .noAction => "NO ACTION"
  | .restrict => "RESTRICT"
  | .cascade => "CASCADE"
  | .setNull => "SET NULL"
  | .setDefault => "SET DEFAULT"

public instance : ToString OnDeleteAction where
  toString := toSql

end OnDeleteAction

/-- Configuration for a database foreign key derived from a `Relation`. -/
public structure ForeignKeyConfig where
  onDelete : OnDeleteAction := .noAction
  name : Option String := none
  index : Bool := true
  tenantScoped : Bool := true
  deriving Repr, BEq, DecidableEq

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
  foreignKey : Option ForeignKeyConfig := none
  deriving Repr, BEq, DecidableEq

/-- Construct the inverse relation from `Dst` to `Src` by swapping `joinColumns`
and clearing `foreignKey` (inverse edges do not own a foreign key). -/
@[expose]
public def Relation.inverse {Src Dst : Type} (rel : Relation Src Dst)
    (name : String) (cardinality : Cardinality := .many) (includable : Bool := false) :
    Relation Dst Src :=
  { name
    cardinality
    includable
    joinColumns := rel.joinColumns.map fun (l, r) => (r, l)
    foreignKey := none }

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
