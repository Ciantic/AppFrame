module

public import AppFrame.Schema.Core

namespace AppFrame.Schema

/-- Errors raised when registering or validating schemas in a `SchemaRegistry`. -/
public inductive SchemaRegistryError where
  | nameConflict (name : String) (existing : SchemaExpr) (incoming : SchemaExpr)
  | unresolvedRef (name : String) (referencedBy : String)
  deriving Repr, BEq

public instance : ToString SchemaRegistryError where
  toString
    | .nameConflict name existing incoming =>
      s!"Schema name conflict for '{name}': existing '{existing.describe}' vs incoming '{incoming.describe}'"
    | .unresolvedRef name referencedBy =>
      s!"Unresolved schema ref '{name}' referenced by '{referencedBy}'"

/-- Deduplicated, dependency-ordered registry of named schema definitions. -/
public structure SchemaRegistry where
  defs : Array NamedSchemaDef := #[]
  deriving Repr, BEq

namespace SchemaRegistry

/-- An empty `SchemaRegistry`. -/
public def empty : SchemaRegistry := {}

/-- Number of named schema definitions in the registry. -/
public def size (reg : SchemaRegistry) : Nat :=
  reg.defs.size

/-- Return `true` if the registry contains no schema definitions. -/
public def isEmpty (reg : SchemaRegistry) : Bool :=
  reg.defs.isEmpty

/-- Look up a registered definition by its schema name. -/
public def find? (reg : SchemaRegistry) (name : String) : Option NamedSchemaDef :=
  reg.defs.find? (·.name == name)

/-- Return all registered schema names in dependency order. -/
public def names (reg : SchemaRegistry) : Array String :=
  reg.defs.map (·.name)

private def addNamedDef (reg : SchemaRegistry) (defn : NamedSchemaDef) :
    Except SchemaRegistryError SchemaRegistry :=
  match reg.defs.findIdx? (·.name == defn.name) with
  | none =>
    .ok { defs := reg.defs.push defn }
  | some idx =>
    match reg.defs[idx]? with
    | none =>
      .ok { defs := reg.defs.push defn }
    | some existing =>
      if existing.definition != defn.definition then
        .error (.nameConflict (name := defn.name) (existing := existing.definition) (incoming := defn.definition))
      else if existing.description.isNone && defn.description.isSome then
        .ok { defs := reg.defs.setIfInBounds idx { existing with description := defn.description } }
      else
        .ok reg

/-- Register all `.named` schemas reachable from `expr` in post-order (dependencies before dependents),
failing if a name is registered with a different definition. -/
public partial def register (reg : SchemaRegistry) (expr : SchemaExpr) :
    Except SchemaRegistryError SchemaRegistry :=
  match expr with
  | .regex inner _ _ | .min inner _ | .max inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ =>
    register reg inner
  | .record k v => do
    let reg ← register reg k
    register reg v
  | .tuple elems | .union elems | .discriminatedUnion _ elems =>
    elems.foldlM register reg
  | .object fields catchall => do
    let reg ← fields.foldlM (fun acc (_, el, _) => register acc el) reg
    match catchall with
    | none => pure reg
    | some ca => register reg ca
  | .named name defn desc => do
    let reg ← register reg defn
    addNamedDef reg { name, definition := defn, description := desc }
  | _ =>
    .ok reg

/-- Register all `.named` schemas reachable from an array of `SchemaExpr`s. -/
public def registerAll (reg : SchemaRegistry) (exprs : Array SchemaExpr) :
    Except SchemaRegistryError SchemaRegistry :=
  exprs.foldlM register reg

/-- Register the `Schema` of a Lean type `α` (and all its nested named dependencies). -/
public def registerType (reg : SchemaRegistry) (α : Type) [Schema α] :
    Except SchemaRegistryError SchemaRegistry :=
  reg.register (Schema.schema α)

/-- Merge two registries, preserving dependency order and failing on conflicting definitions. -/
public def merge (a b : SchemaRegistry) : Except SchemaRegistryError SchemaRegistry :=
  b.defs.foldlM addNamedDef a

/-- Verify that every `.recursiveRef` inside registered schema definitions resolves to a definition in `reg`. -/
public def validateRefs (reg : SchemaRegistry) : Except SchemaRegistryError Unit := do
  for d in reg.defs do
    for refName in d.definition.collectRecursiveRefTargets do
      if reg.find? refName |>.isNone then
        throw (.unresolvedRef (name := refName) (referencedBy := d.name))
  pure ()

end SchemaRegistry

end AppFrame.Schema
