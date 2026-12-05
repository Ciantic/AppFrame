module

public import AppFrame.Zod.Core

namespace AppFrame.Zod

/-- Errors raised when registering Zod schemas into a `SchemaRegistry`. -/
public inductive SchemaRegistryError where
  | nameConflict (name : String) (existing : ZodExpr) (incoming : ZodExpr)
  deriving Repr, BEq

public instance : ToString SchemaRegistryError where
  toString
    | .nameConflict name existing incoming =>
      s!"Zod schema name conflict for '{name}': existing '{existing.renderTopLevel}' vs incoming '{incoming.renderTopLevel}'"

/-- Deduplicated, dependency-ordered registry of named Zod v4 schema definitions. -/
public structure SchemaRegistry where
  defs : Array NamedZodDef := #[]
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
public def find? (reg : SchemaRegistry) (name : String) : Option NamedZodDef :=
  reg.defs.find? (·.name == name)

/-- Return all registered schema names in dependency order. -/
public def names (reg : SchemaRegistry) : Array String :=
  reg.defs.map (·.name)

private def addNamedDef (reg : SchemaRegistry) (defn : NamedZodDef) :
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
public partial def register (reg : SchemaRegistry) (expr : ZodExpr) :
    Except SchemaRegistryError SchemaRegistry :=
  match expr with
  | .regex inner _ _ | .min inner _ | .max inner _ | .minBigInt inner _ | .maxBigInt inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ | .lazy inner =>
    register reg inner
  | .record k v | .codec k v _ _ => do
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

/-- Register all `.named` schemas reachable from an array of `ZodExpr`s. -/
public def registerAll (reg : SchemaRegistry) (exprs : Array ZodExpr) :
    Except SchemaRegistryError SchemaRegistry :=
  exprs.foldlM register reg

/-- Register the `ZodSchema` of a Lean type `α` (and all its nested named dependencies). -/
public def registerType (reg : SchemaRegistry) (α : Type) [ZodSchema α] :
    Except SchemaRegistryError SchemaRegistry :=
  reg.register (ZodSchema.schema α)

/-- Merge two registries, preserving dependency order and failing on conflicting definitions. -/
public def merge (a b : SchemaRegistry) : Except SchemaRegistryError SchemaRegistry :=
  b.defs.foldlM addNamedDef a

end SchemaRegistry

end AppFrame.Zod
