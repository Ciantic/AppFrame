module

public import Lean.Data.Json
public import Std.Time

namespace AppFrame.Schema

/-- Target-neutral structured AST describing wire and domain schemas.
Emitted to Zod v4 by `AppFrame.SDK.Zod` and designed to support additional targets
such as JSON Schema without coupling core types or HTTP routes to any emitter. -/
public inductive SchemaExpr where
  | string
  | email
  | uuid
  | uuidv7
  | isoDatetime (offset : Bool := true)
  | isoDate
  | isoTime
  | number
  | int
  | bigIntString (min : Option Int := none) (max : Option Int := none)
  | boolean
  | null
  | unknown
  | literal (value : String)
  | enum (values : Array String)
  | regex (inner : SchemaExpr) (pattern : String) (flags : String := "")
  | min (inner : SchemaExpr) (n : Int)
  | max (inner : SchemaExpr) (n : Int)
  | nullable (inner : SchemaExpr)
  | optional (inner : SchemaExpr)
  | exactOptional (inner : SchemaExpr)
  | array (elem : SchemaExpr)
  | record (key : SchemaExpr) (value : SchemaExpr)
  | tuple (elems : Array SchemaExpr)
  | object (fields : Array (String × SchemaExpr × Bool)) (catchall : Option SchemaExpr)
  | union (members : Array SchemaExpr)
  | discriminatedUnion (discriminator : String) (members : Array SchemaExpr)
  | brand (inner : SchemaExpr) (name : String)
  | named (name : String) (definition : SchemaExpr) (description : Option String := none)
  /-- Deferred symbolic reference used to break self- and mutually-recursive cycles.
  Use `.named` (or `schemaOf T`) for normal acyclic dependencies. -/
  | recursiveRef (name : String)
  deriving Inhabited

/-- Convenience field descriptor for building `SchemaExpr.object`. -/
public structure SchemaField where
  name : String
  schema : SchemaExpr
  optional : Bool := false

/-- Named top-level schema definition collected from a `SchemaExpr`. -/
public structure NamedSchemaDef where
  name : String
  definition : SchemaExpr
  description : Option String := none
  deriving Inhabited

public partial def beqSchemaExpr (a b : SchemaExpr) : Bool :=
  let beqArr (xs ys : Array SchemaExpr) : Bool :=
    xs.size == ys.size && (xs.zip ys |>.all fun (x, y) => beqSchemaExpr x y)
  let beqOpt (x y : Option SchemaExpr) : Bool :=
    match x, y with
    | none, none => true
    | some a', some b' => beqSchemaExpr a' b'
    | _, _ => false
  let beqFields (xs ys : Array (String × SchemaExpr × Bool)) : Bool :=
    xs.size == ys.size && (xs.zip ys |>.all fun ((k1, e1, o1), (k2, e2, o2)) =>
      k1 == k2 && o1 == o2 && beqSchemaExpr e1 e2)
  match a, b with
  | .string, .string => true
  | .email, .email => true
  | .uuid, .uuid => true
  | .uuidv7, .uuidv7 => true
  | .isoDatetime o1, .isoDatetime o2 => o1 == o2
  | .isoDate, .isoDate => true
  | .isoTime, .isoTime => true
  | .number, .number => true
  | .int, .int => true
  | .bigIntString lo1 hi1, .bigIntString lo2 hi2 => lo1 == lo2 && hi1 == hi2
  | .boolean, .boolean => true
  | .null, .null => true
  | .unknown, .unknown => true
  | .literal v1, .literal v2 => v1 == v2
  | .enum v1, .enum v2 => v1 == v2
  | .regex i1 p1 f1, .regex i2 p2 f2 => p1 == p2 && f1 == f2 && beqSchemaExpr i1 i2
  | .min i1 n1, .min i2 n2 => n1 == n2 && beqSchemaExpr i1 i2
  | .max i1 n1, .max i2 n2 => n1 == n2 && beqSchemaExpr i1 i2
  | .nullable i1, .nullable i2 => beqSchemaExpr i1 i2
  | .optional i1, .optional i2 => beqSchemaExpr i1 i2
  | .exactOptional i1, .exactOptional i2 => beqSchemaExpr i1 i2
  | .array e1, .array e2 => beqSchemaExpr e1 e2
  | .record k1 v1, .record k2 v2 => beqSchemaExpr k1 k2 && beqSchemaExpr v1 v2
  | .tuple e1, .tuple e2 => beqArr e1 e2
  | .object f1 c1, .object f2 c2 => beqFields f1 f2 && beqOpt c1 c2
  | .union m1, .union m2 => beqArr m1 m2
  | .discriminatedUnion d1 m1, .discriminatedUnion d2 m2 => d1 == d2 && beqArr m1 m2
  | .brand i1 n1, .brand i2 n2 => n1 == n2 && beqSchemaExpr i1 i2
  | .named n1 d1 desc1, .named n2 d2 desc2 => n1 == n2 && desc1 == desc2 && beqSchemaExpr d1 d2
  | .recursiveRef n1, .recursiveRef n2 => n1 == n2
  | _, _ => false

public instance : BEq SchemaExpr where
  beq := beqSchemaExpr

public instance : BEq NamedSchemaDef where
  beq a b := a.name == b.name && a.description == b.description && a.definition == b.definition

namespace SchemaExpr

/-- Build a `SchemaExpr.object` from `SchemaField` values. -/
public def obj (fields : Array SchemaField) (catchall : Option SchemaExpr := none) : SchemaExpr :=
  .object (fields.map fun f => (f.name, f.schema, f.optional)) catchall

/-- Strip outer `.named` and `.brand` layers so wrapper types can apply their own brand. -/
public def unwrapNominal : SchemaExpr → SchemaExpr
  | .named _ defn _ => unwrapNominal defn
  | .brand inner _ => unwrapNominal inner
  | other => other

/-- Wrap an inner schema in a branded `.named` definition, preserving outer `exactOptional` or `nullable`. -/
public def brandPrimitive (name : String) (inner : SchemaExpr) : SchemaExpr :=
  let u := unwrapNominal inner
  match u with
  | .exactOptional x => .named name (.exactOptional (.brand (unwrapNominal x) name))
  | .nullable x => .named name (.nullable (.brand (unwrapNominal x) name))
  | _ => .named name (.brand u name)

/-- Wrap an expression in a branded `.named` schema definition. -/
public def branded (e : SchemaExpr) (name : String) (description : Option String := none) : SchemaExpr :=
  .named (name := name) (definition := .brand (unwrapNominal e) name) (description := description)

/-- Non-negative arbitrary-precision integer encoded as a decimal string on the wire. -/
public def natAsString : SchemaExpr :=
  .bigIntString (min := some 0) (max := none)

/-- Arbitrary-precision integer encoded as a decimal string on the wire. -/
public def intAsString : SchemaExpr :=
  .bigIntString (min := none) (max := none)

/-- Signed 64-bit integer encoded as a decimal string on the wire. -/
public def int64AsString : SchemaExpr :=
  .bigIntString (min := some Int64.minValue.toInt) (max := some Int64.maxValue.toInt)

/-- Compact structural debug summary of a `SchemaExpr`. -/
public partial def describe : SchemaExpr → String
  | .string => "string"
  | .email => "email"
  | .uuid => "uuid"
  | .uuidv7 => "uuidv7"
  | .isoDatetime true => "isoDatetime(offset)"
  | .isoDatetime false => "isoDatetime"
  | .isoDate => "isoDate"
  | .isoTime => "isoTime"
  | .number => "number"
  | .int => "int"
  | .bigIntString lo hi => s!"bigIntString({repr lo}, {repr hi})"
  | .boolean => "boolean"
  | .null => "null"
  | .unknown => "unknown"
  | .literal v => s!"literal({repr v})"
  | .enum vals => s!"enum({repr vals})"
  | .regex inner pat flags => s!"regex({describe inner}, {repr pat}, {repr flags})"
  | .min inner n => s!"min({describe inner}, {n})"
  | .max inner n => s!"max({describe inner}, {n})"
  | .nullable inner => s!"nullable({describe inner})"
  | .optional inner => s!"optional({describe inner})"
  | .exactOptional inner => s!"exactOptional({describe inner})"
  | .array elem => s!"array({describe elem})"
  | .record k v => s!"record({describe k}, {describe v})"
  | .tuple elems =>
    let items := elems.toList.map describe |> String.intercalate ", "
    s!"tuple([{items}])"
  | .object fields catchall =>
    let items := fields.toList.map (fun (k, e, opt) =>
      let optStr := if opt then "?" else ""
      s!"{k}{optStr}: {describe e}") |> String.intercalate ", "
    let caStr := match catchall with
      | none => ""
      | some ca => s!", ...{describe ca}"
    s!"object(\{{items}{caStr}})"
  | .union members =>
    let items := members.toList.map describe |> String.intercalate " | "
    s!"union({items})"
  | .discriminatedUnion disc members =>
    let items := members.toList.map describe |> String.intercalate " | "
    s!"discriminatedUnion({repr disc}, {items})"
  | .brand inner name => s!"brand({describe inner}, {repr name})"
  | .named name _ _ => s!"named({repr name})"
  | .recursiveRef name => s!"recursiveRef({repr name})"

private partial def collectDirectRefsAux (e : SchemaExpr) (acc : Array String) : Array String :=
  match e with
  | .named name _ _ | .recursiveRef name =>
    if acc.contains name then acc else acc.push name
  | .regex inner _ _ | .min inner _ | .max inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ =>
    collectDirectRefsAux inner acc
  | .record k v =>
    acc |> collectDirectRefsAux k |> collectDirectRefsAux v
  | .tuple elems | .union elems | .discriminatedUnion _ elems =>
    elems.foldl (fun a el => collectDirectRefsAux el a) acc
  | .object fields catchall =>
    let acc1 := fields.foldl (fun a (_, el, _) => collectDirectRefsAux el a) acc
    match catchall with
    | none => acc1
    | some ca => collectDirectRefsAux ca acc1
  | _ => acc

/-- Collect `.named` schema names referenced directly at the surface of `e` (without descending into named definitions). -/
public def collectDirectRefs (e : SchemaExpr) : Array String :=
  collectDirectRefsAux e #[]

/-- Return `true` if `e` is a bare `.named` or `.recursiveRef` reference (rather than an inline composite expression). -/
public def isNamedRef : SchemaExpr → Bool
  | .named _ _ _ | .recursiveRef _ => true
  | _ => false

/-- Return `true` if `.recursiveRef` appears at the surface of `e` (without descending into `.named` definitions). -/
public partial def containsDirectRecursiveRef : SchemaExpr → Bool
  | .recursiveRef _ => true
  | .named _ _ _ => false
  | .regex inner _ _ | .min inner _ | .max inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ =>
    containsDirectRecursiveRef inner
  | .record k v => containsDirectRecursiveRef k || containsDirectRecursiveRef v
  | .tuple elems | .union elems | .discriminatedUnion _ elems => elems.any containsDirectRecursiveRef
  | .object fields catchall =>
    fields.any (fun (_, el, _) => containsDirectRecursiveRef el) ||
      (match catchall with | none => false | some ca => containsDirectRecursiveRef ca)
  | _ => false

private partial def collectRecursiveRefTargetsAux (e : SchemaExpr) (acc : Array String) : Array String :=
  match e with
  | .recursiveRef name =>
    if acc.contains name then acc else acc.push name
  | .named _ _ _ => acc
  | .regex inner _ _ | .min inner _ | .max inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ =>
    collectRecursiveRefTargetsAux inner acc
  | .record k v =>
    acc |> collectRecursiveRefTargetsAux k |> collectRecursiveRefTargetsAux v
  | .tuple elems | .union elems | .discriminatedUnion _ elems =>
    elems.foldl (fun a el => collectRecursiveRefTargetsAux el a) acc
  | .object fields catchall =>
    let acc1 := fields.foldl (fun a (_, el, _) => collectRecursiveRefTargetsAux el a) acc
    match catchall with
    | none => acc1
    | some ca => collectRecursiveRefTargetsAux ca acc1
  | _ => acc

/-- Collect `.recursiveRef` target names appearing at the surface of `e` (without descending into `.named` definitions). -/
public def collectRecursiveRefTargets (e : SchemaExpr) : Array String :=
  collectRecursiveRefTargetsAux e #[]

private def isFieldOptional : SchemaExpr → Bool → Bool
  | _, true => true
  | .optional _, _ => true
  | .exactOptional _, _ => true
  | _, _ => false

/-- Return `true` if `e` is an object schema (possibly `.named`) whose fields are all optional. -/
public def isAllOptionalObject : SchemaExpr → Bool
  | .named _ defn _ => isAllOptionalObject defn
  | .object fields _ => fields.all fun (_, expr, isOpt) => isFieldOptional expr isOpt
  | _ => false

private partial def collectNamedAux (e : SchemaExpr) (acc : Array NamedSchemaDef) : Array NamedSchemaDef :=
  match e with
  | .regex inner _ _ | .min inner _ | .max inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ =>
    collectNamedAux inner acc
  | .record k v =>
    acc |> collectNamedAux k |> collectNamedAux v
  | .tuple elems | .union elems | .discriminatedUnion _ elems =>
    elems.foldl (fun a el => collectNamedAux el a) acc
  | .object fields catchall =>
    let acc1 := fields.foldl (fun a (_, el, _) => collectNamedAux el a) acc
    match catchall with
    | none => acc1
    | some ca => collectNamedAux ca acc1
  | .named name defn desc =>
    let acc1 := collectNamedAux defn acc
    if acc1.any (fun d => d.name == name) then
      acc1
    else
      acc1.push { name, definition := defn, description := desc }
  | _ => acc

/-- Collect all `.named` definitions in post-order (dependencies before dependents), deduplicated by name. -/
public def collectNamed (e : SchemaExpr) : Array NamedSchemaDef :=
  collectNamedAux e #[]

/-- Return `true` if `.brand` appears anywhere in the `SchemaExpr`. -/
public partial def usesBrand : SchemaExpr → Bool
  | .brand _ _ => true
  | .regex inner _ _ | .min inner _ | .max inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .named _ inner _ =>
    usesBrand inner
  | .record k v => usesBrand k || usesBrand v
  | .tuple elems | .union elems | .discriminatedUnion _ elems => elems.any usesBrand
  | .object fields catchall =>
    fields.any (fun (_, el, _) => usesBrand el) ||
      (match catchall with | none => false | some ca => usesBrand ca)
  | _ => false

end SchemaExpr

public instance : ToString SchemaExpr where
  toString := SchemaExpr.describe

public instance : Repr SchemaExpr where
  reprPrec e prec := Repr.addAppParen (f!"SchemaExpr({repr e.describe})") prec

public instance : Repr NamedSchemaDef where
  reprPrec d prec :=
    Repr.addAppParen (f!"NamedSchemaDef(name := {repr d.name}, definition := {repr d.definition}, description := {repr d.description})") prec

/-- Typeclass associating a Lean type with its target-neutral `SchemaExpr` AST. -/
public class Schema (α : Type) where
  schema : SchemaExpr

/-- Retrieve the `SchemaExpr` for a type `α`. -/
public def schemaOf (α : Type) [Schema α] : SchemaExpr :=
  Schema.schema α

/-- Optional `Schema` lookup, returning `none` when `α` has no `Schema` instance. -/
public class OptSchema (α : Type) where
  schema? : Option SchemaExpr

public instance (priority := high) {α : Type} [Schema α] : OptSchema α where
  schema? := some (Schema.schema α)

public instance (priority := low) {α : Type} : OptSchema α where
  schema? := none

public instance : Schema String where schema := .string
public instance : Schema Bool where schema := .boolean
public instance : Schema Float where schema := .number
public instance : Schema Float32 where schema := .number
public instance : Schema Int where schema := .int
public instance : Schema Int8 where schema := .int
public instance : Schema Int16 where schema := .int
public instance : Schema Int32 where schema := .int
public instance : Schema Int64 where schema := .int
public instance : Schema Nat where schema := .min .int 0
public instance : Schema UInt8 where schema := .min .int 0
public instance : Schema UInt16 where schema := .min .int 0
public instance : Schema UInt32 where schema := .min .int 0
public instance : Schema UInt64 where schema := .min .int 0
public instance : Schema Unit where schema := .null
public instance : Schema Lean.Json where schema := .unknown
public instance : Schema Std.Time.Timestamp where schema := .isoDatetime true
public instance : Schema Std.Time.PlainDateTime where schema := .isoDatetime false
public instance : Schema Std.Time.PlainDate where schema := .isoDate
public instance : Schema Std.Time.PlainTime where schema := .isoTime

public instance {α : Type} [Schema α] : Schema (Option α) where
  schema := .exactOptional (Schema.schema α)

public instance {α : Type} [Schema α] : Schema (Array α) where
  schema := .array (Schema.schema α)

public instance {α : Type} [Schema α] : Schema (List α) where
  schema := .array (Schema.schema α)

end AppFrame.Schema
