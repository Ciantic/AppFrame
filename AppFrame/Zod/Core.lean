module

public import Lean.Data.Json
public import Std.Time

namespace AppFrame.Zod

/-- Structured AST for Zod v4 schemas. -/
public inductive ZodExpr where
  | string
  | email
  | uuid
  | isoDatetime (offset : Bool := true)
  | isoDate
  | isoTime
  | number
  | int
  | bigint
  | boolean
  | date
  | null
  | void
  | unknown
  | literal (value : String)
  | enum (values : Array String)
  | regex (inner : ZodExpr) (pattern : String) (flags : String := "")
  | min (inner : ZodExpr) (n : Int)
  | max (inner : ZodExpr) (n : Int)
  | minBigInt (inner : ZodExpr) (n : Int)
  | maxBigInt (inner : ZodExpr) (n : Int)
  | nullable (inner : ZodExpr)
  | optional (inner : ZodExpr)
  | exactOptional (inner : ZodExpr)
  | array (elem : ZodExpr)
  | record (key : ZodExpr) (value : ZodExpr)
  | tuple (elems : Array ZodExpr)
  | object (fields : Array (String × ZodExpr × Bool)) (catchall : Option ZodExpr)
  | union (members : Array ZodExpr)
  | discriminatedUnion (discriminator : String) (members : Array ZodExpr)
  | brand (inner : ZodExpr) (name : String)
  | named (name : String) (definition : ZodExpr) (description : Option String := none)
  | codec (wire : ZodExpr) (target : ZodExpr) (decode : String) (encode : String)
  | lazy (inner : ZodExpr)
  | raw (expr : String)
  deriving Inhabited

/-- Convenience field descriptor for building `ZodExpr.object`. -/
public structure ZodField where
  name : String
  schema : ZodExpr
  optional : Bool := false

/-- Named top-level Zod schema definition collected from a `ZodExpr`. -/
public structure NamedZodDef where
  name : String
  definition : ZodExpr
  description : Option String := none
  deriving Inhabited

public partial def beqZodExpr (a b : ZodExpr) : Bool :=
  let beqArr (xs ys : Array ZodExpr) : Bool :=
    xs.size == ys.size && (xs.zip ys |>.all fun (x, y) => beqZodExpr x y)
  let beqOpt (x y : Option ZodExpr) : Bool :=
    match x, y with
    | none, none => true
    | some a', some b' => beqZodExpr a' b'
    | _, _ => false
  let beqFields (xs ys : Array (String × ZodExpr × Bool)) : Bool :=
    xs.size == ys.size && (xs.zip ys |>.all fun ((k1, e1, o1), (k2, e2, o2)) =>
      k1 == k2 && o1 == o2 && beqZodExpr e1 e2)
  match a, b with
  | .string, .string => true
  | .email, .email => true
  | .uuid, .uuid => true
  | .isoDatetime o1, .isoDatetime o2 => o1 == o2
  | .isoDate, .isoDate => true
  | .isoTime, .isoTime => true
  | .number, .number => true
  | .int, .int => true
  | .bigint, .bigint => true
  | .boolean, .boolean => true
  | .date, .date => true
  | .null, .null => true
  | .void, .void => true
  | .unknown, .unknown => true
  | .literal v1, .literal v2 => v1 == v2
  | .enum v1, .enum v2 => v1 == v2
  | .regex i1 p1 f1, .regex i2 p2 f2 => p1 == p2 && f1 == f2 && beqZodExpr i1 i2
  | .min i1 n1, .min i2 n2 => n1 == n2 && beqZodExpr i1 i2
  | .max i1 n1, .max i2 n2 => n1 == n2 && beqZodExpr i1 i2
  | .minBigInt i1 n1, .minBigInt i2 n2 => n1 == n2 && beqZodExpr i1 i2
  | .maxBigInt i1 n1, .maxBigInt i2 n2 => n1 == n2 && beqZodExpr i1 i2
  | .nullable i1, .nullable i2 => beqZodExpr i1 i2
  | .optional i1, .optional i2 => beqZodExpr i1 i2
  | .exactOptional i1, .exactOptional i2 => beqZodExpr i1 i2
  | .array e1, .array e2 => beqZodExpr e1 e2
  | .record k1 v1, .record k2 v2 => beqZodExpr k1 k2 && beqZodExpr v1 v2
  | .tuple e1, .tuple e2 => beqArr e1 e2
  | .object f1 c1, .object f2 c2 => beqFields f1 f2 && beqOpt c1 c2
  | .union m1, .union m2 => beqArr m1 m2
  | .discriminatedUnion d1 m1, .discriminatedUnion d2 m2 => d1 == d2 && beqArr m1 m2
  | .brand i1 n1, .brand i2 n2 => n1 == n2 && beqZodExpr i1 i2
  | .named n1 d1 desc1, .named n2 d2 desc2 => n1 == n2 && desc1 == desc2 && beqZodExpr d1 d2
  | .codec w1 t1 d1 e1, .codec w2 t2 d2 e2 =>
    d1 == d2 && e1 == e2 && beqZodExpr w1 w2 && beqZodExpr t1 t2
  | .lazy i1, .lazy i2 => beqZodExpr i1 i2
  | .raw s1, .raw s2 => s1 == s2
  | _, _ => false

public instance : BEq ZodExpr where
  beq := beqZodExpr

public instance : BEq NamedZodDef where
  beq a b := a.name == b.name && a.description == b.description && a.definition == b.definition

namespace ZodExpr

/-- Build a `ZodExpr.object` from `ZodField` values. -/
public def obj (fields : Array ZodField) (catchall : Option ZodExpr := none) : ZodExpr :=
  .object (fields.map fun f => (f.name, f.schema, f.optional)) catchall

/-- Strip outer `.named` and `.brand` layers so wrapper types can apply their own brand. -/
public def unwrapNominal : ZodExpr → ZodExpr
  | .named _ defn _ => unwrapNominal defn
  | .brand inner _ => unwrapNominal inner
  | other => other

/-- Wrap an inner schema in a branded `.named` definition, preserving outer `exactOptional` or `nullable`. -/
public def brandPrimitive (name : String) (inner : ZodExpr) : ZodExpr :=
  let u := unwrapNominal inner
  match u with
  | .exactOptional x => .named name (.exactOptional (.brand (unwrapNominal x) name))
  | .nullable x => .named name (.nullable (.brand (unwrapNominal x) name))
  | _ => .named name (.brand u name)

/-- Wrap an expression in a branded `.named` schema definition. -/
public def branded (e : ZodExpr) (name : String) (description : Option String := none) : ZodExpr :=
  .named (name := name) (definition := .brand (unwrapNominal e) name) (description := description)

/-- Zod v4 codec representing a non-negative integer as a decimal string on the wire and `bigint` in JS. -/
public def natAsBigInt : ZodExpr :=
  .codec
    (wire := .regex .string "^[0-9]+$")
    (target := .minBigInt .bigint 0)
    (decode := "(v) => BigInt(v)")
    (encode := "(v) => v.toString()")

/-- Zod v4 codec representing an integer as a decimal string on the wire and `bigint` in JS. -/
public def intAsBigInt : ZodExpr :=
  .codec
    (wire := .regex .string "^-?[0-9]+$")
    (target := .bigint)
    (decode := "(v) => BigInt(v)")
    (encode := "(v) => v.toString()")

/-- Zod v4 codec representing a signed 64-bit integer as a decimal string on the wire and `bigint` in JS. -/
public def int64AsBigInt : ZodExpr :=
  .codec
    (wire := .regex .string "^-?[0-9]+$")
    (target := .maxBigInt (.minBigInt .bigint Int64.minValue.toInt) Int64.maxValue.toInt)
    (decode := "(v) => BigInt(v)")
    (encode := "(v) => v.toString()")

/-- Zod v4 codec representing an ISO-8601 datetime with offset on the wire and `Date` in JS. -/
public def isoDatetimeAsDate : ZodExpr :=
  .codec
    (wire := .isoDatetime true)
    (target := .date)
    (decode := "(s) => new Date(s)")
    (encode := "(d) => d.toISOString()")

/-- Zod v4 codec representing an ISO-8601 datetime with offset on the wire and `Temporal.Instant` in JS. -/
public def isoDatetimeAsTemporalInstant : ZodExpr :=
  .codec
    (wire := .isoDatetime true)
    (target := .raw "z.instanceof(Temporal.Instant)")
    (decode := "(s) => Temporal.Instant.from(s)")
    (encode := "(t) => t.toString()")

private def jsonStr (s : String) : String :=
  Lean.Json.str s |>.compress

private def isJsIdent (s : String) : Bool :=
  match s.toList with
  | [] => false
  | c :: cs =>
    let isStart := c.isAlpha || c == '_' || c == '$'
    let isRest (ch : Char) := ch.isAlphanum || ch == '_' || ch == '$'
    isStart && cs.all isRest

private def formatKey (k : String) : String :=
  if isJsIdent k then k else jsonStr k

private def indentStr (level : Nat) : String :=
  String.ofList (List.replicate (level * 2) ' ')

private partial def renderAux (useRefs : Bool) (indent : Nat) : ZodExpr → String
  | .string => "z.string()"
  | .email => "z.email()"
  | .uuid => "z.uuid()"
  | .isoDatetime true => "z.iso.datetime({ offset: true })"
  | .isoDatetime false => "z.iso.datetime()"
  | .isoDate => "z.iso.date()"
  | .isoTime => "z.iso.time()"
  | .number => "z.number()"
  | .int => "z.number().int()"
  | .bigint => "z.bigint()"
  | .boolean => "z.boolean()"
  | .date => "z.date()"
  | .null => "z.null()"
  | .void => "z.void()"
  | .unknown => "z.unknown()"
  | .literal v => s!"z.literal({jsonStr v})"
  | .enum vals =>
    let items := vals.toList.map jsonStr |> String.intercalate ", "
    s!"z.enum([{items}])"
  | .regex inner pat flags =>
    let flagsArg := if flags.isEmpty then "" else s!", {jsonStr flags}"
    s!"{renderAux useRefs indent inner}.regex(new RegExp({jsonStr pat}{flagsArg}))"
  | .min inner n => s!"{renderAux useRefs indent inner}.min({n})"
  | .max inner n => s!"{renderAux useRefs indent inner}.max({n})"
  | .minBigInt inner n => s!"{renderAux useRefs indent inner}.min({n}n)"
  | .maxBigInt inner n => s!"{renderAux useRefs indent inner}.max({n}n)"
  | .nullable inner => s!"{renderAux useRefs indent inner}.nullable()"
  | .optional inner => s!"{renderAux useRefs indent inner}.optional()"
  | .exactOptional inner => s!"z.exactOptional({renderAux useRefs indent inner})"
  | .array elem => s!"z.array({renderAux useRefs indent elem})"
  | .record k v => s!"z.record({renderAux useRefs indent k}, {renderAux useRefs indent v})"
  | .tuple elems =>
    let items := elems.toList.map (renderAux useRefs indent) |> String.intercalate ", "
    s!"z.tuple([{items}])"
  | .object fields catchall =>
    let base :=
      if fields.isEmpty then
        "z.object({})"
      else
        let childIndent := indent + 1
        let prefixStr := indentStr childIndent
        let lines := fields.toList.map fun (k, expr, isOpt) =>
          let rendered := renderAux useRefs childIndent expr
          let finalExpr := if isOpt then s!"z.exactOptional({rendered})" else rendered
          s!"{prefixStr}{formatKey k}: {finalExpr},"
        let body := String.intercalate "\n" lines
        s!"z.object(\{\n{body}\n{indentStr indent}})"
    match catchall with
    | none => base
    | some ca => s!"{base}.catchall({renderAux useRefs indent ca})"
  | .union members =>
    let items := members.toList.map (renderAux useRefs indent) |> String.intercalate ", "
    s!"z.union([{items}])"
  | .discriminatedUnion disc members =>
    let items := members.toList.map (renderAux useRefs indent) |> String.intercalate ", "
    s!"z.discriminatedUnion({jsonStr disc}, [{items}])"
  | .brand inner name => s!"{renderAux useRefs indent inner}.brand<{jsonStr name}>()"
  | .named name defn _ =>
    if useRefs then s!"{name}Schema" else renderAux useRefs indent defn
  | .codec wire target dec enc =>
    s!"z.codec({renderAux useRefs indent wire}, {renderAux useRefs indent target}, \{ decode: {dec}, encode: {enc} })"
  | .lazy inner => s!"z.lazy(() => {renderAux useRefs indent inner})"
  | .raw expr => expr

/-- Render a `ZodExpr` as a self-contained inline Zod v4 expression string. -/
public def render (e : ZodExpr) : String :=
  renderAux false 0 e

/-- Render a `ZodExpr` as a top-level Zod v4 definition, referencing nested named schemas as `<Name>Schema`. -/
public def renderTopLevel : ZodExpr → String
  | .named _ defn _ => renderAux true 0 defn
  | other => renderAux true 0 other

/-- Render a `ZodExpr` as a reference expression, replacing `.named` nodes (including the root) with `<Name>Schema`. -/
public def renderRef (e : ZodExpr) : String :=
  renderAux true 0 e

private partial def renderTsTypeAux : ZodExpr → String
  | .string | .email | .uuid | .isoDatetime _ | .isoDate | .isoTime => "string"
  | .number | .int => "number"
  | .bigint => "bigint"
  | .boolean => "boolean"
  | .date => "Date"
  | .null => "null"
  | .void => "void"
  | .unknown => "unknown"
  | .literal v => jsonStr v
  | .enum vals =>
    if vals.isEmpty then "never"
    else vals.toList.map jsonStr |> String.intercalate " | "
  | .regex inner _ _ | .min inner _ | .max inner _ | .minBigInt inner _ | .maxBigInt inner _
  | .brand inner _ | .lazy inner =>
    renderTsTypeAux inner
  | .nullable inner => s!"({renderTsTypeAux inner}) | null"
  | .optional inner | .exactOptional inner => s!"({renderTsTypeAux inner}) | undefined"
  | .array elem =>
    match elem with
    | .named name _ _ => s!"{name}[]"
    | .string | .email | .uuid | .isoDatetime _ | .isoDate | .isoTime
    | .number | .int | .bigint | .boolean | .date | .null | .void | .unknown =>
      s!"{renderTsTypeAux elem}[]"
    | _ => s!"Array<{renderTsTypeAux elem}>"
  | .record k v => s!"Record<{renderTsTypeAux k}, {renderTsTypeAux v}>"
  | .tuple elems =>
    let items := elems.toList.map renderTsTypeAux |> String.intercalate ", "
    s!"[{items}]"
  | .object fields _ =>
    if fields.isEmpty then
      "Record<string, never>"
    else
      let items := fields.toList.map fun (k, expr, isOpt) =>
        let optMark := if isOpt then "?" else ""
        s!"{formatKey k}{optMark}: {renderTsTypeAux expr}"
      let body := items |> String.intercalate "; "
      s!"\{ {body} }"
  | .union members | .discriminatedUnion _ members =>
    if members.isEmpty then "never"
    else members.toList.map renderTsTypeAux |> String.intercalate " | "
  | .named name _ _ => name
  | .codec _ target _ _ => renderTsTypeAux target
  | .raw _ => "unknown"

/-- Render the decoded TypeScript type corresponding to a `ZodExpr`, using `<Name>` for `.named` nodes. -/
public def renderTsType (e : ZodExpr) : String :=
  renderTsTypeAux e

private partial def collectDirectRefsAux (e : ZodExpr) (acc : Array String) : Array String :=
  match e with
  | .named name _ _ =>
    if acc.contains name then acc else acc.push name
  | .regex inner _ _ | .min inner _ | .max inner _ | .minBigInt inner _ | .maxBigInt inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ | .lazy inner =>
    collectDirectRefsAux inner acc
  | .record k v | .codec k v _ _ =>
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
public def collectDirectRefs (e : ZodExpr) : Array String :=
  collectDirectRefsAux e #[]

/-- Return `true` if `renderRef e` emits an inline `z.*` expression (rather than a bare `<Name>Schema` reference). -/
public def refUsesZod : ZodExpr → Bool
  | .named _ _ _ => false
  | _ => true

private def isFieldOptional : ZodExpr → Bool → Bool
  | _, true => true
  | .optional _, _ => true
  | .exactOptional _, _ => true
  | _, _ => false

/-- Return `true` if `e` is an object schema (possibly `.named`) whose fields are all optional. -/
public def isAllOptionalObject : ZodExpr → Bool
  | .named _ defn _ => isAllOptionalObject defn
  | .object fields _ => fields.all fun (_, expr, isOpt) => isFieldOptional expr isOpt
  | _ => false

private partial def collectNamedAux (e : ZodExpr) (acc : Array NamedZodDef) : Array NamedZodDef :=
  match e with
  | .regex inner _ _ | .min inner _ | .max inner _ | .minBigInt inner _ | .maxBigInt inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ | .lazy inner =>
    collectNamedAux inner acc
  | .record k v | .codec k v _ _ =>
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
public def collectNamed (e : ZodExpr) : Array NamedZodDef :=
  collectNamedAux e #[]

/-- Return `true` if `.brand` appears anywhere in the `ZodExpr`. -/
public partial def usesBrand : ZodExpr → Bool
  | .brand _ _ => true
  | .regex inner _ _ | .min inner _ | .max inner _ | .minBigInt inner _ | .maxBigInt inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .named _ inner _ | .lazy inner =>
    usesBrand inner
  | .record k v | .codec k v _ _ => usesBrand k || usesBrand v
  | .tuple elems | .union elems | .discriminatedUnion _ elems => elems.any usesBrand
  | .object fields catchall =>
    fields.any (fun (_, el, _) => usesBrand el) ||
      (match catchall with | none => false | some ca => usesBrand ca)
  | _ => false

/-- Return `true` if `.codec` appears anywhere in the `ZodExpr`. -/
public partial def usesCodec : ZodExpr → Bool
  | .codec _ _ _ _ => true
  | .regex inner _ _ | .min inner _ | .max inner _ | .minBigInt inner _ | .maxBigInt inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ | .named _ inner _ | .lazy inner =>
    usesCodec inner
  | .record k v => usesCodec k || usesCodec v
  | .tuple elems | .union elems | .discriminatedUnion _ elems => elems.any usesCodec
  | .object fields catchall =>
    fields.any (fun (_, el, _) => usesCodec el) ||
      (match catchall with | none => false | some ca => usesCodec ca)
  | _ => false

end ZodExpr

public instance : ToString ZodExpr where
  toString := ZodExpr.render

public instance : Repr ZodExpr where
  reprPrec e prec := Repr.addAppParen (f!"ZodExpr({repr e.render})") prec

public instance : Repr NamedZodDef where
  reprPrec d prec :=
    Repr.addAppParen (f!"NamedZodDef(name := {repr d.name}, definition := {repr d.definition}, description := {repr d.description})") prec

/-- Typeclass associating a Lean type with its Zod v4 schema AST. -/
public class ZodSchema (α : Type) where
  schema : ZodExpr

/-- Retrieve the `ZodExpr` for a type `α`. -/
public def schemaOf (α : Type) [ZodSchema α] : ZodExpr :=
  ZodSchema.schema α

/-- Optional `ZodSchema` lookup, returning `none` when `α` has no `ZodSchema` instance. -/
public class OptZodSchema (α : Type) where
  schema? : Option ZodExpr

public instance (priority := high) {α : Type} [ZodSchema α] : OptZodSchema α where
  schema? := some (ZodSchema.schema α)

public instance (priority := low) {α : Type} : OptZodSchema α where
  schema? := none

/-- Render `α`'s Zod v4 schema as a self-contained inline string. -/
public def toZodString (α : Type) [ZodSchema α] : String :=
  ZodSchema.schema α |>.render

/-- Render `α`'s Zod v4 schema as a top-level definition referencing nested `<Name>Schema` symbols. -/
public def toZodRefString (α : Type) [ZodSchema α] : String :=
  ZodSchema.schema α |>.renderTopLevel

public instance : ZodSchema String where schema := .string
public instance : ZodSchema Bool where schema := .boolean
public instance : ZodSchema Float where schema := .number
public instance : ZodSchema Float32 where schema := .number
public instance : ZodSchema Int where schema := .int
public instance : ZodSchema Int8 where schema := .int
public instance : ZodSchema Int16 where schema := .int
public instance : ZodSchema Int32 where schema := .int
public instance : ZodSchema Int64 where schema := .int
public instance : ZodSchema Nat where schema := .min .int 0
public instance : ZodSchema UInt8 where schema := .min .int 0
public instance : ZodSchema UInt16 where schema := .min .int 0
public instance : ZodSchema UInt32 where schema := .min .int 0
public instance : ZodSchema UInt64 where schema := .min .int 0
public instance : ZodSchema Unit where schema := .null
public instance : ZodSchema Lean.Json where schema := .unknown
public instance : ZodSchema Std.Time.Timestamp where schema := ZodExpr.isoDatetimeAsDate
public instance : ZodSchema Std.Time.PlainDateTime where schema := .isoDatetime false
public instance : ZodSchema Std.Time.PlainDate where schema := .isoDate
public instance : ZodSchema Std.Time.PlainTime where schema := .isoTime

public instance {α : Type} [ZodSchema α] : ZodSchema (Option α) where
  schema := .exactOptional (ZodSchema.schema α)

public instance {α : Type} [ZodSchema α] : ZodSchema (Array α) where
  schema := .array (ZodSchema.schema α)

public instance {α : Type} [ZodSchema α] : ZodSchema (List α) where
  schema := .array (ZodSchema.schema α)

end AppFrame.Zod
