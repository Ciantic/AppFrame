module

public import Lean.Data.Json

namespace AppFrame.Schema

/-- Draft 2020-12 JSON Schema dialect URI. -/
public def jsonSchemaDraft202012 : String :=
  "https://json-schema.org/draft/2020-12/schema"

/-- Typed representation of a JSON Schema (Draft 2020-12) node.
Each constructor carries only the keywords valid for that schema kind,
and serializes to standard JSON Schema via `Lean.ToJson`. -/
public inductive JsonSchema where
  | any
  | never
  | ref (target : String)
  | const (value : Lean.Json) (description : Option String := none)
  | enum (values : Array Lean.Json) (description : Option String := none)
  | string
      (format : Option String := none)
      (pattern : Option String := none)
      (minLength : Option Nat := none)
      (maxLength : Option Nat := none)
      (title : Option String := none)
      (description : Option String := none)
  | number
      (minimum : Option Int := none)
      (maximum : Option Int := none)
      (title : Option String := none)
      (description : Option String := none)
  | integer
      (minimum : Option Int := none)
      (maximum : Option Int := none)
      (title : Option String := none)
      (description : Option String := none)
  | boolean
      (title : Option String := none)
      (description : Option String := none)
  | null
      (title : Option String := none)
      (description : Option String := none)
  | array
      (items : JsonSchema)
      (minItems : Option Nat := none)
      (maxItems : Option Nat := none)
      (title : Option String := none)
      (description : Option String := none)
  | tuple
      (prefixItems : Array JsonSchema)
      (additionalItems : Bool := false)
      (title : Option String := none)
      (description : Option String := none)
  | object
      (properties : Array (String × JsonSchema))
      (required : Array String := #[])
      (additionalProperties : Option JsonSchema)
      (title : Option String := none)
      (description : Option String := none)
  | anyOf
      (schemas : Array JsonSchema)
      (title : Option String := none)
      (description : Option String := none)
  | oneOf
      (schemas : Array JsonSchema)
      (discriminator : Option String := none)
      (title : Option String := none)
      (description : Option String := none)
  | document
      (root : JsonSchema)
      (defs : Array (String × JsonSchema))
      (dialect : String := jsonSchemaDraft202012)
  | custom (json : Lean.Json)
  deriving Inhabited

public partial def beqJsonSchema (a b : JsonSchema) : Bool :=
  let beqArr (xs ys : Array JsonSchema) : Bool :=
    xs.size == ys.size && (xs.zip ys |>.all fun (x, y) => beqJsonSchema x y)
  let beqPairs (xs ys : Array (String × JsonSchema)) : Bool :=
    xs.size == ys.size && (xs.zip ys |>.all fun ((k1, v1), (k2, v2)) => k1 == k2 && beqJsonSchema v1 v2)
  let beqOpt (x y : Option JsonSchema) : Bool :=
    match x, y with
    | none, none => true
    | some x', some y' => beqJsonSchema x' y'
    | _, _ => false
  match a, b with
  | .any, .any => true
  | .never, .never => true
  | .ref t1, .ref t2 => t1 == t2
  | .const v1 d1, .const v2 d2 => v1 == v2 && d1 == d2
  | .enum v1 d1, .enum v2 d2 => v1 == v2 && d1 == d2
  | .string f1 p1 lo1 hi1 t1 d1, .string f2 p2 lo2 hi2 t2 d2 =>
    f1 == f2 && p1 == p2 && lo1 == lo2 && hi1 == hi2 && t1 == t2 && d1 == d2
  | .number lo1 hi1 t1 d1, .number lo2 hi2 t2 d2 =>
    lo1 == lo2 && hi1 == hi2 && t1 == t2 && d1 == d2
  | .integer lo1 hi1 t1 d1, .integer lo2 hi2 t2 d2 =>
    lo1 == lo2 && hi1 == hi2 && t1 == t2 && d1 == d2
  | .boolean t1 d1, .boolean t2 d2 => t1 == t2 && d1 == d2
  | .null t1 d1, .null t2 d2 => t1 == t2 && d1 == d2
  | .array i1 lo1 hi1 t1 d1, .array i2 lo2 hi2 t2 d2 =>
    lo1 == lo2 && hi1 == hi2 && t1 == t2 && d1 == d2 && beqJsonSchema i1 i2
  | .tuple p1 a1 t1 d1, .tuple p2 a2 t2 d2 =>
    a1 == a2 && t1 == t2 && d1 == d2 && beqArr p1 p2
  | .object p1 r1 ap1 t1 d1, .object p2 r2 ap2 t2 d2 =>
    r1 == r2 && t1 == t2 && d1 == d2 && beqPairs p1 p2 && beqOpt ap1 ap2
  | .anyOf s1 t1 d1, .anyOf s2 t2 d2 =>
    t1 == t2 && d1 == d2 && beqArr s1 s2
  | .oneOf s1 disc1 t1 d1, .oneOf s2 disc2 t2 d2 =>
    disc1 == disc2 && t1 == t2 && d1 == d2 && beqArr s1 s2
  | .document r1 defs1 dial1, .document r2 defs2 dial2 =>
    dial1 == dial2 && beqJsonSchema r1 r2 && beqPairs defs1 defs2
  | .custom j1, .custom j2 => j1 == j2
  | _, _ => false

public instance : BEq JsonSchema where
  beq := beqJsonSchema

namespace JsonSchema

private def optField (key : String) : Option Lean.Json → List (String × Lean.Json)
  | some v => [(key, v)]
  | none => []

private def optStr (key : String) (v : Option String) : List (String × Lean.Json) :=
  optField key (v.map Lean.Json.str)

private def optNat (key : String) (v : Option Nat) : List (String × Lean.Json) :=
  optField key (v.map Lean.toJson)

private def optInt (key : String) (v : Option Int) : List (String × Lean.Json) :=
  optField key (v.map Lean.toJson)

/-- Serialize a `JsonSchema` to Draft 2020-12 `Lean.Json`. -/
public partial def toJson : JsonSchema → Lean.Json
  | .any => Lean.Json.mkObj []
  | .never => Lean.Json.bool false
  | .ref target => Lean.Json.mkObj [("$ref", Lean.Json.str target)]
  | .const value desc =>
    Lean.Json.mkObj <| [("const", value)] ++ optStr "description" desc
  | .enum values desc =>
    Lean.Json.mkObj <| [("enum", Lean.Json.arr values)] ++ optStr "description" desc
  | .string format pattern minLength maxLength title desc =>
    Lean.Json.mkObj <|
      [("type", Lean.Json.str "string")] ++
      optStr "format" format ++
      optStr "pattern" pattern ++
      optNat "minLength" minLength ++
      optNat "maxLength" maxLength ++
      optStr "title" title ++
      optStr "description" desc
  | .number min max title desc =>
    Lean.Json.mkObj <|
      [("type", Lean.Json.str "number")] ++
      optInt "minimum" min ++
      optInt "maximum" max ++
      optStr "title" title ++
      optStr "description" desc
  | .integer min max title desc =>
    Lean.Json.mkObj <|
      [("type", Lean.Json.str "integer")] ++
      optInt "minimum" min ++
      optInt "maximum" max ++
      optStr "title" title ++
      optStr "description" desc
  | .boolean title desc =>
    Lean.Json.mkObj <|
      [("type", Lean.Json.str "boolean")] ++
      optStr "title" title ++
      optStr "description" desc
  | .null title desc =>
    Lean.Json.mkObj <|
      [("type", Lean.Json.str "null")] ++
      optStr "title" title ++
      optStr "description" desc
  | .array items minItems maxItems title desc =>
    Lean.Json.mkObj <|
      [("type", Lean.Json.str "array"), ("items", toJson items)] ++
      optNat "minItems" minItems ++
      optNat "maxItems" maxItems ++
      optStr "title" title ++
      optStr "description" desc
  | .tuple prefixItems additionalItems title desc =>
    let tail := if additionalItems then [] else [("items", Lean.Json.bool false)]
    Lean.Json.mkObj <|
      [("type", Lean.Json.str "array"),
       ("prefixItems", Lean.Json.arr (prefixItems.map toJson))] ++
      tail ++
      optStr "title" title ++
      optStr "description" desc
  | .object properties required additionalProperties title desc =>
    let propObj := Lean.Json.mkObj (properties.toList.map fun (k, v) => (k, toJson v))
    let reqField :=
      if required.isEmpty then []
      else [("required", Lean.Json.arr (required.map Lean.Json.str))]
    let addProps := match additionalProperties with
      | some ap => [("additionalProperties", toJson ap)]
      | none => []
    Lean.Json.mkObj <|
      [("type", Lean.Json.str "object"), ("properties", propObj)] ++
      reqField ++
      addProps ++
      optStr "title" title ++
      optStr "description" desc
  | .anyOf schemas title desc =>
    Lean.Json.mkObj <|
      [("anyOf", Lean.Json.arr (schemas.map toJson))] ++
      optStr "title" title ++
      optStr "description" desc
  | .oneOf schemas discriminator title desc =>
    let discField := match discriminator with
      | some prop => [("discriminator", Lean.Json.mkObj [("propertyName", Lean.Json.str prop)])]
      | none => []
    Lean.Json.mkObj <|
      [("oneOf", Lean.Json.arr (schemas.map toJson))] ++
      discField ++
      optStr "title" title ++
      optStr "description" desc
  | .document root defs dialect =>
    let defsField :=
      if defs.isEmpty then []
      else [("$defs", Lean.Json.mkObj (defs.toList.map fun (k, v) => (k, toJson v)))]
    let header := [("$schema", Lean.Json.str dialect)] ++ defsField
    match toJson root with
    | .obj rootFields => Lean.Json.mkObj (header ++ rootFields.toList)
    | other => Lean.Json.mkObj (header ++ [("allOf", Lean.Json.arr #[other])])
  | .custom json => json

/-- Reference a named definition in `$defs` (`#/$defs/<name>`). -/
public def defRef (name : String) : JsonSchema :=
  .ref s!"#/$defs/{name}"

end JsonSchema

public instance : Lean.ToJson JsonSchema where
  toJson := JsonSchema.toJson

public instance : Repr JsonSchema where
  reprPrec s prec := Repr.addAppParen (f!"JsonSchema({repr s.toJson.compress})") prec

end AppFrame.Schema
