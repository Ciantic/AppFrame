module

public import Lean.Data.Json
public import AppFrame.Schema.Core
public import AppFrame.Schema.Registry
public import AppFrame.SDK.Spec

namespace AppFrame.SDK.JsonSchema

open AppFrame.HTTP (Router)
open AppFrame.Schema (Schema SchemaExpr NamedSchemaDef SchemaRegistry)

/-- Draft 2020-12 JSON Schema dialect URI. -/
public def draft202012 : String :=
  "https://json-schema.org/draft/2020-12/schema"

/-- Configuration options for compiling `SchemaExpr` / `SchemaRegistry` into Draft 2020-12 JSON Schema (`Lean.Json`). -/
public structure EmitOptions where
  dialect : String := draft202012
  emitBrandAsTitle : Bool := false
  emitDescriptions : Bool := true
  deriving Repr, BEq

private def defRef (name : String) : Lean.Json :=
  Lean.Json.mkObj [("$ref", Lean.Json.str s!"#/$defs/{name}")]

private def setField (key : String) (val : Lean.Json) (j : Lean.Json) : Lean.Json :=
  match j with
  | .obj _ => j.setObjVal! key val
  | other => other

private def setAnnotationIfMissing (key : String) (val : String) (j : Lean.Json) : Lean.Json :=
  match j with
  | .obj _ =>
    if (j.getObjVal? "$ref").isOk || (j.getObjVal? key).isOk then j
    else j.setObjVal! key (Lean.Json.str val)
  | other => other

private def applyPattern (pat : String) (j : Lean.Json) : Lean.Json :=
  match j.getObjValAs? String "type" with
  | .ok "string" => setField "pattern" (Lean.Json.str pat) j
  | _ => j

private def applyMin (n : Int) (j : Lean.Json) : Lean.Json :=
  match j.getObjValAs? String "type" with
  | .ok "string" => setField "minLength" (Lean.toJson n.toNat) j
  | .ok "number" | .ok "integer" => setField "minimum" (Lean.toJson n) j
  | .ok "array" => setField "minItems" (Lean.toJson n.toNat) j
  | _ => j

private def applyMax (n : Int) (j : Lean.Json) : Lean.Json :=
  match j.getObjValAs? String "type" with
  | .ok "string" => setField "maxLength" (Lean.toJson n.toNat) j
  | .ok "number" | .ok "integer" => setField "maximum" (Lean.toJson n) j
  | .ok "array" => setField "maxItems" (Lean.toJson n.toNat) j
  | _ => j

private def isOptionalExpr : SchemaExpr → Bool
  | .optional _ => true
  | .exactOptional _ => true
  | .named _ defn _ => isOptionalExpr defn
  | .brand inner _ => isOptionalExpr inner
  | _ => false

private def mkDocument (root : Lean.Json) (defs : Array (String × Lean.Json)) (dialect : String) : Lean.Json :=
  let defsField :=
    if defs.isEmpty then []
    else [("$defs", Lean.Json.mkObj defs.toList)]
  let header := [("$schema", Lean.Json.str dialect)] ++ defsField
  match root with
  | .obj rootFields => Lean.Json.mkObj (header ++ rootFields.toList)
  | other => Lean.Json.mkObj (header ++ [("allOf", Lean.Json.arr #[other])])

private partial def compileAux (opts : EmitOptions) (useRefs : Bool) : SchemaExpr → Lean.Json
  | .string => Lean.Json.mkObj [("type", Lean.Json.str "string")]
  | .email => Lean.Json.mkObj [("type", Lean.Json.str "string"), ("format", Lean.Json.str "email")]
  | .uuid => Lean.Json.mkObj [("type", Lean.Json.str "string"), ("format", Lean.Json.str "uuid")]
  | .uuidv7 => Lean.Json.mkObj [
      ("type", Lean.Json.str "string"),
      ("format", Lean.Json.str "uuid"),
      ("pattern", Lean.Json.str "^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-7[0-9a-fA-F]{3}-[89abAB][0-9a-fA-F]{3}-[0-9a-fA-F]{12}$")
    ]
  | .isoDatetime _ => Lean.Json.mkObj [("type", Lean.Json.str "string"), ("format", Lean.Json.str "date-time")]
  | .isoDate => Lean.Json.mkObj [("type", Lean.Json.str "string"), ("format", Lean.Json.str "date")]
  | .isoTime => Lean.Json.mkObj [("type", Lean.Json.str "string"), ("format", Lean.Json.str "time")]
  | .number => Lean.Json.mkObj [("type", Lean.Json.str "number")]
  | .int => Lean.Json.mkObj [("type", Lean.Json.str "integer")]
  | .bigIntString min? _ =>
    let pat := match min? with
      | some lo => if lo >= 0 then "^[0-9]+$" else "^-?[0-9]+$"
      | none => "^-?[0-9]+$"
    Lean.Json.mkObj [("type", Lean.Json.str "string"), ("pattern", Lean.Json.str pat)]
  | .boolean => Lean.Json.mkObj [("type", Lean.Json.str "boolean")]
  | .null => Lean.Json.mkObj [("type", Lean.Json.str "null")]
  | .unknown => Lean.Json.mkObj []
  | .literal v => Lean.Json.mkObj [("const", Lean.Json.str v)]
  | .enum vals => Lean.Json.mkObj [("enum", Lean.Json.arr (vals.map Lean.Json.str))]
  | .regex inner pat _ =>
    compileAux opts useRefs inner |> applyPattern pat
  | .min inner n =>
    compileAux opts useRefs inner |> applyMin n
  | .max inner n =>
    compileAux opts useRefs inner |> applyMax n
  | .nullable inner =>
    let compiled := compileAux opts useRefs inner
    Lean.Json.mkObj [("anyOf", Lean.Json.arr #[compiled, Lean.Json.mkObj [("type", Lean.Json.str "null")]])]
  | .optional inner | .exactOptional inner =>
    compileAux opts useRefs inner
  | .array elem =>
    Lean.Json.mkObj [("type", Lean.Json.str "array"), ("items", compileAux opts useRefs elem)]
  | .record _ value =>
    Lean.Json.mkObj [
      ("type", Lean.Json.str "object"),
      ("properties", Lean.Json.mkObj []),
      ("additionalProperties", compileAux opts useRefs value)
    ]
  | .tuple elems =>
    Lean.Json.mkObj [
      ("type", Lean.Json.str "array"),
      ("prefixItems", Lean.Json.arr (elems.map (compileAux opts useRefs))),
      ("items", Lean.Json.bool false)
    ]
  | .object fields catchall =>
    let propList := fields.toList.map fun (k, expr, _) => (k, compileAux opts useRefs expr)
    let req := fields.filterMap fun (k, expr, isOpt) =>
      if !isOpt && !isOptionalExpr expr then some (Lean.Json.str k) else none
    let reqField := if req.isEmpty then [] else [("required", Lean.Json.arr req)]
    let addProps := match catchall with
      | none => []
      | some ca => [("additionalProperties", compileAux opts useRefs ca)]
    Lean.Json.mkObj <|
      [("type", Lean.Json.str "object"), ("properties", Lean.Json.mkObj propList)] ++
      reqField ++ addProps
  | .union members =>
    Lean.Json.mkObj [("anyOf", Lean.Json.arr (members.map (compileAux opts useRefs)))]
  | .discriminatedUnion disc members =>
    Lean.Json.mkObj [
      ("oneOf", Lean.Json.arr (members.map (compileAux opts useRefs))),
      ("discriminator", Lean.Json.mkObj [("propertyName", Lean.Json.str disc)])
    ]
  | .brand inner name =>
    let compiled := compileAux opts useRefs inner
    if opts.emitBrandAsTitle then setAnnotationIfMissing "title" name compiled else compiled
  | .named name defn desc =>
    if useRefs then
      defRef name
    else
      let compiled := compileAux opts useRefs defn
      match opts.emitDescriptions, desc with
      | true, some d => setAnnotationIfMissing "description" d compiled
      | _, _ => compiled
  | .recursiveRef name =>
    defRef name

/-- Compile a `SchemaExpr` into a self-contained inline JSON Schema (`Lean.Json`). -/
public def ofExpr (e : SchemaExpr) (opts : EmitOptions := {}) : Lean.Json :=
  compileAux opts false e

/-- Compile a `SchemaExpr` as a top-level `$defs` entry, referencing nested named schemas via `#/$defs/<Name>`. -/
public def ofExprTopLevel (e : SchemaExpr) (opts : EmitOptions := {}) : Lean.Json :=
  match e with
  | .named _ defn desc =>
    let compiled := compileAux opts true defn
    match opts.emitDescriptions, desc with
    | true, some d => setAnnotationIfMissing "description" d compiled
    | _, _ => compiled
  | other => compileAux opts true other

/-- Compile a `SchemaExpr` as a reference expression, replacing `.named` nodes (including the root) with `#/$defs/<Name>`. -/
public def ofExprRef (e : SchemaExpr) (opts : EmitOptions := {}) : Lean.Json :=
  compileAux opts true e

/-- Compile a `NamedSchemaDef` into a `(name, Lean.Json)` entry for `$defs`. -/
public def compileDef (opts : EmitOptions := {}) (d : NamedSchemaDef) : String × Lean.Json :=
  let compiled := compileAux opts true d.definition
  let withDesc := match opts.emitDescriptions, d.description with
    | true, some desc => setAnnotationIfMissing "description" desc compiled
    | _, _ => compiled
  (d.name, withDesc)

/-- Compile `α`'s schema into a self-contained inline JSON Schema (`Lean.Json`). -/
public def ofType (α : Type) [Schema α] (opts : EmitOptions := {}) : Lean.Json :=
  ofExpr (Schema.schema α) (opts := opts)

/-- Compile `α`'s schema into a Draft 2020-12 JSON Schema document with `$schema` and `$defs`
for all nested named dependencies. -/
public def documentOfType (α : Type) [Schema α] (opts : EmitOptions := {}) : Lean.Json :=
  let expr := Schema.schema α
  let allNamed := expr.collectNamed
  match expr with
  | .named rootName defn _ =>
    if defn.collectRecursiveRefTargets.contains rootName then
      let defs := allNamed.map (compileDef (opts := opts))
      mkDocument (root := defRef rootName) (defs := defs) (dialect := opts.dialect)
    else
      let deps := allNamed.filter (·.name != rootName)
      let defs := deps.map (compileDef (opts := opts))
      let root := ofExprTopLevel expr (opts := opts)
      mkDocument (root := root) (defs := defs) (dialect := opts.dialect)
  | _ =>
    let defs := allNamed.map (compileDef (opts := opts))
    let root := ofExprRef expr (opts := opts)
    mkDocument (root := root) (defs := defs) (dialect := opts.dialect)

/-- Compile a `SchemaRegistry` into a Draft 2020-12 JSON Schema document containing all registered
definitions under `$defs` in dependency order. -/
public def ofRegistry (reg : SchemaRegistry) (opts : EmitOptions := {}) : Lean.Json :=
  let defs := reg.defs.map (compileDef (opts := opts))
  mkDocument (root := Lean.Json.mkObj []) (defs := defs) (dialect := opts.dialect)

/-- Render `α`'s Draft 2020-12 JSON Schema document as a pretty-printed JSON string. -/
public def toJsonString (α : Type) [Schema α] (opts : EmitOptions := {}) : String :=
  documentOfType α (opts := opts) |>.pretty

end AppFrame.SDK.JsonSchema

namespace AppFrame.SDK

open AppFrame.HTTP (Router)

namespace ApiSpec

/-- Compile all registered named schemas in `spec` into a Draft 2020-12 JSON Schema document (`Lean.Json`). -/
public def toJsonSchema (spec : ApiSpec) (opts : JsonSchema.EmitOptions := {}) : Lean.Json :=
  JsonSchema.ofRegistry spec.registry (opts := opts)

/-- Emit all registered named schemas in `spec` as a pretty-printed Draft 2020-12 JSON Schema string. -/
public def emitJsonSchema (spec : ApiSpec) (opts : JsonSchema.EmitOptions := {}) : String :=
  spec.toJsonSchema (opts := opts) |>.pretty

end ApiSpec

/-- Extract an `ApiSpec` from `router` and compile its schemas into a Draft 2020-12 JSON Schema document (`Lean.Json`). -/
public def toJsonSchema {S : Type} (router : Router S)
    (opts : JsonSchema.EmitOptions := {}) : Except ApiSpecError Lean.Json := do
  let spec ← ApiSpec.fromRouter router
  pure (spec.toJsonSchema (opts := opts))

/-- Extract an `ApiSpec` from `router` and emit its schemas as a pretty-printed Draft 2020-12 JSON Schema string. -/
public def emitJsonSchema {S : Type} (router : Router S)
    (opts : JsonSchema.EmitOptions := {}) : Except ApiSpecError String :=
  toJsonSchema router (opts := opts) |>.map (·.pretty)

end AppFrame.SDK
