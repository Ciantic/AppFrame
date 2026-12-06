module

public import Lean.Data.Json
public import AppFrame.Schema.Core
public import AppFrame.Schema.JsonSchema
public import AppFrame.Schema.Registry
public import AppFrame.SDK.Spec

namespace AppFrame.SDK.JsonSchema

open AppFrame.HTTP (Router)
open AppFrame.Schema (JsonSchema Schema SchemaExpr NamedSchemaDef SchemaRegistry jsonSchemaDraft202012)

/-- Policy when encountering a `SchemaExpr.raw` node without an explicit `JsonSchema` override. -/
public inductive RawFallback where
  | fail
  | emitAny
  deriving Repr, BEq

/-- Configuration options for compiling `SchemaExpr` / `SchemaRegistry` into Draft 2020-12 `JsonSchema`. -/
public structure EmitOptions where
  dialect : String := jsonSchemaDraft202012
  emitBrandAsTitle : Bool := false
  emitDescriptions : Bool := true
  rawFallback : RawFallback := .fail
  deriving Repr, BEq

/-- Errors raised when emitting JSON Schema from `SchemaExpr`, `SchemaRegistry`, or `Router`. -/
public inductive JsonSchemaError where
  | unsupportedRaw (zod : String)
  | apiSpec (err : AppFrame.SDK.ApiSpecError)
  deriving Repr, BEq

public instance : ToString JsonSchemaError where
  toString
    | .unsupportedRaw zod =>
      s!"Cannot emit JSON Schema for raw Zod expression without a jsonSchema override: '{zod}'"
    | .apiSpec err => toString err

private def withTitle (title : String) : JsonSchema → JsonSchema
  | .string f p lo hi none d => .string f p lo hi (some title) d
  | .number lo hi none d => .number lo hi (some title) d
  | .integer lo hi none d => .integer lo hi (some title) d
  | .boolean none d => .boolean (some title) d
  | .null none d => .null (some title) d
  | .array i lo hi none d => .array i lo hi (some title) d
  | .tuple p a none d => .tuple p a (some title) d
  | .object p r ap none d => .object p r ap (some title) d
  | .anyOf s none d => .anyOf s (some title) d
  | .oneOf s disc none d => .oneOf s disc (some title) d
  | other => other

private def withDescription (desc : String) : JsonSchema → JsonSchema
  | .const v none => .const v (some desc)
  | .enum v none => .enum v (some desc)
  | .string f p lo hi t none => .string f p lo hi t (some desc)
  | .number lo hi t none => .number lo hi t (some desc)
  | .integer lo hi t none => .integer lo hi t (some desc)
  | .boolean t none => .boolean t (some desc)
  | .null t none => .null t (some desc)
  | .array i lo hi t none => .array i lo hi t (some desc)
  | .tuple p a t none => .tuple p a t (some desc)
  | .object p r ap t none => .object p r ap t (some desc)
  | .anyOf s t none => .anyOf s t (some desc)
  | .oneOf s disc t none => .oneOf s disc t (some desc)
  | other => other

private def applyPattern (pat : String) : JsonSchema → JsonSchema
  | .string f _ lo hi t d => .string f (some pat) lo hi t d
  | other => other

private def applyMin (n : Int) : JsonSchema → JsonSchema
  | .string f p _ hi t d => .string f p (some n.toNat) hi t d
  | .number _ hi t d => .number (some n) hi t d
  | .integer _ hi t d => .integer (some n) hi t d
  | .array i _ hi t d => .array i (some n.toNat) hi t d
  | other => other

private def applyMax (n : Int) : JsonSchema → JsonSchema
  | .string f p lo _ t d => .string f p lo (some n.toNat) t d
  | .number lo _ t d => .number lo (some n) t d
  | .integer lo _ t d => .integer lo (some n) t d
  | .array i lo _ t d => .array i lo (some n.toNat) t d
  | other => other

private def isOptionalExpr : SchemaExpr → Bool
  | .optional _ => true
  | .exactOptional _ => true
  | .named _ defn _ => isOptionalExpr defn
  | .brand inner _ => isOptionalExpr inner
  | _ => false

private partial def compileAux (opts : EmitOptions) (useRefs : Bool) :
    SchemaExpr → Except JsonSchemaError JsonSchema
  | .string => pure (.string)
  | .email => pure (.string (format := some "email"))
  | .uuid => pure (.string (format := some "uuid"))
  | .isoDatetime _ => pure (.string (format := some "date-time"))
  | .isoDate => pure (.string (format := some "date"))
  | .isoTime => pure (.string (format := some "time"))
  | .number => pure (.number)
  | .int => pure (.integer)
  | .bigIntString min? _ =>
    let pat := match min? with
      | some lo => if lo >= 0 then "^[0-9]+$" else "^-?[0-9]+$"
      | none => "^-?[0-9]+$"
    pure (.string (pattern := some pat))
  | .boolean => pure (.boolean)
  | .null => pure (.null)
  | .unknown => pure (.any)
  | .literal v => pure (.const (Lean.Json.str v))
  | .enum vals => pure (.enum (vals.map Lean.Json.str))
  | .regex inner pat _ => do
    let compiled ← compileAux opts useRefs inner
    pure (applyPattern pat compiled)
  | .min inner n => do
    let compiled ← compileAux opts useRefs inner
    pure (applyMin n compiled)
  | .max inner n => do
    let compiled ← compileAux opts useRefs inner
    pure (applyMax n compiled)
  | .nullable inner => do
    let compiled ← compileAux opts useRefs inner
    pure (.anyOf #[compiled, .null])
  | .optional inner | .exactOptional inner =>
    compileAux opts useRefs inner
  | .array elem => do
    let compiled ← compileAux opts useRefs elem
    pure (.array compiled)
  | .record _ value => do
    let compiled ← compileAux opts useRefs value
    pure (.object (properties := #[]) (required := #[]) (additionalProperties := some compiled))
  | .tuple elems => do
    let compiled ← elems.mapM (compileAux opts useRefs)
    pure (.tuple (prefixItems := compiled) (additionalItems := false))
  | .object fields catchall => do
    let mut props : Array (String × JsonSchema) := #[]
    let mut req : Array String := #[]
    for (k, expr, isOpt) in fields do
      let propSchema ← compileAux opts useRefs expr
      props := props.push (k, propSchema)
      if !isOpt && !isOptionalExpr expr then
        req := req.push k
    let addProps ← match catchall with
      | none => pure none
      | some ca => some <$> compileAux opts useRefs ca
    pure (.object (properties := props) (required := req) (additionalProperties := addProps))
  | .union members => do
    let compiled ← members.mapM (compileAux opts useRefs)
    pure (.anyOf compiled)
  | .discriminatedUnion disc members => do
    let compiled ← members.mapM (compileAux opts useRefs)
    pure (.oneOf (schemas := compiled) (discriminator := some disc))
  | .brand inner name => do
    let compiled ← compileAux opts useRefs inner
    if opts.emitBrandAsTitle then
      pure (withTitle name compiled)
    else
      pure compiled
  | .named name defn desc => do
    if useRefs then
      pure (JsonSchema.defRef name)
    else
      let compiled ← compileAux opts useRefs defn
      match opts.emitDescriptions, desc with
      | true, some d => pure (withDescription d compiled)
      | _, _ => pure compiled
  | .lazy inner =>
    compileAux opts useRefs inner
  | .raw _ (some js) =>
    pure js
  | .raw zod none =>
    match opts.rawFallback with
    | .emitAny => pure .any
    | .fail => throw (.unsupportedRaw zod)

/-- Compile a `SchemaExpr` into a self-contained inline `JsonSchema`. -/
public def ofExpr (e : SchemaExpr) (opts : EmitOptions := {}) :
    Except JsonSchemaError JsonSchema :=
  compileAux opts false e

/-- Compile a `SchemaExpr` as a top-level `$defs` entry, referencing nested named schemas via `#/$defs/<Name>`. -/
public def ofExprTopLevel (e : SchemaExpr) (opts : EmitOptions := {}) :
    Except JsonSchemaError JsonSchema :=
  match e with
  | .named _ defn desc => do
    let compiled ← compileAux opts true defn
    match opts.emitDescriptions, desc with
    | true, some d => pure (withDescription d compiled)
    | _, _ => pure compiled
  | other => compileAux opts true other

/-- Compile a `SchemaExpr` as a reference expression, replacing `.named` nodes (including the root) with `#/$defs/<Name>`. -/
public def ofExprRef (e : SchemaExpr) (opts : EmitOptions := {}) :
    Except JsonSchemaError JsonSchema :=
  compileAux opts true e

/-- Compile a `NamedSchemaDef` into a `(name, JsonSchema)` entry for `$defs`. -/
public def compileDef (opts : EmitOptions := {}) (d : NamedSchemaDef) :
    Except JsonSchemaError (String × JsonSchema) := do
  let compiled ← compileAux opts true d.definition
  let withDesc := match opts.emitDescriptions, d.description with
    | true, some desc => withDescription desc compiled
    | _, _ => compiled
  pure (d.name, withDesc)

/-- Compile `α`'s schema into a self-contained inline `JsonSchema`. -/
public def ofType (α : Type) [Schema α] (opts : EmitOptions := {}) :
    Except JsonSchemaError JsonSchema :=
  ofExpr (Schema.schema α) (opts := opts)

/-- Compile `α`'s schema into a Draft 2020-12 `JsonSchema.document` with `$schema` and `$defs`
for all nested named dependencies. -/
public def documentOfType (α : Type) [Schema α] (opts : EmitOptions := {}) :
    Except JsonSchemaError JsonSchema := do
  let expr := Schema.schema α
  let allNamed := expr.collectNamed
  match expr with
  | .named rootName _ _ =>
    let deps := allNamed.filter (·.name != rootName)
    let defs ← deps.mapM (compileDef (opts := opts))
    let root ← ofExprTopLevel expr (opts := opts)
    pure (.document (root := root) (defs := defs) (dialect := opts.dialect))
  | _ =>
    let defs ← allNamed.mapM (compileDef (opts := opts))
    let root ← ofExprRef expr (opts := opts)
    pure (.document (root := root) (defs := defs) (dialect := opts.dialect))

/-- Compile a `SchemaRegistry` into a Draft 2020-12 `JsonSchema.document` containing all registered
definitions under `$defs` in dependency order. -/
public def ofRegistry (reg : SchemaRegistry) (opts : EmitOptions := {}) :
    Except JsonSchemaError JsonSchema := do
  let defs ← reg.defs.mapM (compileDef (opts := opts))
  pure (.document (root := .any) (defs := defs) (dialect := opts.dialect))

/-- Render `α`'s Draft 2020-12 JSON Schema document as a pretty-printed JSON string. -/
public def toJsonString (α : Type) [Schema α] (opts : EmitOptions := {}) :
    Except JsonSchemaError String :=
  documentOfType α (opts := opts) |>.map (fun js => (Lean.toJson js).pretty)

end AppFrame.SDK.JsonSchema

namespace AppFrame.SDK

open AppFrame.HTTP (Router)

namespace ApiSpec

/-- Compile all registered named schemas in `spec` into a Draft 2020-12 `JsonSchema.document`. -/
public def toJsonSchema (spec : ApiSpec) (opts : JsonSchema.EmitOptions := {}) :
    Except JsonSchema.JsonSchemaError AppFrame.Schema.JsonSchema :=
  JsonSchema.ofRegistry spec.registry (opts := opts)

/-- Emit all registered named schemas in `spec` as a pretty-printed Draft 2020-12 JSON Schema string. -/
public def emitJsonSchema (spec : ApiSpec) (opts : JsonSchema.EmitOptions := {}) :
    Except JsonSchema.JsonSchemaError String :=
  spec.toJsonSchema (opts := opts) |>.map (fun js => (Lean.toJson js).pretty)

end ApiSpec

/-- Extract an `ApiSpec` from `router` and compile its schemas into a Draft 2020-12 `JsonSchema.document`. -/
public def toJsonSchema {S : Type} (router : Router S)
    (opts : JsonSchema.EmitOptions := {}) :
    Except JsonSchema.JsonSchemaError AppFrame.Schema.JsonSchema := do
  let spec ← match ApiSpec.fromRouter router with
    | .ok s => pure s
    | .error err => throw (.apiSpec err)
  spec.toJsonSchema (opts := opts)

/-- Extract an `ApiSpec` from `router` and emit its schemas as a pretty-printed Draft 2020-12 JSON Schema string. -/
public def emitJsonSchema {S : Type} (router : Router S)
    (opts : JsonSchema.EmitOptions := {}) :
    Except JsonSchema.JsonSchemaError String :=
  toJsonSchema router (opts := opts) |>.map (fun js => (Lean.toJson js).pretty)

end AppFrame.SDK
