module

public import Lean.Data.Json
public import AppFrame.SDK.Spec
public import AppFrame.SDK.Zod

namespace AppFrame.SDK

open AppFrame.Api (HttpBinding Router)
open AppFrame.Schema (NamedSchemaDef SchemaExpr SchemaRegistry)

/-- Configuration options for emitting TypeScript SDK files (`types.ts`, `schemas.ts`, `operations.ts`, `index.ts`). -/
public structure TsOptions where
  zod : Zod.EmitOptions := {}
  sdkImport : String := "../operations.ts"
  typesImport : String := "./types.ts"
  schemasImport : String := "./schemas.ts"
  excludeOperationIds : Array String := #["batch"]
  deriving Repr, BEq

/-- Generated TypeScript SDK file contents for a `Router` or `ApiSpec`. -/
public structure TsFiles where
  typesTs : String
  schemasTs : String
  operationsTs : String
  indexTs : String
  deriving Repr, BEq

/-- Output produced by a `TsExtension` when emitting a custom operation in `operations.ts`. -/
public structure TsRouteEmit where
  usesZod : Bool := false
  sdkImports : Array String := #[]
  schemaImports : Array String := #[]
  typeImports : Array String := #[]
  code : String
  deriving Repr, BEq

/-- Output produced by a `TsExtension` when emitting extra type declarations in `types.ts`. -/
public structure TsTypesEmit where
  sdkTypeImports : Array String := #[]
  blocks : Array String := #[]
  deriving Repr, BEq

/-- Output produced by a `TsExtension` when emitting extra schema declarations in `schemas.ts`. -/
public structure TsSchemasEmit where
  sdkValueImports : Array String := #[]
  sdkTypeImports : Array String := #[]
  typeImports : Array String := #[]
  blocks : Array String := #[]
  deriving Repr, BEq

/-- Pluggable TypeScript SDK emitter extension registered by downstream modules (such as
`AppFrame.Repository.Queryable.SDK`) to customize `types.ts`, `schemas.ts`, and `operations.ts`
without coupling `AppFrame.SDK` to feature-specific route metadata. -/
public structure TsExtension where
  name : String
  emitTypes : ApiSpec → TsOptions → TsTypesEmit := fun _ _ => {}
  emitSchemas : ApiSpec → TsOptions → TsSchemasEmit := fun _ _ => {}
  emitRoute? : ApiSpec → TsOptions → String → RouteSpec → Option TsRouteEmit := fun _ _ _ _ => none

private initialize tsExtensionsRef : IO.Ref (Array TsExtension) ← IO.mkRef #[]

/-- Register a `TsExtension` (deduplicated by `ext.name`) used automatically by `writeTs`. -/
public def registerTsExtension (ext : TsExtension) : IO Unit :=
  tsExtensionsRef.modify fun exts =>
    if exts.any (·.name == ext.name) then exts else exts.push ext

/-- Retrieve all registered `TsExtension`s. -/
public def getTsExtensions : IO (Array TsExtension) :=
  tsExtensionsRef.get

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

private def formatJsDoc (desc : String) : String :=
  let escaped := desc.replace "*/" "*\\/"
  let lines := escaped.splitOn "\n"
  match lines with
  | [single] => s!"/** {single} */"
  | _ =>
    let body := lines.map (fun l => if l.isEmpty then " *" else s!" * {l}") |> String.intercalate "\n"
    s!"/**\n{body}\n */"

private partial def usesCodecInRegistryAux (reg : SchemaRegistry) (target : Zod.TimestampTarget)
    (visited : Array String) (e : SchemaExpr) : Bool :=
  match e with
  | .bigIntString _ _ => true
  | .isoDatetime true => target != .isoString
  | .regex inner _ _ | .min inner _ | .max inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .brand inner _ | .named _ inner _ =>
    usesCodecInRegistryAux reg target visited inner
  | .recursiveRef name =>
    if visited.contains name then
      false
    else
      match reg.find? name with
      | some defn => usesCodecInRegistryAux reg target (visited.push name) defn.definition
      | none => false
  | .record k v =>
    usesCodecInRegistryAux reg target visited k || usesCodecInRegistryAux reg target visited v
  | .tuple elems | .union elems | .discriminatedUnion _ elems =>
    elems.any (usesCodecInRegistryAux reg target visited)
  | .object fields catchall =>
    fields.any (fun (_, el, _) => usesCodecInRegistryAux reg target visited el) ||
      (match catchall with | none => false | some ca => usesCodecInRegistryAux reg target visited ca)
  | _ => false

private partial def exprHasBrand : SchemaExpr → Bool
  | .brand _ _ => true
  | .regex inner _ _ | .min inner _ | .max inner _
  | .nullable inner | .optional inner | .exactOptional inner | .array inner
  | .named _ inner _ =>
    exprHasBrand inner
  | .record k v => exprHasBrand k || exprHasBrand v
  | .tuple elems | .union elems | .discriminatedUnion _ elems =>
    elems.any exprHasBrand
  | .object fields catchall =>
    fields.any (fun (_, el, _) => exprHasBrand el) ||
      (match catchall with | none => false | some ca => exprHasBrand ca)
  | _ => false

private def registryHasBrand (reg : SchemaRegistry) : Bool :=
  reg.defs.any (fun d => exprHasBrand d.definition)

private partial def renderTsTypeAux (target : Zod.TimestampTarget) (indent : Nat) : SchemaExpr → String
  | .string | .email | .uuid | .uuidv7 | .isoDate | .isoTime => "string"
  | .isoDatetime true =>
    match target with
    | .date => "Date"
    | .temporalInstant => "Temporal.Instant"
    | .isoString => "string"
  | .isoDatetime false => "string"
  | .number | .int => "number"
  | .bigIntString _ _ => "bigint"
  | .boolean => "boolean"
  | .null => "null"
  | .unknown => "unknown"
  | .literal v => jsonStr v
  | .enum vals => vals.toList.map jsonStr |> String.intercalate " | "
  | .regex inner _ _ | .min inner _ | .max inner _ =>
    renderTsTypeAux target indent inner
  | .brand inner name =>
    let s := renderTsTypeAux target indent inner
    if s.contains '|' then s!"({s}) & $brand<{jsonStr name}>" else s!"{s} & $brand<{jsonStr name}>"
  | .nullable inner =>
    let s := renderTsTypeAux target indent inner
    s!"{s} | null"
  | .optional inner =>
    let s := renderTsTypeAux target indent inner
    s!"{s} | undefined"
  | .exactOptional inner =>
    renderTsTypeAux target indent inner
  | .array elem =>
    let s := renderTsTypeAux target indent elem
    if s.contains '|' || s.contains '&' || s.contains ' ' then s!"({s})[]" else s!"{s}[]"
  | .record k v =>
    s!"Record<{renderTsTypeAux target indent k}, {renderTsTypeAux target indent v}>"
  | .tuple elems =>
    let items := elems.toList.map (renderTsTypeAux target indent) |> String.intercalate ", "
    s!"[{items}]"
  | .object fields catchall =>
    let childIndent := indent + 1
    let prefixStr := indentStr childIndent
    let fieldLines := fields.toList.map fun (k, expr, isOpt) =>
      match expr with
      | .exactOptional inner =>
        s!"{prefixStr}{formatKey k}?: {renderTsTypeAux target childIndent inner};"
      | .optional inner =>
        s!"{prefixStr}{formatKey k}?: {renderTsTypeAux target childIndent inner} | undefined;"
      | other =>
        let optMark := if isOpt then "?" else ""
        s!"{prefixStr}{formatKey k}{optMark}: {renderTsTypeAux target childIndent other};"
    let lines := match catchall with
      | some ca => fieldLines ++ [s!"{prefixStr}[key: string]: {renderTsTypeAux target childIndent ca};"]
      | none => fieldLines
    if lines.isEmpty then "{}"
    else
      let body := String.intercalate "\n" lines
      s!"\{\n{body}\n{indentStr indent}}"
  | .union members | .discriminatedUnion _ members =>
    members.toList.map (renderTsTypeAux target indent) |> String.intercalate " | "
  | .named name _ _ | .recursiveRef name => name

/-- Render a `SchemaExpr` as a pure TypeScript type expression. -/
public def renderTsType (e : SchemaExpr) (timestampTarget : Zod.TimestampTarget := .date) : String :=
  renderTsTypeAux timestampTarget 0 e

private partial def renderTsWireTypeAux (reg : SchemaRegistry) (target : Zod.TimestampTarget)
    (indent : Nat) : SchemaExpr → String
  | .string | .email | .uuid | .uuidv7 | .isoDate | .isoTime | .isoDatetime _ | .bigIntString _ _ => "string"
  | .number | .int => "number"
  | .boolean => "boolean"
  | .null => "null"
  | .unknown => "unknown"
  | .literal v => jsonStr v
  | .enum vals => vals.toList.map jsonStr |> String.intercalate " | "
  | .regex inner _ _ | .min inner _ | .max inner _ | .brand inner _ =>
    renderTsWireTypeAux reg target indent inner
  | .nullable inner =>
    s!"{renderTsWireTypeAux reg target indent inner} | null"
  | .optional inner =>
    s!"{renderTsWireTypeAux reg target indent inner} | undefined"
  | .exactOptional inner =>
    renderTsWireTypeAux reg target indent inner
  | .array elem =>
    let s := renderTsWireTypeAux reg target indent elem
    if s.contains '|' || s.contains '&' || s.contains ' ' then s!"({s})[]" else s!"{s}[]"
  | .record k v =>
    s!"Record<{renderTsWireTypeAux reg target indent k}, {renderTsWireTypeAux reg target indent v}>"
  | .tuple elems =>
    let items := elems.toList.map (renderTsWireTypeAux reg target indent) |> String.intercalate ", "
    s!"[{items}]"
  | .object fields catchall =>
    let childIndent := indent + 1
    let prefixStr := indentStr childIndent
    let fieldLines := fields.toList.map fun (k, expr, isOpt) =>
      match expr with
      | .exactOptional inner =>
        s!"{prefixStr}{formatKey k}?: {renderTsWireTypeAux reg target childIndent inner};"
      | .optional inner =>
        s!"{prefixStr}{formatKey k}?: {renderTsWireTypeAux reg target childIndent inner} | undefined;"
      | other =>
        let optMark := if isOpt then "?" else ""
        s!"{prefixStr}{formatKey k}{optMark}: {renderTsWireTypeAux reg target childIndent other};"
    let lines := match catchall with
      | some ca => fieldLines ++ [s!"{prefixStr}[key: string]: {renderTsWireTypeAux reg target childIndent ca};"]
      | none => fieldLines
    if lines.isEmpty then "{}"
    else
      let body := String.intercalate "\n" lines
      s!"\{\n{body}\n{indentStr indent}}"
  | .union members | .discriminatedUnion _ members =>
    members.toList.map (renderTsWireTypeAux reg target indent) |> String.intercalate " | "
  | .named name _ _ | .recursiveRef name =>
    match reg.find? name with
    | some defn =>
      if usesCodecInRegistryAux reg target #[name] defn.definition then s!"{name}Wire" else name
    | none => name

private def emitTypeDef (opts : Zod.EmitOptions) (reg : SchemaRegistry) (hasCodec : Bool)
    (d : NamedSchemaDef) : String := Id.run do
  let mut lines : Array String := #[]
  if opts.emitJsDoc then
    if let some desc := d.description then
      lines := lines.push (formatJsDoc desc)
  let tsType := renderTsTypeAux opts.timestampTarget 0 d.definition
  lines := lines.push s!"export type {d.name} = {tsType};"
  if opts.emitWireTypes && hasCodec then
    let wireType := renderTsWireTypeAux reg opts.timestampTarget 0 d.definition
    lines := lines.push s!"export type {d.name}Wire = {wireType};"
  lines.toList |> String.intercalate "\n"

/-- Emit a pure TypeScript module containing type definitions for all named schemas in `reg`. -/
public def emitTsTypesModule (opts : Zod.EmitOptions := {}) (reg : SchemaRegistry) : String := Id.run do
  let mut preamble : Array String := #[]
  if let some h := opts.header then
    preamble := preamble.push h
  if registryHasBrand reg then
    let importLit := Lean.Json.str opts.zodImport |>.compress
    preamble := preamble.push s!"import type \{ $brand } from {importLit};"
  if reg.isEmpty then
    if preamble.isEmpty then
      return "export {};\n"
    let head := preamble.toList |> String.intercalate "\n"
    return s!"{head}\n"
  let head := preamble.toList |> String.intercalate "\n"
  let body := reg.defs.toList.map (fun d =>
    let hasCodec := usesCodecInRegistryAux reg opts.timestampTarget #[d.name] d.definition
    emitTypeDef opts reg hasCodec d) |> String.intercalate "\n\n"
  return s!"{head}\n\n{body}\n"

private def appendUnique (acc : Array String) (items : Array String) : Array String :=
  items.foldl (fun a x => if a.contains x then a else a.push x) acc

private def rootNamed? : SchemaExpr → Option String
  | .named name _ _ => some name
  | _ => none

private def collectDefaultRouteSchemaImports (r : RouteSpec) : Array String := Id.run do
  let mut imports : Array String := #[]
  if let some q := r.metadata.querySchema then
    imports := appendUnique imports (q.collectDirectRefs.map fun n => s!"{n}Schema")
  if let some b := r.metadata.bodySchema then
    imports := appendUnique imports (b.collectDirectRefs.map fun n => s!"{n}Schema")
  if let some o := r.metadata.outputSchema then
    imports := appendUnique imports (o.collectDirectRefs.map fun n => s!"{n}Schema")
  for err in r.metadata.errors do
    imports := appendUnique imports (err.schema.collectDirectRefs.map fun n => s!"{n}Schema")
  return imports

private def collectDefaultRouteTypeImports (r : RouteSpec) : Array String := Id.run do
  let mut refs : Array String := #[]
  if let some q := r.metadata.querySchema then
    refs := appendUnique refs q.collectDirectRefs
  if let some b := r.metadata.bodySchema then
    refs := appendUnique refs b.collectDirectRefs
  if let some o := r.metadata.outputSchema then
    refs := appendUnique refs o.collectDirectRefs
  for err in r.metadata.errors do
    refs := appendUnique refs err.schema.collectDirectRefs
  return refs

private def defaultRouteUsesZod (r : RouteSpec) : Bool :=
  let queryUses := r.metadata.querySchema |>.map Zod.refUsesZod |>.getD false
  let bodyUses := r.metadata.bodySchema |>.map Zod.refUsesZod |>.getD false
  let outUses := r.metadata.outputSchema |>.map Zod.refUsesZod |>.getD true
  let errUses := r.metadata.errors.any (fun e => Zod.refUsesZod e.schema)
  queryUses || bodyUses || outUses || errUses

/-- Escape text so it can be embedded inside a JSDoc block comment without closing it early. -/
private def jsDocEscape (s : String) : String :=
  s.replace "*/" "*\\/"

private def jsDocList (items : List String) : String :=
  items.map (fun item => s!"`{jsDocEscape item}`") |> String.intercalate ", "

/-- Render the JSDoc block for a generated operation: method/path plus the authentication and
permission requirements recorded in `RouteMeta`. Applied to default *and* extension-emitted
operations, so the documentation stays accurate even when an extension generates the code. -/
private def operationJsDoc (r : RouteSpec) (binding : HttpBinding) : String := Id.run do
  let route := s!"{binding.method.toUpper} {binding.path}"
  let heading := s!"`{jsDocEscape route}`"
  let mut sections : Array (Array String) := #[#[heading]]
  let mut access : Array String := #[]
  if r.metadata.requireAuth then
    access := access.push "Requires authentication (`401` when unauthenticated)."
  if !r.metadata.permissions.isEmpty then
    access := access.push s!"Global permissions: {jsDocList r.metadata.permissions}."
  if !r.metadata.scopedPermissions.isEmpty then
    access := access.push
      s!"Scoped permissions: {jsDocList r.metadata.scopedPermissions} (held globally or for every target scope)."
  if !access.isEmpty then
    sections := sections.push access
  let content :=
    sections.toList.map (fun ls => ls.toList |> String.intercalate "\n")
      |> String.intercalate "\n\n"
  let lines := content.splitOn "\n" |>.map (fun l => if l.isEmpty then " *" else s!" * {l}")
  s!"/**\n{lines |> String.intercalate "\n"}\n */"

/-- TypeScript descriptor fields mirroring `RouteMeta.requireAuth` and the permission metadata.
Only non-default values are emitted to keep descriptors compact; the matching `HttpOperation`
fields are optional. Shared by the default emitter and `TsExtension`s that emit their own
operation object literals. -/
public def permissionDescriptorFields (r : RouteSpec) : Array String := Id.run do
  let mut fields : Array String := #[]
  if r.metadata.requireAuth then
    fields := fields.push "requireAuth: true,"
  if !r.metadata.permissions.isEmpty then
    let items := r.metadata.permissions.map jsonStr |> String.intercalate ", "
    fields := fields.push s!"permissions: [{items}],"
  if !r.metadata.scopedPermissions.isEmpty then
    let items := r.metadata.scopedPermissions.map jsonStr |> String.intercalate ", "
    fields := fields.push s!"scopedPermissions: [{items}],"
  return fields

/-- Insert `doc` immediately above the `export function <opId>` declaration in `code`, so the
comment attaches to the operation function even when the code is preceded by local schema
`const` declarations. -/
private def insertOperationDoc (doc : String) (opId : String) (code : String) : String :=
  let marker := s!"export function {opId}"
  if code.startsWith marker then
    s!"{doc}\n{code}"
  else
    let lineMarker := s!"\n{marker}"
    match code.splitOn lineMarker with
    | before :: after :: [] => s!"{before}\n{doc}{lineMarker}{after}"
    | _ => s!"{doc}\n{code}"

private structure ResolvedSchemaRef where
  schemaRef : String
  tsType : String
  localDecl? : Option String := none

private def resolveSchemaRef (timestampTarget : Zod.TimestampTarget) (localName : String)
    (e : SchemaExpr) : ResolvedSchemaRef :=
  match e with
  | .named name _ _ =>
    { schemaRef := s!"{name}Schema"
      tsType := name }
  | other =>
    { schemaRef := localName
      tsType := renderTsType other (timestampTarget := timestampTarget)
      localDecl? := some s!"const {localName} = {Zod.renderRef other (timestampTarget := timestampTarget)};" }

private def emitDefaultOperationFn (timestampTarget : Zod.TimestampTarget) (opId : String)
    (r : RouteSpec) (binding : HttpBinding) : TsRouteEmit := Id.run do
  let mut localDecls : Array String := #[]
  let pushLocal (decls : Array String) (res : ResolvedSchemaRef) : Array String :=
    match res.localDecl? with
    | some d => decls.push d
    | none => decls

  let queryRef? := r.metadata.querySchema.map (resolveSchemaRef timestampTarget s!"{opId}QuerySchema")
  if let some q := queryRef? then
    localDecls := pushLocal localDecls q

  let bodyRef? := r.metadata.bodySchema.map (resolveSchemaRef timestampTarget s!"{opId}BodySchema")
  if let some b := bodyRef? then
    localDecls := pushLocal localDecls b

  let outRef? := r.metadata.outputSchema.map (resolveSchemaRef timestampTarget s!"{opId}ResponseSchema")
  if let some o := outRef? then
    localDecls := pushLocal localDecls o
  let (resSchema, resType) :=
    match outRef? with
    | some o => (o.schemaRef, o.tsType)
    | none => ("z.unknown()", "unknown")

  let mut errSchemaRefs : Array String := #[]
  let mut errTypes : Array String := #[]
  for i in [:r.metadata.errors.size] do
    if let some err := r.metadata.errors[i]? then
      let res := resolveSchemaRef timestampTarget s!"{opId}Error{i}Schema" err.schema
      localDecls := pushLocal localDecls res
      errSchemaRefs := errSchemaRefs.push res.schemaRef
      errTypes := errTypes.push res.tsType

  let errType :=
    if errTypes.isEmpty then "never"
    else errTypes.toList |> String.intercalate " | "
  let errSchemas := errSchemaRefs.toList |> String.intercalate ", "
  let batchableStr := if r.metadata.batchable then "true" else "false"
  let transactionalStr := if r.metadata.transactional then "true" else "false"

  let (params, extraFields) :=
    match r.metadata.querySchema, queryRef?, bodyRef? with
    | none, _, none =>
      ( "options?: OperationOptions",
        #[] )
    | none, _, some b =>
      ( s!"body: {b.tsType},\n  options?: OperationOptions",
        #[ "body,",
           s!"bodySchema: {b.schemaRef}," ] )
    | some qExpr, some q, none =>
      let optMark := if qExpr.isAllOptionalObject then "?" else ""
      ( s!"query{optMark}: {q.tsType},\n  options?: OperationOptions",
        #[ s!"query: encodeQueryParams(query, {q.schemaRef})," ] )
    | some qExpr, some q, some b =>
      let qOptMark := if qExpr.isAllOptionalObject then "?" else ""
      ( s!"input: \{ readonly query{qOptMark}: {q.tsType}; readonly body: {b.tsType} },\n  options?: OperationOptions",
        #[ s!"query: encodeQueryParams(input.query, {q.schemaRef}),",
           "body: input.body,",
           s!"bodySchema: {b.schemaRef}," ] )
    | _, _, _ =>
      ( "options?: OperationOptions", #[] )

  let mut bodyLines : Array String := #[
    s!"    kind: \"request\",",
    s!"    operationId: {jsonStr opId},",
    s!"    method: {jsonStr binding.method.toUpper},",
    s!"    path: {jsonStr binding.path},",
    s!"    batchable: {batchableStr},",
    s!"    transactional: {transactionalStr},"
  ]
  for line in permissionDescriptorFields r do
    bodyLines := bodyLines.push s!"    {line}"
  for line in extraFields do
    bodyLines := bodyLines.push s!"    {line}"
  bodyLines := bodyLines.push s!"    responseSchema: {resSchema},"
  bodyLines := bodyLines.push s!"    errors: [{errSchemas}],"
  bodyLines := bodyLines.push "    ...(options?.id !== undefined ? { id: options.id } : {}),"

  let returnType := s!"HttpOperation<{resType}, {errType}, {batchableStr}, {transactionalStr}>"
  let fieldsStr := bodyLines.toList |> String.intercalate "\n"
  let headerSig :=
    if params.contains '\n' then
      s!"export function {opId}(\n  {params},\n): {returnType} \{"
    else
      s!"export function {opId}({params}): {returnType} \{"
  let fnStr := s!"{headerSig}\n  return \{\n{fieldsStr}\n  };\n}"
  let code :=
    if localDecls.isEmpty then fnStr
    else
      let declsStr := localDecls.toList |> String.intercalate "\n"
      s!"{declsStr}\n{fnStr}"
  return {
    usesZod := defaultRouteUsesZod r
    sdkImports := if r.metadata.querySchema.isSome then #["encodeQueryParams"] else #[]
    schemaImports := collectDefaultRouteSchemaImports r
    typeImports := collectDefaultRouteTypeImports r
    code
  }

private def emitOperationsModule (spec : ApiSpec) (opts : TsOptions)
    (extensions : Array TsExtension) : String := Id.run do
  let routes : Array (String × RouteSpec × HttpBinding) :=
    spec.routes.filterMap fun r => do
      let binding ← r.http?
      if opts.excludeOperationIds.contains r.operationId then none
      else some (r.operationId, r, binding)

  let mut preamble : Array String := #[]
  if let some h := opts.zod.header then
    preamble := preamble.push h

  if routes.isEmpty then
    preamble := preamble.push "export {};"
    return (preamble.toList |> String.intercalate "\n") ++ "\n"

  let emitted : Array TsRouteEmit := routes.map fun (opId, r, binding) =>
    let emit :=
      match extensions.findSome? (fun ext => ext.emitRoute? spec opts opId r) with
      | some custom => custom
      | none => emitDefaultOperationFn opts.zod.timestampTarget opId r binding
    { emit with code := insertOperationDoc (operationJsDoc r binding) opId emit.code }

  let needsZod := emitted.any (·.usesZod)
  if needsZod then
    preamble := preamble.push s!"import \{ z } from {jsonStr opts.zod.zodImport};"

  let mut sdkValueSpecifiers : Array String := #[]
  let mut sdkTypeSpecifiers : Array String := #["type HttpOperation", "type OperationOptions"]
  for e in emitted do
    for imp in e.sdkImports do
      if imp.startsWith "type " then
        sdkTypeSpecifiers := appendUnique sdkTypeSpecifiers #[imp]
      else
        sdkValueSpecifiers := appendUnique sdkValueSpecifiers #[imp]
  let sdkSpecifiers := (sdkValueSpecifiers.qsort (· < ·)) ++ (sdkTypeSpecifiers.qsort (· < ·))
  let sdkSpecLines := sdkSpecifiers.toList.map (fun s => s!"  {s},") |> String.intercalate "\n"
  preamble := preamble.push s!"import \{\n{sdkSpecLines}\n} from {jsonStr opts.sdkImport};"

  let mut schemaRefs : Array String := #[]
  let mut typeRefs : Array String := #[]
  for e in emitted do
    schemaRefs := appendUnique schemaRefs e.schemaImports
    typeRefs := appendUnique typeRefs e.typeImports
  let sortedSchemas := schemaRefs.qsort (· < ·)
  let sortedTypes := typeRefs.qsort (· < ·)

  if !sortedSchemas.isEmpty then
    let schemaLines := sortedSchemas.toList.map (fun n => s!"  {n},") |> String.intercalate "\n"
    preamble := preamble.push s!"import \{\n{schemaLines}\n} from {jsonStr opts.schemasImport};"

  if !sortedTypes.isEmpty then
    let typeLines := sortedTypes.toList.map (fun n => s!"  {n},") |> String.intercalate "\n"
    preamble := preamble.push s!"import type \{\n{typeLines}\n} from {jsonStr opts.typesImport};"

  let fns := emitted.toList.map (·.code) |> String.intercalate "\n\n"
  let head := preamble.toList |> String.intercalate "\n"
  return s!"{head}\n\n{fns}\n"

private def insertAfterPreamble (base : String) (extraLine : String) : String :=
  if base == "export {};\n" then
    s!"{extraLine}\n"
  else
    match base.splitOn "\n\n" with
    | head :: rest =>
      if rest.isEmpty then
        s!"{base.trimAsciiEnd}\n{extraLine}\n"
      else
        let restStr := String.intercalate "\n\n" rest
        s!"{head}\n{extraLine}\n\n{restStr}"
    | [] => s!"{extraLine}\n"

private def emitTypesModule (spec : ApiSpec) (opts : TsOptions)
    (extensions : Array TsExtension) : String := Id.run do
  let baseTypes := emitTsTypesModule (opts := opts.zod) spec.registry
  let mut sdkTypeImports : Array String := #[]
  let mut extraBlocks : Array String := #[]
  for ext in extensions do
    let res := ext.emitTypes spec opts
    sdkTypeImports := appendUnique sdkTypeImports res.sdkTypeImports
    extraBlocks := extraBlocks ++ res.blocks

  if extraBlocks.isEmpty && sdkTypeImports.isEmpty then
    return baseTypes

  let withImport :=
    if sdkTypeImports.isEmpty then
      baseTypes
    else
      let specLines := (sdkTypeImports.qsort (· < ·)).toList.map (fun s => s!"  {s},") |> String.intercalate "\n"
      let sdkImportBlock := s!"import type \{\n{specLines}\n} from {jsonStr opts.sdkImport};"
      insertAfterPreamble baseTypes sdkImportBlock
  if extraBlocks.isEmpty then
    return withImport
  let blocksStr := extraBlocks.toList |> String.intercalate "\n\n"
  return s!"{withImport.trimAsciiEnd}\n\n{blocksStr}\n"

private def emitSchemasModule (spec : ApiSpec) (opts : TsOptions)
    (extensions : Array TsExtension) : String := Id.run do
  let mut sdkValueImports : Array String := #[]
  let mut sdkTypeImports : Array String := #[]
  let mut extTypeImports : Array String := #[]
  let mut extraBlocks : Array String := #[]
  for ext in extensions do
    let res := ext.emitSchemas spec opts
    sdkValueImports := appendUnique sdkValueImports res.sdkValueImports
    sdkTypeImports := appendUnique sdkTypeImports (res.sdkTypeImports.map (fun s => s!"type {s}"))
    extTypeImports := appendUnique extTypeImports res.typeImports
    extraBlocks := extraBlocks ++ res.blocks

  let baseSchemas :=
    Zod.emitSchemasModule (opts := opts.zod) (typesImport := opts.typesImport)
      (reg := spec.registry) (extraTypeImports := extTypeImports)

  if extraBlocks.isEmpty && sdkValueImports.isEmpty && sdkTypeImports.isEmpty then
    return baseSchemas

  let sdkSpecifiers := (sdkValueImports.qsort (· < ·)) ++ (sdkTypeImports.qsort (· < ·))
  let withImport :=
    if sdkSpecifiers.isEmpty then
      baseSchemas
    else
      let sdkSpecLines := sdkSpecifiers.toList.map (fun s => s!"  {s},") |> String.intercalate "\n"
      let sdkImportBlock := s!"import \{\n{sdkSpecLines}\n} from {jsonStr opts.sdkImport};"
      let zodImportLine := s!"import \{ z } from {jsonStr opts.zod.zodImport};"
      baseSchemas.replace zodImportLine s!"{zodImportLine}\n{sdkImportBlock}"
  if extraBlocks.isEmpty then
    return withImport
  let blocksStr := extraBlocks.toList |> String.intercalate "\n\n"
  return s!"{withImport.trimAsciiEnd}\n\n{blocksStr}\n"

private def emitIndexModule (opts : TsOptions) : String := Id.run do
  let mut lines : Array String := #[]
  if let some h := opts.zod.header then
    lines := lines.push h
  lines := lines.push s!"export * from {jsonStr opts.typesImport};"
  lines := lines.push s!"export * from {jsonStr opts.schemasImport};"
  lines := lines.push "export * from \"./operations.ts\";"
  return (lines.toList |> String.intercalate "\n") ++ "\n"

namespace ApiSpec

/-- Emit the TypeScript `operations.ts` module for all named routes in `spec`. -/
public def emitTsOperations (spec : ApiSpec) (opts : TsOptions := {})
    (extensions : Array TsExtension := #[]) : String :=
  emitOperationsModule spec opts extensions

/-- Emit all TypeScript SDK files (`types.ts`, `schemas.ts`, `operations.ts`, `index.ts`) for `spec`. -/
public def emitTs (spec : ApiSpec) (opts : TsOptions := {})
    (extensions : Array TsExtension := #[]) : TsFiles :=
  { typesTs := emitTypesModule spec opts extensions
    schemasTs := emitSchemasModule spec opts extensions
    operationsTs := emitOperationsModule spec opts extensions
    indexTs := emitIndexModule opts }

/-- Write generated TypeScript SDK files (`types.ts`, `schemas.ts`, `operations.ts`, `index.ts`) into `outDir`,
automatically applying all registered `TsExtension`s. -/
public def writeTs (spec : ApiSpec) (outDir : System.FilePath)
    (opts : TsOptions := {}) (extensions : Option (Array TsExtension) := none) : IO Unit := do
  let exts ← match extensions with
    | some e => pure e
    | none => getTsExtensions
  let files := spec.emitTs (opts := opts) (extensions := exts)
  IO.FS.createDirAll outDir
  IO.FS.writeFile (outDir / "types.ts") files.typesTs
  IO.FS.writeFile (outDir / "schemas.ts") files.schemasTs
  IO.FS.writeFile (outDir / "operations.ts") files.operationsTs
  IO.FS.writeFile (outDir / "index.ts") files.indexTs

end ApiSpec

/-- Extract an `ApiSpec` from `router` and emit all TypeScript SDK files. -/
public def emitTs {S : Type} (router : Router S)
    (opts : TsOptions := {}) (extensions : Array TsExtension := #[]) : Except ApiSpecError TsFiles :=
  ApiSpec.fromRouter router |>.map (·.emitTs (opts := opts) (extensions := extensions))

/-- Extract an `ApiSpec` from `router` and write generated TypeScript SDK files into `outDir`,
automatically applying all registered `TsExtension`s. -/
public def writeTs {S : Type} (router : Router S) (outDir : System.FilePath)
    (opts : TsOptions := {}) (extensions : Option (Array TsExtension) := none) : IO Unit := do
  match ApiSpec.fromRouter router with
  | .error err => throw <| IO.userError (toString err)
  | .ok spec => spec.writeTs outDir (opts := opts) (extensions := extensions)

end AppFrame.SDK
