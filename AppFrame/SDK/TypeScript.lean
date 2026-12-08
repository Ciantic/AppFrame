module

public import Lean.Data.Json
public import AppFrame.SDK.Spec
public import AppFrame.SDK.Zod

namespace AppFrame.SDK

open AppFrame.HTTP (Router)
open AppFrame.Schema (SchemaExpr)

/-- Configuration options for emitting TypeScript SDK files (`types.ts`, `operations.ts`, `index.ts`). -/
public structure TsOptions where
  zod : Zod.EmitOptions := {}
  sdkImport : String := "../operations.ts"
  typesImport : String := "./types.ts"
  excludeOperationIds : Array String := #["batch"]
  deriving Repr, BEq

/-- Generated TypeScript SDK file contents for a `Router` or `ApiSpec`. -/
public structure TsFiles where
  typesTs : String
  operationsTs : String
  indexTs : String
  deriving Repr, BEq

/-- Output produced by a `TsExtension` when emitting a custom operation in `operations.ts`. -/
public structure TsRouteEmit where
  usesZod : Bool := false
  sdkImports : Array String := #[]
  typeValueImports : Array String := #[]
  typeImports : Array String := #[]
  code : String
  deriving Repr, BEq

/-- Output produced by a `TsExtension` when emitting extra declarations in `types.ts`. -/
public structure TsTypesEmit where
  sdkImports : Array String := #[]
  blocks : Array String := #[]
  deriving Repr, BEq

/-- Pluggable TypeScript SDK emitter extension registered by downstream modules (such as
`AppFrame.Repository.Queryable.SDK`) to customize `types.ts` and `operations.ts` without coupling `AppFrame.SDK`
to feature-specific route metadata. -/
public structure TsExtension where
  name : String
  emitTypes : ApiSpec → TsOptions → TsTypesEmit := fun _ _ => {}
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

private def appendUnique (acc : Array String) (items : Array String) : Array String :=
  items.foldl (fun a x => if a.contains x then a else a.push x) acc

private def rootNamed? : SchemaExpr → Option String
  | .named name _ _ => some name
  | _ => none

private def collectDefaultRouteValueImports (r : RouteSpec) : Array String := Id.run do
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
  let pushOpt (acc : Array String) (e? : Option SchemaExpr) : Array String :=
    match e?.bind rootNamed? with
    | some name => appendUnique acc #[name]
    | none => acc
  refs := pushOpt refs r.metadata.querySchema
  refs := pushOpt refs r.metadata.bodySchema
  refs := pushOpt refs r.metadata.outputSchema
  for err in r.metadata.errors do
    if let some name := rootNamed? err.schema then
      refs := appendUnique refs #[name]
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
private def operationJsDoc (r : RouteSpec) : String := Id.run do
  let route := s!"{r.method.toUpper} {r.path}"
  let heading := s!"`{jsDocEscape route}`"
  let mut sections : Array (Array String) := #[#[heading]]
  let mut access : Array String := #[]
  if r.metadata.requireAuth then
    access := access.push "Requires authentication (`401` when unauthenticated)."
  if !r.metadata.permissions.isEmpty then
    access := access.push s!"Global permissions: {jsDocList r.metadata.permissions}."
  if !r.metadata.tenantPermissions.isEmpty then
    access := access.push
      s!"Tenant permissions: {jsDocList r.metadata.tenantPermissions} (held globally or in every owner tenant)."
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
  if !r.metadata.tenantPermissions.isEmpty then
    let items := r.metadata.tenantPermissions.map jsonStr |> String.intercalate ", "
    fields := fields.push s!"tenantPermissions: [{items}],"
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
      tsType := s!"z.infer<typeof {localName}>"
      localDecl? := some s!"const {localName} = {Zod.renderRef other (timestampTarget := timestampTarget)};" }

private def emitDefaultOperationFn (timestampTarget : Zod.TimestampTarget) (opId : String)
    (r : RouteSpec) : TsRouteEmit := Id.run do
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
    s!"    method: {jsonStr r.method.toUpper},",
    s!"    path: {jsonStr r.path},",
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
    typeValueImports := collectDefaultRouteValueImports r
    typeImports := collectDefaultRouteTypeImports r
    code
  }

private def emitOperationsModule (spec : ApiSpec) (opts : TsOptions)
    (extensions : Array TsExtension) : String := Id.run do
  let routes : Array (String × RouteSpec) :=
    spec.routes.filterMap fun r =>
      match r.metadata.operationId with
      | some opId =>
        if opts.excludeOperationIds.contains opId then none else some (opId, r)
      | none => none

  let mut preamble : Array String := #[]
  if let some h := opts.zod.header then
    preamble := preamble.push h

  if routes.isEmpty then
    preamble := preamble.push "export {};"
    return (preamble.toList |> String.intercalate "\n") ++ "\n"

  let emitted : Array TsRouteEmit := routes.map fun (opId, r) =>
    let emit :=
      match extensions.findSome? (fun ext => ext.emitRoute? spec opts opId r) with
      | some custom => custom
      | none => emitDefaultOperationFn opts.zod.timestampTarget opId r
    { emit with code := insertOperationDoc (operationJsDoc r) opId emit.code }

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

  let mut valueImports : Array String := #[]
  let mut typeRefs : Array String := #[]
  for e in emitted do
    valueImports := appendUnique valueImports e.typeValueImports
    typeRefs := appendUnique typeRefs e.typeImports
  let sortedValues := valueImports.qsort (· < ·)
  let sortedTypes := typeRefs.qsort (· < ·)

  if !sortedValues.isEmpty || !sortedTypes.isEmpty then
    let valueLines := sortedValues.toList.map (fun n => s!"  {n},")
    let typeLines := sortedTypes.toList.map (fun n => s!"  type {n},")
    let allImports := (valueLines ++ typeLines) |> String.intercalate "\n"
    preamble := preamble.push s!"import \{\n{allImports}\n} from {jsonStr opts.typesImport};"

  let fns := emitted.toList.map (·.code) |> String.intercalate "\n\n"
  let head := preamble.toList |> String.intercalate "\n"
  return s!"{head}\n\n{fns}\n"

private def emitTypesModule (spec : ApiSpec) (opts : TsOptions)
    (extensions : Array TsExtension) : String := Id.run do
  let baseZod := spec.emitZodTs (opts := opts.zod)
  let mut sdkValueImports : Array String := #[]
  let mut sdkTypeImports : Array String := #[]
  let mut extraBlocks : Array String := #[]
  for ext in extensions do
    let res := ext.emitTypes spec opts
    for imp in res.sdkImports do
      if imp.startsWith "type " then
        sdkTypeImports := appendUnique sdkTypeImports #[imp]
      else
        sdkValueImports := appendUnique sdkValueImports #[imp]
    extraBlocks := extraBlocks ++ res.blocks

  if extraBlocks.isEmpty && sdkValueImports.isEmpty && sdkTypeImports.isEmpty then
    return baseZod

  let sdkSpecifiers := (sdkValueImports.qsort (· < ·)) ++ (sdkTypeImports.qsort (· < ·))
  let withImport :=
    if sdkSpecifiers.isEmpty then
      baseZod
    else
      let sdkSpecLines := sdkSpecifiers.toList.map (fun s => s!"  {s},") |> String.intercalate "\n"
      let sdkImportBlock := s!"import \{\n{sdkSpecLines}\n} from {jsonStr opts.sdkImport};"
      let zodImportLine := s!"import \{ z } from {jsonStr opts.zod.zodImport};"
      baseZod.replace zodImportLine s!"{zodImportLine}\n{sdkImportBlock}"
  let blocksStr := extraBlocks.toList |> String.intercalate "\n\n"
  return s!"{withImport.trimAsciiEnd}\n\n{blocksStr}\n"

private def emitIndexModule (opts : TsOptions) : String := Id.run do
  let mut lines : Array String := #[]
  if let some h := opts.zod.header then
    lines := lines.push h
  lines := lines.push s!"export * from {jsonStr opts.typesImport};"
  lines := lines.push "export * from \"./operations.ts\";"
  return (lines.toList |> String.intercalate "\n") ++ "\n"

namespace ApiSpec

/-- Emit the TypeScript `operations.ts` module for all named routes in `spec`. -/
public def emitTsOperations (spec : ApiSpec) (opts : TsOptions := {})
    (extensions : Array TsExtension := #[]) : String :=
  emitOperationsModule spec opts extensions

/-- Emit all TypeScript SDK files (`types.ts`, `operations.ts`, `index.ts`) for `spec`. -/
public def emitTs (spec : ApiSpec) (opts : TsOptions := {})
    (extensions : Array TsExtension := #[]) : TsFiles :=
  { typesTs := emitTypesModule spec opts extensions
    operationsTs := emitOperationsModule spec opts extensions
    indexTs := emitIndexModule opts }

/-- Write generated TypeScript SDK files (`types.ts`, `operations.ts`, `index.ts`) into `outDir`,
automatically applying all registered `TsExtension`s. -/
public def writeTs (spec : ApiSpec) (outDir : System.FilePath)
    (opts : TsOptions := {}) (extensions : Option (Array TsExtension) := none) : IO Unit := do
  let exts ← match extensions with
    | some e => pure e
    | none => getTsExtensions
  let files := spec.emitTs (opts := opts) (extensions := exts)
  IO.FS.createDirAll outDir
  IO.FS.writeFile (outDir / "types.ts") files.typesTs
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
