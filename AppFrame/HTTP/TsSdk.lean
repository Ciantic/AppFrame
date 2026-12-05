module

public import Lean.Data.Json
public import AppFrame.HTTP.Zod

namespace AppFrame.HTTP

/-- Configuration options for emitting TypeScript SDK files (`types.ts`, `operations.ts`, `index.ts`). -/
public structure TsSdkOptions where
  zod : AppFrame.Zod.EmitOptions := {}
  sdkImport : String := "../operations.ts"
  typesImport : String := "./types.ts"
  excludeOperationIds : Array String := #["batch"]
  deriving Repr, BEq

/-- Generated TypeScript SDK file contents for a `Router` or `RouterSchemas`. -/
public structure TsSdkFiles where
  typesTs : String
  operationsTs : String
  indexTs : String
  deriving Repr, BEq

private def jsonStr (s : String) : String :=
  Lean.Json.str s |>.compress

private def appendUnique (acc : Array String) (items : Array String) : Array String :=
  items.foldl (fun a x => if a.contains x then a else a.push x) acc

private def collectRouteRefs (r : RouteSchemaSpec) : Array String := Id.run do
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

private def routeUsesZod (r : RouteSchemaSpec) : Bool :=
  let queryUses := r.metadata.querySchema |>.map (·.refUsesZod) |>.getD false
  let bodyUses := r.metadata.bodySchema |>.map (·.refUsesZod) |>.getD false
  let outUses := r.metadata.outputSchema |>.map (·.refUsesZod) |>.getD true
  let errUses := r.metadata.errors.any (fun e => e.schema.refUsesZod)
  queryUses || bodyUses || outUses || errUses

private def emitOperationFn (opId : String) (r : RouteSchemaSpec) : String := Id.run do
  let resType := r.metadata.outputSchema |>.map (·.renderTsType) |>.getD "unknown"
  let resSchema := r.metadata.outputSchema |>.map (·.renderRef) |>.getD "z.unknown()"
  let errType :=
    if r.metadata.errors.isEmpty then
      "never"
    else
      r.metadata.errors.toList.map (·.schema.renderTsType) |> String.intercalate " | "
  let errSchemas :=
    r.metadata.errors.toList.map (·.schema.renderRef) |> String.intercalate ", "
  let batchableStr := if r.metadata.batchable then "true" else "false"
  let transactionalStr := if r.metadata.transactional then "true" else "false"

  let (params, extraFields) :=
    match r.metadata.querySchema, r.metadata.bodySchema with
    | none, none =>
      ( "options?: OperationOptions",
        #[] )
    | none, some b =>
      ( s!"body: {b.renderTsType},\n  options?: OperationOptions",
        #[ "body,",
           s!"bodySchema: {b.renderRef}," ] )
    | some q, none =>
      let optMark := if q.isAllOptionalObject then "?" else ""
      ( s!"query{optMark}: {q.renderTsType},\n  options?: OperationOptions",
        #[ s!"query: encodeQueryParams(query, {q.renderRef})," ] )
    | some q, some b =>
      let qOptMark := if q.isAllOptionalObject then "?" else ""
      ( s!"input: \{ readonly query{qOptMark}: {q.renderTsType}; readonly body: {b.renderTsType} },\n  options?: OperationOptions",
        #[ s!"query: encodeQueryParams(input.query, {q.renderRef}),",
           "body: input.body,",
           s!"bodySchema: {b.renderRef}," ] )

  let mut bodyLines : Array String := #[
    s!"    kind: \"request\",",
    s!"    operationId: {jsonStr opId},",
    s!"    method: {jsonStr r.method.toUpper},",
    s!"    path: {jsonStr r.path},",
    s!"    batchable: {batchableStr},",
    s!"    transactional: {transactionalStr},"
  ]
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
  return s!"{headerSig}\n  return \{\n{fieldsStr}\n  };\n}"

private def emitOperationsModule (schemas : RouterSchemas) (opts : TsSdkOptions) : String := Id.run do
  let routes : Array (String × RouteSchemaSpec) :=
    schemas.routes.filterMap fun r =>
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

  let needsZod := routes.any fun (_, r) => routeUsesZod r
  let needsQuery := routes.any fun (_, r) => r.metadata.querySchema.isSome

  if needsZod then
    preamble := preamble.push s!"import \{ z } from {jsonStr opts.zod.zodImport};"

  let sdkSpecifiers : Array String :=
    (if needsQuery then #["encodeQueryParams"] else #[]) ++
    #["type HttpOperation", "type OperationOptions"]
  let sdkSpecLines := sdkSpecifiers.toList.map (fun s => s!"  {s},") |> String.intercalate "\n"
  preamble := preamble.push s!"import \{\n{sdkSpecLines}\n} from {jsonStr opts.sdkImport};"

  let mut refs : Array String := #[]
  for (_, r) in routes do
    refs := appendUnique refs (collectRouteRefs r)
  let sortedRefs := refs.qsort (· < ·)

  if !sortedRefs.isEmpty then
    let valueImports := sortedRefs.toList.map (fun n => s!"  {n}Schema,")
    let typeImports := sortedRefs.toList.map (fun n => s!"  type {n},")
    let allImports := (valueImports ++ typeImports) |> String.intercalate "\n"
    preamble := preamble.push s!"import \{\n{allImports}\n} from {jsonStr opts.typesImport};"

  let fns := routes.toList.map (fun (opId, r) => emitOperationFn opId r) |> String.intercalate "\n\n"
  let head := preamble.toList |> String.intercalate "\n"
  return s!"{head}\n\n{fns}\n"

private def emitIndexModule (opts : TsSdkOptions) : String := Id.run do
  let mut lines : Array String := #[]
  if let some h := opts.zod.header then
    lines := lines.push h
  lines := lines.push s!"export * from {jsonStr opts.typesImport};"
  lines := lines.push "export * from \"./operations.ts\";"
  return (lines.toList |> String.intercalate "\n") ++ "\n"

namespace RouterSchemas

/-- Emit the TypeScript `operations.ts` module for all named routes in `schemas`. -/
public def emitTsOperations (schemas : RouterSchemas) (opts : TsSdkOptions := {}) : String :=
  emitOperationsModule schemas opts

/-- Emit all TypeScript SDK files (`types.ts`, `operations.ts`, `index.ts`) for `schemas`. -/
public def emitTsSdk (schemas : RouterSchemas) (opts : TsSdkOptions := {}) : TsSdkFiles :=
  { typesTs := schemas.emitZodTs (opts := opts.zod)
    operationsTs := emitOperationsModule schemas opts
    indexTs := emitIndexModule opts }

/-- Write generated TypeScript SDK files (`types.ts`, `operations.ts`, `index.ts`) into `outDir`. -/
public def writeTsSdk (schemas : RouterSchemas) (outDir : System.FilePath)
    (opts : TsSdkOptions := {}) : IO Unit := do
  let files := schemas.emitTsSdk (opts := opts)
  IO.FS.createDirAll outDir
  IO.FS.writeFile (outDir / "types.ts") files.typesTs
  IO.FS.writeFile (outDir / "operations.ts") files.operationsTs
  IO.FS.writeFile (outDir / "index.ts") files.indexTs

end RouterSchemas

/-- Extract schemas from `router` and emit all TypeScript SDK files. -/
public def Router.emitTsSdk {S : Type} (router : Router S)
    (opts : TsSdkOptions := {}) : Except RouterSchemaError TsSdkFiles :=
  router.extractZodSchemas |>.map (·.emitTsSdk (opts := opts))

/-- Extract schemas from `router` and write generated TypeScript SDK files into `outDir`. -/
public def Router.writeTsSdk {S : Type} (router : Router S) (outDir : System.FilePath)
    (opts : TsSdkOptions := {}) : IO Unit := do
  match router.extractZodSchemas with
  | .error err => throw <| IO.userError (toString err)
  | .ok schemas => schemas.writeTsSdk outDir (opts := opts)

end AppFrame.HTTP
