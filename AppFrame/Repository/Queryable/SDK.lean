module

public import Lean.Data.Json
public import AppFrame.Repository.Queryable.Schema
public import AppFrame.SDK.TypeScript
public import AppFrame.SDK.Zod

namespace AppFrame.Repository.Queryable.SDK

open AppFrame.Repository.Queryable (QueryEntitySpec QueryRouteSpec)
open AppFrame.Schema (SchemaExpr)
open AppFrame.SDK (ApiSpec RouteSpec TsExtension TsOptions TsRouteEmit TsSchemasEmit TsTypesEmit
  permissionDescriptorFields)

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

private def appendUnique (acc : Array String) (items : Array String) : Array String :=
  items.foldl (fun a x => if a.contains x then a else a.push x) acc

private def rootNamed? : SchemaExpr → Option String
  | .named name _ _ => some name
  | _ => none

private def emitQueryEntityTypes (timestampTarget : AppFrame.SDK.Zod.TimestampTarget)
    (entity : QueryEntitySpec) : String := Id.run do
  let e := entity.entityName
  let hasRelations := !entity.relations.isEmpty
  let mut blocks : Array String := #[]

  let fieldTypeLines := entity.fields.toList.map fun f =>
    let fieldExpr := QueryEntitySpec.projectionFieldSchema f
    let typeStr := AppFrame.SDK.renderTsType fieldExpr (timestampTarget := timestampTarget)
    s!"  {formatKey f.name}: {typeStr};"
  let fieldsBody := String.intercalate "\n" fieldTypeLines
  blocks := blocks.push s!"export type {e}Fields = \{\n{fieldsBody}\n};"

  if hasRelations then
    let incTerms := entity.relations.toList.map fun r =>
      let childQueryTy :=
        match r.cardinality with
        | .one | .optionalOne => s!"{r.targetEntity}ReferenceInclude"
        | .many => s!"{r.targetEntity}Query"
      let mkSelected (arg : String) : String :=
        match r.cardinality with
        | .one => s!"{r.targetEntity}Selected<{arg}>"
        | .optionalOne => s!"{r.targetEntity}Selected<{arg}> | null"
        | .many => s!"{r.targetEntity}Selected<{arg}>[]"
      let k := formatKey r.name
      s!"(TInclude extends \{ readonly {k}: infer C extends {childQueryTy} } ? \{ {k}: {mkSelected "C"} } : TInclude extends \{ readonly {k}?: infer C extends {childQueryTy} | null | undefined } ? {childQueryTy} extends NonNullable<C> ? \{ {k}?: {mkSelected "NonNullable<C>"} } : unknown : unknown)"
    let incIntersection := String.intercalate " & " incTerms
    blocks := blocks.push s!"export type {e}Included<TInclude extends {e}Include | null | undefined> = {incIntersection};"

    blocks := blocks.push s!"export type {e}Selected<\n  TQuery extends \{\n    readonly select?: readonly {e}Field[] | null | undefined;\n    readonly include?: {e}Include | null | undefined;\n  } | undefined = undefined,\n> =\n  SelectedFields<\n    {e}Fields,\n    TQuery extends \{ readonly select: infer S extends readonly {e}Field[] | null | undefined }\n      ? S\n      : TQuery extends \{ readonly select?: infer S extends readonly {e}Field[] | null | undefined }\n        ? (S extends readonly (infer K)[] ? ({e}Field extends K ? S : undefined) : undefined)\n        : undefined\n  > & (TQuery extends \{ readonly include: infer I extends {e}Include }\n    ? {e}Included<I>\n    : TQuery extends \{ readonly include?: infer I extends {e}Include | null | undefined }\n      ? ({e}Include extends NonNullable<I> ? {e}Included<NonNullable<I>> : unknown)\n      : unknown);"
  else
    blocks := blocks.push s!"export type {e}Selected<\n  TQuery extends \{\n    readonly select?: readonly {e}Field[] | null | undefined;\n  } | undefined = undefined,\n> =\n  SelectedFields<\n    {e}Fields,\n    TQuery extends \{ readonly select: infer S extends readonly {e}Field[] | null | undefined }\n      ? S\n      : TQuery extends \{ readonly select?: infer S extends readonly {e}Field[] | null | undefined }\n        ? (S extends readonly (infer K)[] ? ({e}Field extends K ? S : undefined) : undefined)\n        : undefined\n  >;"

  return blocks.toList |> String.intercalate "\n\n"

private def emitQueryEntitySchemas (timestampTarget : AppFrame.SDK.Zod.TimestampTarget)
    (allEntities : Array QueryEntitySpec) (entity : QueryEntitySpec) : String := Id.run do
  let e := entity.entityName
  let hasRelations := !entity.relations.isEmpty
  let mut blocks : Array String := #[]

  let fieldSchemaLines := entity.fields.toList.map fun f =>
    let fieldExpr := QueryEntitySpec.projectionFieldSchema f
    let schemaStr := AppFrame.SDK.Zod.renderRef fieldExpr (timestampTarget := timestampTarget)
    s!"  {formatKey f.name}: {schemaStr},"
  let fieldSchemasBody := String.intercalate "\n" fieldSchemaLines
  blocks := blocks.push s!"export const {e}FieldSchemas = \{\n{fieldSchemasBody}\n} as const satisfies FieldSchemas<{e}Fields>;"

  if hasRelations then
    let incSchemaLines := entity.relations.toList.map fun r =>
      let targetHasRels :=
        (allEntities.find? (·.entityName == r.targetEntity)).map (fun t => !t.relations.isEmpty) |>.getD false
      let incArg := if targetHasRels then s!", {r.targetEntity}IncludeSchemas" else ""
      let builder :=
        match r.cardinality with
        | .one =>
          s!"(subQuery: {r.targetEntity}ReferenceInclude) => buildProjectionSchema<{r.targetEntity}Projection>({r.targetEntity}FieldSchemas, subQuery{incArg})"
        | .optionalOne =>
          s!"(subQuery: {r.targetEntity}ReferenceInclude) => buildProjectionSchema<{r.targetEntity}Projection>({r.targetEntity}FieldSchemas, subQuery{incArg}).nullable()"
        | .many =>
          s!"(subQuery: {r.targetEntity}Query) => z.array(buildProjectionSchema<{r.targetEntity}Projection>({r.targetEntity}FieldSchemas, subQuery{incArg}))"
      s!"  {formatKey r.name}: {builder},"
    let incSchemasBody := String.intercalate "\n" incSchemaLines
    blocks := blocks.push s!"export const {e}IncludeSchemas = \{\n{incSchemasBody}\n};"

  return blocks.toList |> String.intercalate "\n\n"

private def collectAllQueryEntities (spec : ApiSpec) : Array QueryEntitySpec := Id.run do
  let mut entities : Array QueryEntitySpec := #[]
  for r in spec.routes do
    if let some qr := r.metadata.queryRoute then
      for e in qr.entities do
        if !(entities.any (·.entityName == e.entityName)) then
          entities := entities.push e
  return entities

private def emitQueryTypes (spec : ApiSpec) (opts : TsOptions) : TsTypesEmit := Id.run do
  let entities := collectAllQueryEntities spec
  if entities.isEmpty then
    return {}
  let sdkTypeImports : Array String := #["SelectedFields"]
  let blocks := entities.map (emitQueryEntityTypes opts.zod.timestampTarget)
  return { sdkTypeImports, blocks }

private def emitQuerySchemas (spec : ApiSpec) (opts : TsOptions) : TsSchemasEmit := Id.run do
  let entities := collectAllQueryEntities spec
  if entities.isEmpty then
    return {}
  let needsBuildProj := entities.any fun e => !e.relations.isEmpty
  let sdkValueImports : Array String :=
    if needsBuildProj then #["buildProjectionSchema"] else #[]
  let sdkTypeImports : Array String := #["FieldSchemas"]
  let typeImports := entities.map (fun e => s!"{e.entityName}Fields")
  let blocks := entities.map (emitQueryEntitySchemas opts.zod.timestampTarget entities)
  return { sdkValueImports, sdkTypeImports, typeImports, blocks }

private def emitQueryRoute? (_spec : ApiSpec) (opts : TsOptions) (opId : String)
    (r : RouteSpec) : Option TsRouteEmit := do
  let binding ← r.http?
  let qr ← r.metadata.queryRoute
  let root ← qr.findEntity? qr.rootEntity
  let e := root.entityName
  let hasRelations := !root.relations.isEmpty
  let mut localDecls : Array String := #[]
  let mut errSchemaRefs : Array String := #[]
  let mut errTypes : Array String := #[]
  let mut valueImports : Array String := #[s!"{e}FieldSchemas", s!"{e}QuerySchema"]
  if hasRelations then
    valueImports := valueImports.push s!"{e}IncludeSchemas"
  let mut typeImports : Array String := #[s!"{e}Query", s!"{e}Selected"]

  for i in [:r.metadata.errors.size] do
    if let some err := r.metadata.errors[i]? then
      valueImports := appendUnique valueImports (err.schema.collectDirectRefs.map fun n => s!"{n}Schema")
      typeImports := appendUnique typeImports err.schema.collectDirectRefs
      if let some name := rootNamed? err.schema then
        errSchemaRefs := errSchemaRefs.push s!"{name}Schema"
        errTypes := errTypes.push name
      else
        let localName := s!"{opId}Error{i}Schema"
        let rendered := AppFrame.SDK.Zod.renderRef err.schema (timestampTarget := opts.zod.timestampTarget)
        localDecls := localDecls.push s!"const {localName} = {rendered};"
        errSchemaRefs := errSchemaRefs.push localName
        errTypes := errTypes.push (AppFrame.SDK.renderTsType err.schema (timestampTarget := opts.zod.timestampTarget))

  let errType :=
    if errTypes.isEmpty then "never"
    else errTypes.toList |> String.intercalate " | "
  let errSchemas := errSchemaRefs.toList |> String.intercalate ", "
  let batchableStr := if r.metadata.batchable then "true" else "false"
  let transactionalStr := if r.metadata.transactional then "true" else "false"

  let (typeParams, queryParam, selectedType, projSchemaCall) :=
    if hasRelations then
      ( s!"<\n  const TSelect extends {e}Query[\"select\"] = undefined,\n  const TInclude extends {e}Query[\"include\"] = undefined,\n>",
        s!"query?: {e}Query & \{ select?: TSelect; include?: TInclude },\n  options?: OperationOptions",
        s!"{e}Selected<QueryShape<TSelect, TInclude>>[]",
        s!"z.array(buildProjectionSchema<{e}Selected<QueryShape<TSelect, TInclude>>>({e}FieldSchemas, query, {e}IncludeSchemas))" )
    else
      ( s!"<const TSelect extends {e}Query[\"select\"] = undefined>",
        s!"query?: {e}Query & \{ select?: TSelect },\n  options?: OperationOptions",
        s!"{e}Selected<QueryShape<TSelect>>[]",
        s!"z.array(buildProjectionSchema<{e}Selected<QueryShape<TSelect>>>({e}FieldSchemas, query))" )

  let bodyLines : Array String :=
    #[
      "    kind: \"request\",",
      s!"    operationId: {jsonStr opId},",
      s!"    method: {jsonStr binding.method.toUpper},",
      s!"    path: {jsonStr binding.path},",
      s!"    batchable: {batchableStr},",
      s!"    transactional: {transactionalStr},"
    ] ++
    (permissionDescriptorFields r |>.map (fun l => s!"    {l}")) ++
    #[
      s!"    query: encodeQueryJson(query, {e}QuerySchema),",
      s!"    responseSchema: {projSchemaCall},",
      s!"    errors: [{errSchemas}],",
      "    ...(options?.id !== undefined ? { id: options.id } : {}),"
    ]
  let returnType := s!"HttpOperation<{selectedType}, {errType}, {batchableStr}, {transactionalStr}>"
  let fieldsStr := bodyLines.toList |> String.intercalate "\n"
  let fnStr := s!"export function {opId}{typeParams}(\n  {queryParam},\n): {returnType} \{\n  return \{\n{fieldsStr}\n  };\n}"
  let code :=
    if localDecls.isEmpty then fnStr
    else
      let declsStr := localDecls.toList |> String.intercalate "\n"
      s!"{declsStr}\n{fnStr}"

  return {
    usesZod := true
    sdkImports := #["buildProjectionSchema", "encodeQueryJson", "type QueryShape"]
    schemaImports := valueImports
    typeImports
    code
  }

/-- TypeScript SDK emitter extension for `AppFrame.Repository.Queryable.HTTP.queryRoute` routes. -/
public def queryTsExtension : TsExtension := {
  name := "AppFrame.Repository.Queryable"
  emitTypes := emitQueryTypes
  emitSchemas := emitQuerySchemas
  emitRoute? := emitQueryRoute?
}

initialize
  AppFrame.SDK.registerTsExtension queryTsExtension

end AppFrame.Repository.Queryable.SDK
