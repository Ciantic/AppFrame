module

public import Lean.Data.Json
public import AppFrame.Query.Schema
public import AppFrame.SDK.TypeScript
public import AppFrame.SDK.Zod

namespace AppFrame.Query.SDK

open AppFrame.Query (QueryEntitySpec QueryRelationCardinality QueryRelationSpec QueryRouteSpec)
open AppFrame.Schema (SchemaExpr SchemaRegistry)
open AppFrame.SDK (ApiSpec RouteSpec TsExtension TsOptions TsRouteEmit TsTypesEmit)

/-- Key used to store query-route metadata in `RouteMeta.extensions`. -/
public def queryRouteExtensionKey : String := "queryRoute"

private structure QueryEntityExt where
  entityName : String
  fields : Array String
  relations : Array QueryRelationSpec
  deriving BEq

private structure QueryRouteExt where
  rootEntity : String
  entities : Array QueryEntityExt
  deriving BEq

private def cardinalityToStr : QueryRelationCardinality → String
  | .one => "one"
  | .optionalOne => "optionalOne"
  | .many => "many"

private def cardinalityFromStr? : String → Option QueryRelationCardinality
  | "one" => some .one
  | "optionalOne" => some .optionalOne
  | "many" => some .many
  | _ => none

/-- Encode a `QueryRouteSpec` into the compact JSON payload stored in `RouteMeta.extensions`. -/
public def encodeQueryRouteExt (spec : QueryRouteSpec) : Lean.Json :=
  let entitiesJson := spec.entities.map fun e =>
    let relsJson := e.relations.map fun r =>
      Lean.Json.mkObj [
        ("name", Lean.Json.str r.name),
        ("targetEntity", Lean.Json.str r.targetEntity),
        ("cardinality", Lean.Json.str (cardinalityToStr r.cardinality))
      ]
    Lean.Json.mkObj [
      ("entityName", Lean.Json.str e.entityName),
      ("fields", Lean.Json.arr (e.fields.map fun f => Lean.Json.str f.name)),
      ("relations", Lean.Json.arr relsJson)
    ]
  Lean.Json.mkObj [
    ("rootEntity", Lean.Json.str spec.rootEntity),
    ("entities", Lean.Json.arr entitiesJson)
  ]

private def decodeRelationExt? (j : Lean.Json) : Option QueryRelationSpec := do
  let name ← (j.getObjValAs? String "name").toOption
  let targetEntity ← (j.getObjValAs? String "targetEntity").toOption
  let cardStr ← (j.getObjValAs? String "cardinality").toOption
  let cardinality ← cardinalityFromStr? cardStr
  return { name, targetEntity, cardinality }

private def decodeEntityExt? (j : Lean.Json) : Option QueryEntityExt := do
  let entityName ← (j.getObjValAs? String "entityName").toOption
  let fieldsArr ← match j.getObjVal? "fields" with
    | .ok (.arr xs) => some xs
    | _ => none
  let fields ← fieldsArr.mapM fun f => (f.getStr?).toOption
  let relsArr ← match j.getObjVal? "relations" with
    | .ok (.arr xs) => some xs
    | _ => none
  let relations ← relsArr.mapM decodeRelationExt?
  return { entityName, fields, relations }

private def decodeQueryRouteExt? (j : Lean.Json) : Option QueryRouteExt := do
  let rootEntity ← (j.getObjValAs? String "rootEntity").toOption
  let entitiesArr ← match j.getObjVal? "entities" with
    | .ok (.arr xs) => some xs
    | _ => none
  let entities ← entitiesArr.mapM decodeEntityExt?
  return { rootEntity, entities }

private def routeQueryExt? (r : RouteSpec) : Option QueryRouteExt :=
  r.metadata.getExtension? queryRouteExtensionKey |>.bind decodeQueryRouteExt?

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

private def lookupProjectionFieldSchema (reg : SchemaRegistry) (entityName fieldName : String) :
    SchemaExpr :=
  match reg.find? s!"{entityName}Projection" with
  | some defn =>
    match defn.definition with
    | .object fields _ =>
      match fields.find? (fun (k, _, _) => k == fieldName) with
      | some (_, expr, _) => expr
      | none => .unknown
    | _ => .unknown
  | none => .unknown

private def emitQueryEntityHelpers (reg : SchemaRegistry) (timestampTarget : AppFrame.SDK.Zod.TimestampTarget)
    (allEntities : Array QueryEntityExt) (entity : QueryEntityExt) : String := Id.run do
  let e := entity.entityName
  let hasRelations := !entity.relations.isEmpty
  let mut blocks : Array String := #[]

  let fieldSchemaLines := entity.fields.toList.map fun fName =>
    let fieldExpr := lookupProjectionFieldSchema reg e fName
    let schemaStr := AppFrame.SDK.Zod.renderRef fieldExpr (timestampTarget := timestampTarget)
    s!"  {formatKey fName}: {schemaStr},"
  let fieldSchemasBody := String.intercalate "\n" fieldSchemaLines
  blocks := blocks.push s!"export const {e}FieldSchemas = \{\n{fieldSchemasBody}\n} as const satisfies Readonly<Record<{e}Field, z.core.SomeType>>;"
  blocks := blocks.push s!"export type {e}Fields = \{\n  [K in keyof typeof {e}FieldSchemas]: z.infer<(typeof {e}FieldSchemas)[K]>;\n};"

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

    blocks := blocks.push s!"export type {e}Selected<\n  TQuery extends \{\n    readonly select?: readonly {e}Field[] | null | undefined;\n    readonly include?: {e}Include | null | undefined;\n  } | undefined = undefined,\n> =\n  SelectedFields<\n    {e}Fields,\n    TQuery extends \{ readonly select: infer S extends readonly {e}Field[] | null | undefined }\n      ? S\n      : TQuery extends \{ readonly select?: infer S extends readonly {e}Field[] | null | undefined }\n        ? (S extends readonly (infer K)[] ? ({e}Field extends K ? S : undefined) : undefined)\n        : undefined\n  > & (TQuery extends \{ readonly include: infer I extends {e}Include }\n    ? {e}Included<I>\n    : TQuery extends \{ readonly include?: infer I extends {e}Include | null | undefined }\n      ? ({e}Include extends NonNullable<I> ? {e}Included<NonNullable<I>> : unknown)\n      : unknown);"
  else
    blocks := blocks.push s!"export type {e}Selected<\n  TQuery extends \{\n    readonly select?: readonly {e}Field[] | null | undefined;\n  } | undefined = undefined,\n> =\n  SelectedFields<\n    {e}Fields,\n    TQuery extends \{ readonly select: infer S extends readonly {e}Field[] | null | undefined }\n      ? S\n      : TQuery extends \{ readonly select?: infer S extends readonly {e}Field[] | null | undefined }\n        ? (S extends readonly (infer K)[] ? ({e}Field extends K ? S : undefined) : undefined)\n        : undefined\n  >;"

  return blocks.toList |> String.intercalate "\n\n"

private def collectAllQueryEntities (spec : ApiSpec) : Array QueryEntityExt := Id.run do
  let mut entities : Array QueryEntityExt := #[]
  for r in spec.routes do
    if let some qr := routeQueryExt? r then
      for e in qr.entities do
        if !(entities.any (·.entityName == e.entityName)) then
          entities := entities.push e
  return entities

private def emitQueryTypes (spec : ApiSpec) (opts : TsOptions) : TsTypesEmit := Id.run do
  let entities := collectAllQueryEntities spec
  if entities.isEmpty then
    return {}
  let needsBuildProj := entities.any fun e => !e.relations.isEmpty
  let sdkImports : Array String :=
    (if needsBuildProj then #["buildProjectionSchema"] else #[]) ++
    #["type SelectedFields"]
  let blocks := entities.map (emitQueryEntityHelpers spec.registry opts.zod.timestampTarget entities)
  return { sdkImports, blocks }

private def emitQueryRoute? (_spec : ApiSpec) (opts : TsOptions) (opId : String)
    (r : RouteSpec) : Option TsRouteEmit := do
  let qr ← routeQueryExt? r
  let root ← qr.entities.find? (·.entityName == qr.rootEntity)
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
      if let some name := rootNamed? err.schema then
        typeImports := appendUnique typeImports #[name]
        errSchemaRefs := errSchemaRefs.push s!"{name}Schema"
        errTypes := errTypes.push name
      else
        let localName := s!"{opId}Error{i}Schema"
        let rendered := AppFrame.SDK.Zod.renderRef err.schema (timestampTarget := opts.zod.timestampTarget)
        localDecls := localDecls.push s!"const {localName} = {rendered};"
        errSchemaRefs := errSchemaRefs.push localName
        errTypes := errTypes.push s!"z.infer<typeof {localName}>"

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

  let bodyLines : Array String := #[
    "    kind: \"request\",",
    s!"    operationId: {jsonStr opId},",
    s!"    method: {jsonStr r.method.toUpper},",
    s!"    path: {jsonStr r.path},",
    s!"    batchable: {batchableStr},",
    s!"    transactional: {transactionalStr},",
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
    typeValueImports := valueImports
    typeImports
    code
  }

/-- TypeScript SDK emitter extension for `AppFrame.Query.HTTP.queryRoute` routes. -/
public def queryTsExtension : TsExtension := {
  name := "AppFrame.Query"
  emitTypes := emitQueryTypes
  emitRoute? := emitQueryRoute?
}

initialize
  AppFrame.SDK.registerTsExtension queryTsExtension

end AppFrame.Query.SDK
