module

public import AppFrame.Schema.Core

namespace AppFrame.Repository.Queryable

open AppFrame.Schema (SchemaExpr)

/-- Target-neutral descriptor of a single queryable column for SDK/schema generation. -/
public structure QueryFieldSpec where
  name : String
  scalarSchema : SchemaExpr
  elemSchema : Option SchemaExpr := none
  nullable : Bool := false
  orderable : Bool := false
  allowedOps : Array String := #[]
  deriving Repr, BEq, Inhabited

/-- Cardinality of an includable relation in a `QueryEntitySpec`. -/
public inductive QueryRelationCardinality where
  | one
  | optionalOne
  | many
  deriving Repr, BEq, Inhabited

/-- Target-neutral descriptor of an includable relation edge on a queryable entity. -/
public structure QueryRelationSpec where
  name : String
  targetEntity : String
  cardinality : QueryRelationCardinality
  deriving Repr, BEq, Inhabited

/-- Target-neutral descriptor of a single `Queryable` entity (columns and outgoing relations). -/
public structure QueryEntitySpec where
  entityName : String
  fields : Array QueryFieldSpec
  relations : Array QueryRelationSpec := #[]
  deriving Repr, BEq, Inhabited

/-- Target-neutral descriptor of a queryable HTTP route: its root entity and all entities
reachable via `include` relations in its `QueryGraph`. -/
public structure QueryRouteSpec where
  rootEntity : String
  entities : Array QueryEntitySpec
  deriving Repr, BEq, Inhabited

namespace QueryEntitySpec

/-- Return `true` if any column on `e` is orderable. -/
public def hasOrderableFields (e : QueryEntitySpec) : Bool :=
  e.fields.any (·.orderable)

/-- Return `true` if any column on `e` has at least one allowed filter operator. -/
public def hasFilterableFields (e : QueryEntitySpec) : Bool :=
  e.fields.any fun f => !f.allowedOps.isEmpty

/-- Return `true` if `e` has at least one includable outgoing relation. -/
public def hasRelations (e : QueryEntitySpec) : Bool :=
  !e.relations.isEmpty

/-- Wire schema for a selected column value inside a projection object. -/
public def projectionFieldSchema (f : QueryFieldSpec) : SchemaExpr :=
  if f.nullable then .nullable f.scalarSchema else f.scalarSchema

/-- Named enum schema `{Entity}Field` listing all selectable column names. -/
public def fieldSchemaExpr (e : QueryEntitySpec) : SchemaExpr :=
  .named s!"{e.entityName}Field" (.enum (e.fields.map (·.name)))

/-- Named object schema `{Entity}Filter` listing `and`, `or`, and all allowed column operators.
Returns `none` when no column on `e` allows filtering. -/
public def filterSchemaExpr (e : QueryEntitySpec) : Option SchemaExpr := Id.run do
  if !e.hasFilterableFields then
    return none
  let filterName := s!"{e.entityName}Filter"
  let mut fields : Array (String × SchemaExpr × Bool) := #[
    ("and", .array (.recursiveRef filterName), true),
    ("or", .array (.recursiveRef filterName), true)
  ]
  for f in e.fields do
    let hasEq := f.allowedOps.contains "eq"
    let hasIsNull := f.allowedOps.contains "isNull"
    if hasEq && hasIsNull then
      fields := fields.push (f.name, .nullable f.scalarSchema, true)
    else if hasEq then
      fields := fields.push (f.name, f.scalarSchema, true)
    else if hasIsNull then
      fields := fields.push (f.name, .null, true)
    for op in f.allowedOps do
      match op with
      | "eq" => pure ()
      | "isNull" =>
        fields := fields.push (s!"{f.name}__isNull", .boolean, true)
      | "any" | "notAny" =>
        fields := fields.push (s!"{f.name}__{op}", .array f.scalarSchema, true)
      | "between" =>
        fields := fields.push (s!"{f.name}__between", .tuple #[f.scalarSchema, f.scalarSchema], true)
      | "contains" =>
        let argSchema := f.elemSchema.getD f.scalarSchema
        fields := fields.push (s!"{f.name}__contains", argSchema, true)
      | "overlaps" | "containsAll" =>
        let argSchema := f.elemSchema.getD f.scalarSchema
        fields := fields.push (s!"{f.name}__{op}", .array argSchema, true)
      | other =>
        fields := fields.push (s!"{f.name}__{other}", f.scalarSchema, true)
  return some (.named filterName (.object fields none))

/-- Named enum schema `{Entity}OrderBy` listing `<field>`, `<field> asc`, and `<field> desc`
for every orderable column. Returns `none` when no column is orderable. -/
public def orderBySchemaExpr (e : QueryEntitySpec) : Option SchemaExpr := Id.run do
  if !e.hasOrderableFields then
    return none
  let mut vals : Array String := #[]
  for f in e.fields do
    if f.orderable then
      vals := vals.push f.name
      vals := vals.push s!"{f.name} asc"
      vals := vals.push s!"{f.name} desc"
  return some (.named s!"{e.entityName}OrderBy" (.enum vals))

/-- Named object schema `{Entity}Include` mapping each outgoing relation to its child query or
reference-include schema (using `.recursiveRef` so cyclic graphs remain canonical).
Returns `none` when `e` has no outgoing relations. -/
public def includeSchemaExpr (e : QueryEntitySpec) : Option SchemaExpr := Id.run do
  if !e.hasRelations then
    return none
  let mut fields : Array (String × SchemaExpr × Bool) := #[]
  for r in e.relations do
    let targetRef :=
      match r.cardinality with
      | .one | .optionalOne => .recursiveRef s!"{r.targetEntity}ReferenceInclude"
      | .many => .recursiveRef s!"{r.targetEntity}Query"
    fields := fields.push (r.name, .nullable targetRef, true)
  return some (.named s!"{e.entityName}Include" (.object fields none))

/-- Named object schema `{Entity}ReferenceInclude` for `.one`/`.optionalOne` includes (`select` and
optional nested `include`). -/
public def referenceIncludeSchemaExpr (e : QueryEntitySpec) : SchemaExpr := Id.run do
  let mut fields : Array (String × SchemaExpr × Bool) := #[
    ("select", .nullable (.array e.fieldSchemaExpr), true)
  ]
  if let some inc := e.includeSchemaExpr then
    fields := fields.push ("include", .nullable inc, true)
  return .named s!"{e.entityName}ReferenceInclude" (.object fields none)

/-- Named object schema `{Entity}Query` for root queries and `.many` child includes. -/
public def querySchemaExpr (e : QueryEntitySpec) : SchemaExpr := Id.run do
  let mut fields : Array (String × SchemaExpr × Bool) := #[
    ("select", .nullable (.array e.fieldSchemaExpr), true)
  ]
  if let some inc := e.includeSchemaExpr then
    fields := fields.push ("include", .nullable inc, true)
  if let some flt := e.filterSchemaExpr then
    fields := fields.push ("filters", .nullable flt, true)
  if let some ord := e.orderBySchemaExpr then
    fields := fields.push ("orderBy", .nullable (.array ord), true)
  fields := fields.push ("limit", .nullable (.min .int 0), true)
  fields := fields.push ("offset", .nullable (.min .int 0), true)
  return .named s!"{e.entityName}Query" (.object fields none)

/-- Named object schema `{Entity}Projection` with all columns and relations optional. -/
public def projectionSchemaExpr (e : QueryEntitySpec) : SchemaExpr := Id.run do
  let mut fields : Array (String × SchemaExpr × Bool) := #[]
  for f in e.fields do
    fields := fields.push (f.name, projectionFieldSchema f, true)
  for r in e.relations do
    let relSchema :=
      match r.cardinality with
      | .one => .recursiveRef s!"{r.targetEntity}Projection"
      | .optionalOne => .nullable (.recursiveRef s!"{r.targetEntity}Projection")
      | .many => .array (.recursiveRef s!"{r.targetEntity}Projection")
    fields := fields.push (r.name, relSchema, true)
  return .named s!"{e.entityName}Projection" (.object fields none)

end QueryEntitySpec

namespace QueryRouteSpec

/-- Return `true` if `entityName` is targeted by any `.one` or `.optionalOne` relation in `spec`. -/
public def isReferencedAsOne (spec : QueryRouteSpec) (entityName : String) : Bool :=
  spec.entities.any fun e =>
    e.relations.any fun r =>
      r.targetEntity == entityName && (r.cardinality == .one || r.cardinality == .optionalOne)

/-- Find the `QueryEntitySpec` for `entityName` in `spec`. -/
public def findEntity? (spec : QueryRouteSpec) (entityName : String) : Option QueryEntitySpec :=
  spec.entities.find? (·.entityName == entityName)

/-- Collect all named `SchemaExpr`s needed to register every entity in `spec` into a `SchemaRegistry`. -/
public def allSchemaExprs (spec : QueryRouteSpec) : Array SchemaExpr := Id.run do
  let mut out : Array SchemaExpr := #[]
  for e in spec.entities do
    out := out.push e.querySchemaExpr
    if spec.isReferencedAsOne e.entityName then
      out := out.push e.referenceIncludeSchemaExpr
    out := out.push e.projectionSchemaExpr
  return out

end QueryRouteSpec

end AppFrame.Repository.Queryable
