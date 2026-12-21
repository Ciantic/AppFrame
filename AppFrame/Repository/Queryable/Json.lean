module

public import Lean.Data.Json
public import AppFrame.Repository.Queryable.Core
public import AppFrame.Repository.Queryable.Graph

namespace AppFrame.Repository.Queryable

open AppFrame.Sql (SqlTypeKind SqlValue)

private def filterLeafToKV (field : String) (op : QueryOp) (val : FilterValue) : String × Lean.Json :=
  match op, val with
  | .eq, .scalar j _ => (field, j)
  | .isNull, .isNull true => (field, Lean.Json.null)
  | .isNull, .isNull false => (s!"{field}__isNull", Lean.Json.bool false)
  | .between, .range lo hi _ _ => (s!"{field}__between", Lean.Json.arr #[lo, hi])
  | _, .list js _ _ => (s!"{field}__{op.toWireName}", Lean.Json.arr js)
  | _, .scalar j _ => (s!"{field}__{op.toWireName}", j)
  | _, .range lo hi _ _ => (s!"{field}__{op.toWireName}", Lean.Json.arr #[lo, hi])
  | _, .isNull b => (s!"{field}__{op.toWireName}", Lean.Json.bool b)

mutual
  private partial def rawFilterToKV : RawFilter → String × Lean.Json
    | .leaf field op val => filterLeafToKV field op val
    | .and children => ("and", Lean.Json.arr (children.toArray.map rawFilterToObj))
    | .or children => ("or", Lean.Json.arr (children.toArray.map rawFilterToObj))

  private partial def rawFilterListToObj (fs : List RawFilter) : Lean.Json :=
    let kvs := fs.map rawFilterToKV
    let keys := kvs.map (·.1)
    let hasCollision := keys.length != keys.eraseDups.length
    if hasCollision then
      Lean.Json.mkObj [("and", Lean.Json.arr (fs.toArray.map rawFilterToObj))]
    else
      Lean.Json.mkObj kvs

  private partial def rawFilterToObj : RawFilter → Lean.Json
    | .and children => rawFilterListToObj children
    | other => rawFilterListToObj [other]
end

mutual
  /-- Serialize a `RawInclude` to wire-format `Lean.Json`. -/
  public partial def rawIncludeToJson : RawInclude → Lean.Json
    | .ref sel inc => Id.run do
      let mut kvs : List (String × Lean.Json) := []
      if let some s := sel then
        kvs := kvs ++ [("select", Lean.toJson s)]
      if !inc.isEmpty then
        let incKvs := inc.map fun (name, child) => (name, rawIncludeToJson child)
        kvs := kvs ++ [("include", Lean.Json.mkObj incKvs)]
      return Lean.Json.mkObj kvs
    | .many q => rawQueryToJson q

  /-- Serialize a `RawQuery` to wire-format `Lean.Json`. -/
  public partial def rawQueryToJson (q : RawQuery) : Lean.Json := Id.run do
    let mut kvs : List (String × Lean.Json) := []
    if let some sel := q.select then
      kvs := kvs ++ [("select", Lean.toJson sel)]
    if !q.includes.isEmpty then
      let incKvs := q.includes.map fun (name, inc) => (name, rawIncludeToJson inc)
      kvs := kvs ++ [("include", Lean.Json.mkObj incKvs)]
    if !q.filters.isEmpty then
      kvs := kvs ++ [("filters", rawFilterListToObj q.filters)]
    if !q.orderBy.isEmpty then
      let terms := q.orderBy.map fun t => s!"{t.field} {t.dir.toWire}"
      kvs := kvs ++ [("orderBy", Lean.toJson terms)]
    if let some lim := q.limit then
      kvs := kvs ++ [("limit", Lean.toJson lim)]
    if let some off := q.offset then
      kvs := kvs ++ [("offset", Lean.toJson off)]
    return Lean.Json.mkObj kvs
end

public def Query.toJson {M : Type} (q : Query M) : Lean.Json :=
  rawQueryToJson q.raw

public instance {M : Type} : Lean.ToJson (Query M) where
  toJson := Query.toJson

private def splitLastDoubleUnderscore (s : String) : Option (String × String) :=
  let parts := s.splitOn "__"
  if parts.length < 2 then
    none
  else
    let opPart := parts.getLast!
    let colPart := String.intercalate "__" parts.dropLast
    some (colPart, opPart)

private def findCol? (cols : List ColMeta) (name : String) : Option ColMeta :=
  cols.find? fun c => c.name == name

private def parseSelectJson (cols : List ColMeta) (j : Lean.Json) : Except String (Option (List String)) := do
  if j.isNull then
    return none
  let arr ← match j with
    | .arr xs => pure xs
    | _ => .error "`select` must be an array of column names"
  if arr.isEmpty then
    .error "`select` cannot be an empty array; omit `select` or pass `null` to select all columns"
  let mut out : List String := []
  for elem in arr do
    let name ← match elem with
      | .str s => pure s
      | _ => .error "`select` elements must be strings"
    if (findCol? cols name).isNone then
      .error s!"unknown column '{name}' in `select`"
    out := out ++ [name]
  return some out

private def parseOrderByJson (cols : List ColMeta) (j : Lean.Json) : Except String (List RawOrderTerm) := do
  if j.isNull then
    return []
  let arr ← match j with
    | .arr xs => pure xs
    | _ => .error "`orderBy` must be an array of strings"
  let mut out : List RawOrderTerm := []
  for elem in arr do
    let rawStr ← match elem with
      | .str s => pure s
      | _ => .error "`orderBy` elements must be strings"
    let tokens := rawStr.trimAscii.toString.splitOn " " |>.filter (fun t => !t.isEmpty)
    let (field, dir) ← match tokens with
      | [f] => pure (f, OrderDir.asc)
      | [f, d] =>
        let some dir := OrderDir.fromWire? d
          | .error s!"invalid sort direction '{d}' in `orderBy` (expected 'asc' or 'desc')"
        pure (f, dir)
      | _ => .error s!"invalid `orderBy` term '{rawStr}' (expected '<field>' or '<field> asc|desc')"
    let some col := findCol? cols field
      | .error s!"unknown column '{field}' in `orderBy`"
    if !col.orderable then
      .error s!"column '{field}' is not orderable"
    out := out ++ [{ field, dir }]
  return out

private def parseNatBound (fieldName : String) (j : Lean.Json) : Except String Nat := do
  match j with
  | .num n =>
    if n.exponent != 0 || n.mantissa < 0 then
      .error s!"`{fieldName}` must be a non-negative integer"
    else
      return n.mantissa.toNat
  | _ => .error s!"`{fieldName}` must be an integer"

private def elemSqlTypeOf : SqlTypeKind → Option SqlTypeKind
  | .array inner => some inner
  | _ => none

private def parseFilterLeaf (_cols : List ColMeta) (col : ColMeta) (op : QueryOp) (val : Lean.Json) :
    Except String RawFilter := do
  if !(col.allowedOps.contains op) then
    .error s!"operator '{op.toWireName}' is not allowed on column '{col.name}'"
  match op with
  | .isNull =>
    match val with
    | .bool b => return .leaf col.name .isNull (.isNull b)
    | _ => .error s!"operator 'isNull' on column '{col.name}' expects a boolean"
  | .any | .notAny =>
    let arr ← match val with
      | .arr xs => pure xs
      | _ => .error s!"operator '{op.toWireName}' on column '{col.name}' expects an array"
    if arr.isEmpty then
      .error s!"operator '{op.toWireName}' on column '{col.name}' requires a non-empty array"
    let mut sqlVals : Array SqlValue := #[]
    for item in arr do
      if item.isNull then
        .error s!"operator '{op.toWireName}' on column '{col.name}' does not allow null elements"
      let sv ← col.decodeJson item
      sqlVals := sqlVals.push sv
    return .leaf col.name op (.list arr sqlVals (some col.sqlType))
  | .overlaps | .containsAll =>
    let arr ← match val with
      | .arr xs => pure xs
      | _ => .error s!"operator '{op.toWireName}' on column '{col.name}' expects an array"
    if arr.isEmpty then
      .error s!"operator '{op.toWireName}' on column '{col.name}' requires a non-empty array"
    let some decElem := col.decodeJsonElem
      | .error s!"operator '{op.toWireName}' requires an array column ('{col.name}')"
    let mut sqlVals : Array SqlValue := #[]
    for item in arr do
      if item.isNull then
        .error s!"operator '{op.toWireName}' on column '{col.name}' does not allow null elements"
      let sv ← decElem item
      sqlVals := sqlVals.push sv
    return .leaf col.name op (.list arr sqlVals (elemSqlTypeOf col.sqlType))
  | .between =>
    let arr ← match val with
      | .arr xs => pure xs
      | _ => .error s!"operator 'between' on column '{col.name}' expects a 2-element array"
    if arr.size != 2 then
      .error s!"operator 'between' on column '{col.name}' expects exactly 2 elements"
    let loJson := arr[0]!
    let hiJson := arr[1]!
    if loJson.isNull || hiJson.isNull then
      .error s!"operator 'between' on column '{col.name}' does not allow null bounds"
    let loSql ← col.decodeJson loJson
    let hiSql ← col.decodeJson hiJson
    return .leaf col.name .between (.range loJson hiJson loSql hiSql)
  | .contains =>
    if val.isNull then
      .error s!"operator 'contains' on column '{col.name}' does not allow null"
    match col.sqlType, col.decodeJsonElem with
    | .array _, some decElem =>
      let sv ← decElem val
      return .leaf col.name .contains (.scalar val sv)
    | _, _ =>
      let sv ← col.decodeJson val
      return .leaf col.name .contains (.scalar val sv)
  | _ =>
    if val.isNull then
      .error s!"operator '{op.toWireName}' on column '{col.name}' does not allow null"
    let sv ← col.decodeJson val
    return .leaf col.name op (.scalar val sv)

private partial def parseFilterObjAux (cols : List ColMeta) (limits : QueryLimits)
    (depth : Nat) (nodeCount : Nat) (j : Lean.Json) : Except String (List RawFilter × Nat) := do
  if depth > limits.maxFilterDepth then
    .error s!"filter nesting exceeds maxFilterDepth ({limits.maxFilterDepth})"
  let obj ← match j with
    | .obj kvs => pure kvs
    | _ => .error "filter must be a JSON object"
  let mut out : List RawFilter := []
  let mut count := nodeCount
  for (key, val) in obj.toArray do
    count := count + 1
    if count > limits.maxFilterNodes then
      .error s!"filter exceeds maxFilterNodes ({limits.maxFilterNodes})"
    if let some col := findCol? cols key then
      let leaf ←
        if val.isNull then
          if !(col.allowedOps.contains .isNull) then
            .error s!"operator 'isNull' is not allowed on column '{col.name}'"
          pure (.leaf col.name .isNull (.isNull true))
        else
          parseFilterLeaf cols col .eq val
      out := out ++ [leaf]
    else if key == "and" || key == "or" then
      let arr ← match val with
        | .arr xs => pure xs
        | _ => .error s!"`{key}` filter must be an array of filter objects"
      if arr.isEmpty then
        .error s!"`{key}` filter array must not be empty"
      let mut children : List RawFilter := []
      for childJson in arr do
        let (parsed, nextCount) ← parseFilterObjAux cols limits (depth + 1) count childJson
        count := nextCount
        match parsed with
        | [] => .error s!"empty filter object inside `{key}`"
        | [single] => children := children ++ [single]
        | many => children := children ++ [.and many]
      let node := if key == "and" then RawFilter.and children else RawFilter.or children
      out := out ++ [node]
    else
      match splitLastDoubleUnderscore key with
      | some (colName, opName) =>
        let some col := findCol? cols colName
          | .error s!"unknown column '{colName}' in filter key '{key}'"
        let some op := QueryOp.fromWireName? opName
          | .error s!"unknown filter operator '{opName}' in key '{key}'"
        let leaf ← parseFilterLeaf cols col op val
        out := out ++ [leaf]
      | none =>
        .error s!"unknown filter field '{key}'"
  return (out, count)

mutual
  private partial def parseIncludeMap (sourceName : String) (graph : QueryGraph)
      (limits : QueryLimits) (includeDepth : Nat) (j : Lean.Json) :
      Except String (List (String × RawInclude)) := do
    if j.isNull then
      return []
    let obj ← match j with
      | .obj kvs => pure kvs
      | _ => .error "`include` must be a JSON object"
    if obj.isEmpty then
      return []
    if includeDepth >= limits.maxIncludeDepth then
      .error s!"include nesting exceeds maxIncludeDepth ({limits.maxIncludeDepth})"
    let mut out : List (String × RawInclude) := []
    for (relName, incJson) in obj.toArray do
      let some rel := graph.findRelation? sourceName relName
        | .error s!"unknown or non-includable relation '{relName}' on '{sourceName}'"
      let some dst := graph.findTable? rel.dstTable
        | .error s!"target table '{rel.dstTable}' for relation '{relName}' is not registered in QueryGraph"
      match rel.cardinality with
      | .one | .optionalOne =>
        let incObj ← match incJson with
          | .obj kvs => pure kvs
          | _ => .error s!"reference include '{relName}' must be a JSON object"
        let mut sel : Option (List String) := none
        let mut nested : List (String × RawInclude) := []
        for (k, v) in incObj.toArray do
          match k with
          | "select" => sel ← parseSelectJson dst.columns v
          | "include" => nested ← parseIncludeMap dst.source.name graph limits (includeDepth + 1) v
          | other => .error s!"unexpected key '{other}' in reference include '{relName}' (only 'select' and 'include' are allowed)"
        out := out ++ [(relName, .ref sel nested)]
      | .many =>
        let childQuery ← parseRawQueryAt dst.source.name dst.columns incJson graph limits (includeDepth + 1)
        out := out ++ [(relName, .many childQuery)]
    return out

  private partial def parseRawQueryAt (sourceName : String) (cols : List ColMeta)
      (j : Lean.Json) (graph : QueryGraph) (limits : QueryLimits) (includeDepth : Nat) :
      Except String RawQuery := do
    let obj ← match j with
      | .obj kvs => pure kvs
      | _ => .error "query payload must be a JSON object"
    let mut select : Option (List String) := none
    let mut includes : List (String × RawInclude) := []
    let mut filters : List RawFilter := []
    let mut orderBy : List RawOrderTerm := []
    let mut limit : Option Nat := none
    let mut offset : Option Nat := none
    for (k, v) in obj.toArray do
      match k with
      | "select" => select ← parseSelectJson cols v
      | "include" => includes ← parseIncludeMap sourceName graph limits includeDepth v
      | "filters" =>
        if !v.isNull then
          let (fs, _) ← parseFilterObjAux cols limits 0 0 v
          filters := fs
      | "orderBy" => orderBy ← parseOrderByJson cols v
      | "limit" =>
        if !v.isNull then
          let n ← parseNatBound "limit" v
          if n < 1 || n > limits.maxLimit then
            .error s!"`limit` must be between 1 and {limits.maxLimit} (got {n})"
          limit := some n
      | "offset" =>
        if !v.isNull then
          let n ← parseNatBound "offset" v
          offset := some n
      | other =>
        .error s!"unknown query key '{other}'"
    return .mk select includes filters orderBy limit offset
end

/-- Parse a wire-format `Lean.Json` into a validated `RawQuery`. -/
public def RawQuery.fromJson? (source : QuerySource) (cols : List ColMeta) (j : Lean.Json)
    (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) : Except String RawQuery :=
  parseRawQueryAt source.name cols j graph limits 0

/-- Parse a wire-format `Lean.Json` into a typed `Query M`. -/
public def Query.fromJson? {M : Type} [Queryable M] (j : Lean.Json)
    (graph : QueryGraph := QueryGraph.empty) (limits : QueryLimits := {}) : Except String (Query M) := do
  let raw ← RawQuery.fromJson? (Queryable.source M) (Queryable.columns M) j graph limits
  return { raw }

public instance {M : Type} [Queryable M] [HasQueryGraph M] : Lean.FromJson (Query M) where
  fromJson? j := Query.fromJson? j (HasQueryGraph.graph M)

private def base64CharValue? (c : Char) : Option UInt8 :=
  if 'A' ≤ c && c ≤ 'Z' then
    some (c.toNat - 'A'.toNat).toUInt8
  else if 'a' ≤ c && c ≤ 'z' then
    some (26 + (c.toNat - 'a'.toNat)).toUInt8
  else if '0' ≤ c && c ≤ '9' then
    some (52 + (c.toNat - '0'.toNat)).toUInt8
  else if c == '+' || c == '-' then
    some 62
  else if c == '/' || c == '_' then
    some 63
  else
    none

private def decodeBase64ToBytes (s : String) : Except String ByteArray := do
  let cleaned := s.replace "=" ""
  if cleaned.length % 4 == 1 then
    .error "invalid Base64 length"
  let mut sextets : Array UInt8 := #[]
  for c in cleaned.toList do
    let some v := base64CharValue? c
      | .error s!"invalid Base64 character '{c}'"
    sextets := sextets.push v
  let mut out := ByteArray.empty
  let mut i := 0
  while i < sextets.size do
    let rem := sextets.size - i
    let a := sextets[i]!
    let b := sextets[i + 1]!
    out := out.push ((a <<< 2) ||| (b >>> 4))
    if rem >= 3 then
      let c := sextets[i + 2]!
      out := out.push (((b &&& 0x0f) <<< 4) ||| (c >>> 2))
      if rem >= 4 then
        let d := sextets[i + 3]!
        out := out.push (((c &&& 0x03) <<< 6) ||| d)
    i := i + 4
  return out

/-- Decode a `?q=` HTTP query parameter (empty → `{}`, `{...}` → JSON, otherwise Base64Url/Base64 UTF-8 JSON). -/
public def decodeQueryWireParam (q : String) : Except String Lean.Json := do
  let trimmed := q.trimAscii.toString
  if trimmed.isEmpty then
    return Lean.Json.mkObj []
  if trimmed.startsWith "{" then
    Lean.Json.parse trimmed
  else
    let bytes ← decodeBase64ToBytes trimmed
    let some utf8 := String.fromUTF8? bytes
      | .error "Base64-decoded `?q=` payload is not valid UTF-8"
    Lean.Json.parse utf8

end AppFrame.Repository.Queryable
