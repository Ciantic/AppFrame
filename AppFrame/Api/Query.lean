module

public import Lean.Data.Json
public import AppFrame.Validation.Core
public import AppFrame.Api.Core
public import AppFrame.Api.Helpers
public import AppFrame.Api.Error
public import AppFrame.Api.ErrorDeriving
public import AppFrame.Api.Json

namespace AppFrame.Api

private def hexVal? (c : Char) : Option UInt8 :=
  if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat).toUInt8
  else if 'a' ≤ c && c ≤ 'f' then some (c.toNat - 'a'.toNat + 10).toUInt8
  else if 'A' ≤ c && c ≤ 'F' then some (c.toNat - 'A'.toNat + 10).toUInt8
  else none

private def urlDecodeAux (acc : ByteArray) : List Char → ByteArray
  | [] => acc
  | '%' :: h1 :: h2 :: tail =>
    match hexVal? h1, hexVal? h2 with
    | some b1, some b2 => urlDecodeAux (acc.push (b1 * 16 + b2)) tail
    | _, _ => urlDecodeAux (acc ++ "%".toUTF8) (h1 :: h2 :: tail)
  | '+' :: tail => urlDecodeAux (acc.push ' '.toNat.toUInt8) tail
  | c :: tail => urlDecodeAux (acc ++ (String.singleton c).toUTF8) tail

private def urlDecode (s : String) : String :=
  let bytes := urlDecodeAux ByteArray.empty s.toList
  String.fromUTF8? bytes |>.getD s

/-- Parse a raw query string (`application/x-www-form-urlencoded`, with or without leading `?`)
into decoded key-value pairs. -/
public def parseQueryString (raw : String) : Array (String × String) :=
  let q := if raw.startsWith "?" then raw.drop 1 |>.toString else raw
  if q.isEmpty then
    #[]
  else
    q.splitOn "&" |>.foldl (init := #[]) fun acc part =>
      if part.isEmpty then
        acc
      else
        match part.splitOn "=" with
        | [] => acc
        | [k] => acc.push (urlDecode k, "")
        | k :: rest => acc.push (urlDecode k, rest |> "=".intercalate |> urlDecode)

/-- Typeclass for decoding query parameters (`Array (String × String)`) into `α`. -/
public class FromQuery (α : Type) where
  fromQuery : Array (String × String) → Except String α

public instance (priority := low) {α : Type} [Lean.FromJson α] : FromQuery α where
  fromQuery params :=
    let fields := params.toList.map fun (k, v) => (k, Lean.Json.str v)
    fields |> Lean.Json.mkObj |> Lean.fromJson?

/-- Typed API error returned when query parameters fail to decode. -/
@[api_error invalidQuery 400]
public inductive InvalidQueryError where
  | invalidQuery (message : String)
  deriving Repr, BEq, ApiError

/-- Construct a `400 Bad Request` JSON error response for invalid query parameters. -/
public def Response.badRequestQuery (message : String) : Response :=
  InvalidQueryError.invalidQuery message |> ApiError.toResponse

/-- Parse `req.query` into `α`, short-circuiting with `400` on failure. -/
public def withQueryInput {α : Type} [FromQuery α] (req : Request) (k : α → IO Response) : IO Response :=
  match (FromQuery.fromQuery req.query : Except String α) with
  | .error err => Response.badRequestQuery err |> pure
  | .ok val => k val

/-- Parse `req.query` into `α` and validate it with `Validatable`, short-circuiting with `400` or `422`. -/
public def withValidatedQueryInput {α : Type} [FromQuery α] [AppFrame.Validation.Validatable α]
    (req : Request) (k : α → IO Response) : IO Response :=
  match (FromQuery.fromQuery req.query : Except String α) with
  | .error err => Response.badRequestQuery err |> pure
  | .ok val =>
    match AppFrame.Validation.validate val with
    | .errors errs => Response.validationError errs |> pure
    | .ok valid => k valid

public instance (priority := low) {S I : Type} [FromQuery I] [AppFrame.Validation.Validatable I]
    [AppFrame.Schema.OptSchema I] :
    FromRequestQuery S I where
  withExtracted _ req k := withValidatedQueryInput req k
  querySchema? := AppFrame.Schema.OptSchema.schema? I
  errors := appendUniqueErrors (ApiError.errorSpecs InvalidQueryError) (ApiError.errorSpecs ValidationFailedError)

end AppFrame.Api
