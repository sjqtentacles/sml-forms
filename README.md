# sml-forms

[![CI](https://github.com/sjqtentacles/sml-forms/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-forms/actions/workflows/ci.yml)

Decode form / query / JSON inputs into typed values with a **validation
applicative that accumulates errors** - all bad fields are reported at once
rather than failing on the first. Pure and deterministic; builds and tests
identically under **MLton** and **Poly/ML**.

Vendors [`sml-uri`](https://github.com/sjqtentacles/sml-uri) (urlencoded
decoding) and [`sml-json`](https://github.com/sjqtentacles/sml-json) (JSON
sources).

## Idea

Everything reduces to a `source = string -> string option` lookup, so the same
field readers work over `application/x-www-form-urlencoded` bodies, query
strings, or flat JSON objects. Readers return:

```sml
datatype 'a validation = Valid of 'a | Invalid of error list
```

and `and2` ... `and8` combine independent readers, concatenating every
field error. Validators (`range`, `minLength`, `email`, ...) check a value
once it is read, and `andThen` is there for the step that depends on an
earlier one.

Input with repeated keys (`tag=a&tag=b`) or structure (`items[0][name]`,
nested JSON) goes through `Forms.Source` (also bound as `FormSource`), which
keeps every value, lists its keys, and addresses nested values by dotted
paths such as `items.0.name`.

## API sketch

```sml
type error = { field : string, message : string }
datatype 'a validation = Valid of 'a | Invalid of error list
type source = string -> string option

val fromPairs      : (string * string) list -> source
val fromUrlEncoded : string -> source
val fromJson       : Json.json -> source
val blankAsMissing : source -> source      (* "" and whitespace -> absent *)

val string   : source -> string -> string validation
val int      : source -> string -> int validation       (* strict *)
val bool     : source -> string -> bool validation
val optional : source -> string -> string option validation
val default  : string -> source -> string -> string validation

val map  : ('a -> 'b) -> 'a validation -> 'b validation
val and2 : 'a validation * 'b validation -> ('a * 'b) validation
val and3 : ...
val and4 : ...
```

Added since the first release (see
[`forms.sig`](lib/github.com/sjqtentacles/sml-forms/forms.sig) for the exact
rules of each):

```sml
(* combinators *)
val ap       : ('a -> 'b) validation -> 'a validation -> 'b validation
val andThen  : ('a -> 'b validation) -> 'a validation -> 'b validation  (* stops at the first failure *)
val sequence : 'a validation list -> 'a list validation
val traverse : ('a -> 'b validation) -> 'a list -> 'b list validation
val orElse   : 'a validation * 'a validation -> 'a validation
val mapError : (error -> error) -> 'a validation -> 'a validation
val fold     : ('a -> 'b) -> (error list -> 'b) -> 'a validation -> 'b
val toOption : 'a validation -> 'a option
val and5 : ...   val and6 : ...   val and7 : ...   val and8 : ...

(* text parsers: NONE on bad text, never an exception *)
val parseInt    : string -> int option          (* what `int` accepts *)
val parseIntInf : string -> IntInf.int option
val parseReal   : string -> real option         (* decimal; no nan/inf; same bits on both compilers *)
val parseBool   : string -> bool option
val parseDate   : string -> {year : int, month : int, day : int} option   (* YYYY-MM-DD *)

(* readers *)
val real     : source -> string -> real validation
val intInf   : source -> string -> IntInf.int validation
val char     : source -> string -> char validation
val date     : source -> string -> {year : int, month : int, day : int} validation
val checkbox : source -> string -> bool validation     (* absent = false; on/true/1, off/false/0 *)
val enum     : (string * 'a) list -> source -> string -> 'a validation
val trimmed  : source -> source                        (* strip surrounding whitespace *)
val opt         : (source -> string -> 'a validation) -> source -> string -> 'a option validation
val withDefault : 'a -> (source -> string -> 'a validation) -> source -> string -> 'a validation

(* validators: field name to report, then the validation to check *)
val ensure    : string -> string -> ('a -> bool) -> 'a validation -> 'a validation
val ensureAll : string -> (string * ('a -> bool)) list -> 'a validation -> 'a validation
val nonEmpty  : string -> string validation -> string validation
val minLength : int -> string -> string validation -> string validation   (* UTF-8 characters *)
val maxLength : int -> string -> string validation -> string validation
val maxBytes  : int -> string -> string validation -> string validation
val range     : int * int -> string -> int validation -> int validation   (* inclusive *)
val realRange : real * real -> string -> real validation -> real validation
val oneOf     : string list -> string -> string validation -> string validation
val email     : string -> string validation -> string validation          (* syntax only *)
val url       : string -> string validation -> string validation          (* any scheme, and a host *)
val urlWith   : string list -> string -> string validation -> string validation   (* only these schemes *)
val equalTo   : string -> ''a validation -> ''a validation -> ''a validation
val isEmail : string -> bool
val isUrl   : string -> bool
val isUrlWith : string list -> string -> bool

(* JSON bodies *)
val jsonObject      : string -> Json.json validation      (* syntax error or non-object -> Invalid *)
val fromJsonChecked : Json.json -> source validation
val fromJsonString  : string -> source validation
val nestedJson      : Json.json -> Source.t validation    (* Source.fromJsonNested, or an error *)
val checkScalars    : string list -> Json.json -> unit validation

(* repeated and nested input *)
structure Source : FORM_SOURCE        (* = structure FormSource *)
  type t
  val empty : t
  val fromPairs            : (string * string) list -> t
  val fromUrlEncoded       : string -> t
  val fromUrlEncodedNested : string -> t     (* a[b][c] -> a.b.c, tags[] -> tags *)
  val bracketKey           : string -> string
  val fromJson             : Json.json -> t  (* an array of scalars repeats its key *)
  val fromJsonNested       : Json.json -> t option  (* user.address.city, items.0.name *)
  val fromJsonNestedMax    : int -> Json.json -> t option  (* NONE: keys over this many bytes *)
  val maxKeyBytes          : int             (* the limit of fromJsonNested, 8 MiB *)
  val get : t -> string -> string option     val getAll : t -> string -> string list
  val has : t -> string -> bool              val keys   : t -> string list
  val toPairs : t -> (string * string) list  val size   : t -> int
  val toSource : t -> string -> string option
  val within  : string -> t -> t             (* the pairs under a prefix *)
  val indices : t -> string -> int list      (* i for which name.i or name.i.* exists *)

val strings       : Source.t -> string -> string list validation
val listOf        : (string -> 'a option) -> string -> Source.t -> string -> 'a list validation
val rejectUnknown : string list -> Source.t -> unit validation
val within        : string -> source -> source
val prefixErrors  : string -> 'a validation -> 'a validation
val nested        : string -> (source -> 'a validation) -> source -> 'a validation
val subforms      : Source.t -> string -> (source -> 'a validation) -> 'a list validation
val subformsWith  : Source.t -> string -> (Source.t -> 'a validation) -> 'a list validation

(* reporting *)
val errorToString : error -> string                               (* "field: message" *)
val errorsByField : error list -> (string * string list) list
val errorsToJson  : error list -> Json.json                       (* {"field": ["message", ...]} *)
val code          : error -> string option                        (* "required", "not_int", ... *)
val withMessages  : (string -> string option) -> 'a validation -> 'a validation
val toProblemJson : {typeUri : string, title : string, status : int} -> error list -> Json.json
```

## API example

```sml
type signup = { name : string, age : int, admin : bool }

fun decodeSignup src =
  Forms.map (fn (n, a, ad) => { name = n, age = a, admin = ad })
    (Forms.and3 (Forms.string src "name", Forms.int src "age", Forms.bool src "admin"))

(* one form decoder over urlencoded, query, or JSON *)
val Forms.Valid record = decodeSignup (Forms.fromUrlEncoded "name=grace&age=45&admin=true")

(* on bad input, every error is collected *)
val Forms.Invalid errs = decodeSignup (Forms.fromPairs [("age","NaN")])
(* errs covers name (required), age (not an integer), admin (required) *)
```

`string` only requires the field to be present, and a browser submits an
untouched text input as `name=`. To reject blanks (and have `optional` and
`default` treat them as absent), wrap the source:
`Forms.blankAsMissing (Forms.fromUrlEncoded body)`.

Checking what was read, with a confirmation field:

```sml
fun decodeAccount body =
  let
    val src = Forms.blankAsMissing (Forms.trimmed (Forms.fromUrlEncoded body))
    val password = Forms.minLength 8 "password" (Forms.string src "password")
  in
    Forms.and4 ( Forms.email "email" (Forms.string src "email")
               , Forms.range (13, 120) "age" (Forms.int src "age")
               , password
               , Forms.equalTo "confirm" password (Forms.string src "confirm") )
  end
```

A list of sub-forms, from either `items[0][sku]=nut&items[0][qty]=2&...` or
`{"items":[{"sku":"nut","qty":2}, ...]}`; an error in the second item is
reported as `items.1.qty`:

```sml
fun decodeItem src =
  Forms.and2 (Forms.string src "sku", Forms.range (1, 99) "qty" (Forms.int src "qty"))

fun decodeItems source = Forms.subforms source "items" decodeItem

val fromForm = decodeItems (FormSource.fromUrlEncodedNested body)
val fromJson = Forms.andThen decodeItems (Forms.andThen Forms.nestedJson (Forms.jsonObject text))
```

Errors for a client: `Forms.errorsToJson errs` gives
`{"items.1.qty":["must be between 1 and 99"]}`, `Forms.code` gives a stable
code per built-in message (`out_of_range`), `Forms.withMessages` swaps
messages by code for translation, and `Forms.toProblemJson` builds an
RFC 9457 problem-details object.

Things to know:

- All the plain sources take the first value of a repeated key; use
  `FormSource` to see the others.
- `int` (and `parseInt`) accept the signed 32-bit range on both compilers;
  `intInf` has no limit.
- `bool` accepts `true`/`false`/`1`/`0`/`on` in any letter case and fails on
  an absent field; `checkbox` also accepts `off` and reads absent as false.
- `fromJson` reads strings as they are, numbers as decimal text with `-` for
  the sign, booleans as `true`/`false`; `null`, arrays and objects read as
  absent (see `checkScalars`, `FormSource.fromJson`, `fromJsonNested`).
- `fromUrlEncoded` expects no leading `?`.
- Dotted paths are not escaped: a key that contains a `.` cannot be told
  from a path.
- Dotted keys repeat the names of all enclosing objects, so a small hostile
  JSON body could ask for gigabytes of them. `FormSource.fromJsonNested`
  gives `NONE`, and `nestedJson` the error "has too much nested data" (code
  `too_large`), when the keys would take more than 8 MiB.
  `fromJsonNestedMax` takes another limit. Limit the size of the body itself
  before parsing.
- `url` accepts every scheme: `javascript://h/%0aalert(1)` passes, and runs
  script when used as an `href`. For links use
  `Forms.urlWith ["http", "https"]`.
- `email` checks syntax only; `a@1.2` passes.
- `open Forms` shadows the top-level `real : int -> real` (and `map`) with
  the readers of this library; write `Real.fromInt`, or use `Forms.` names
  without opening it. `open FormSource` shadows `size`.
- Error field names can come from the input (`rejectUnknown`) and may not be
  valid UTF-8. To be sure of valid JSON, print `errorsToJson` and
  `toProblemJson` with `JsonPretty.toStringWith` and `asciiOnly = true`.

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
decodes the same `name`/`age`/`subscribed` record from key/value pairs, a
urlencoded query string, and a JSON object, showing accumulated field errors
and the `optional`/`default` readers; then a signup form with validators,
repeated keys, an order with line items read from bracketed keys and from
nested JSON, and the error reports (output is byte-identical under MLton
and Poly/ML):

```
Forms demo
pairs (valid)      : valid    name=Alice age=30 subscribed=true
pairs (missing+bad): invalid  age: must be an integer; subscribed: is required
urlencoded (valid) : valid    name=Carol age=25 subscribed=true
json (valid)       : valid    name=Dana age=41 subscribed=false
optional missing nickname -> NONE
default missing country   -> US

Signup form (validators)
good: valid    ada@example.org age=36 plan=free newsletter=true
bad : invalid
    email: must be an email address  [not_email]
    age: must be between 13 and 120  [out_of_range]
    plan: must be one of: free, pro  [not_one_of]
    confirm: does not match  [mismatch]

Repeated keys (FormSource)
keys: tag, page, debug
tags: sml, forms, json
unknown fields: debug: is not a known field

Order with line items (nested input)
urlencoded: valid    Erin orders 12 x nut-m4, 6 x bolt-m4
json      : invalid  items.1.sku: must not be empty; items.1.qty: must be between 1 and 99; items.2.sku: is required; items.2.qty: must be an integer

Error reports
{"items.1.sku":["must not be empty"],"items.1.qty":["must be between 1 and 99"],"items.2.sku":["is required"],"items.2.qty":["must be an integer"]}
{"type":"https://example.org/problems/invalid-order","title":"The order has errors","status":422,"errors":[{"field":"items.1.sku","detail":"must not be empty","code":"empty"},{"field":"items.1.qty","detail":"must be between 1 and 99","code":"out_of_range"},{"field":"items.2.sku","detail":"is required","code":"required"},{"field":"items.2.qty","detail":"must be an integer","code":"not_int"}]}
a body that is not JSON: is not valid JSON (line 1, column 14)
```

## Build

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
```

**481 deterministic checks**, green under both compilers.

JSON integer fields are carried by `sml-json` as arbitrary-precision
`IntInf.int`, so a large value (e.g. a millisecond timestamp past 2^31)
stringifies losslessly and identically under **MLton** (fixed-width default
`int`, 32-bit) and **Poly/ML** (fixed-width `int`, 63-bit) instead of
overflowing MLton's `int`.

## Installation

```
require {
  github.com/sjqtentacles/sml-forms
}
```

then `smlpkg sync`, or vendor under `lib/github.com/sjqtentacles/sml-forms/` and
reference `sml-forms.mlb`.

## Layout

```
lib/github.com/sjqtentacles/
  sml-forms/
    forms.{sig,sml}    validation applicative, readers, validators,
                       Forms.Source / FormSource
    sources.mlb sml-forms.mlb
  sml-uri/ sml-json/ sml-parsec/   vendored dependencies (committed)
test/                  Harness suite (481 checks)
```

## License

MIT. See [LICENSE](LICENSE).
