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

and `and2`/`and3`/`and4` combine independent readers, concatenating every
field error.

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

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
decodes the same `name`/`age`/`subscribed` record from key/value pairs, a
urlencoded query string, and a JSON object, showing accumulated field errors
and the `optional`/`default` readers (output is byte-identical under MLton
and Poly/ML):

```
Forms demo
pairs (valid)      : valid    name=Alice age=30 subscribed=true
pairs (missing+bad): invalid  age: must be an integer; subscribed: is required
urlencoded (valid) : valid    name=Carol age=25 subscribed=true
json (valid)       : valid    name=Dana age=41 subscribed=false
optional missing nickname -> NONE
default missing country   -> US
```

## Build

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
```

**50 deterministic checks**, green under both compilers.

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
    forms.{sig,sml}    validation applicative + field readers
    sources.mlb sml-forms.mlb
  sml-uri/ sml-json/ sml-parsec/   vendored dependencies (committed)
test/                  Harness suite (50 checks)
```

## License

MIT. See [LICENSE](LICENSE).
