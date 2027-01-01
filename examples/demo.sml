(* demo.sml - error-accumulating field validation over three source kinds
   (key/value pairs, urlencoded, JSON). Deterministic: identical output on
   every run and both compilers. *)

structure Fm = Forms

datatype person = Person of { name : string, age : int, subscribed : bool }

fun errsToString errs =
  String.concatWith "; " (List.map (fn { field, message } => field ^ ": " ^ message) errs)

fun printPerson tag v =
  case v of
      Fm.Valid (Person { name, age, subscribed }) =>
        print (tag ^ ": valid    name=" ^ name ^ " age=" ^ Int.toString age
               ^ " subscribed=" ^ Bool.toString subscribed ^ "\n")
    | Fm.Invalid errs =>
        print (tag ^ ": invalid  " ^ errsToString errs ^ "\n")

fun readPerson src =
  Fm.map (fn (n, a, s) => Person { name = n, age = a, subscribed = s })
         (Fm.and3 (Fm.string src "name", Fm.int src "age", Fm.bool src "subscribed"))

val () = print "Forms demo\n"

(* -- valid input from key/value pairs -- *)
val src1 = Fm.fromPairs [("name", "Alice"), ("age", "30"), ("subscribed", "true")]
val () = printPerson "pairs (valid)      " (readPerson src1)

(* -- missing + malformed fields: errors accumulate, not fail-fast -- *)
val src2 = Fm.fromPairs [("name", "Bob"), ("age", "notanumber")]
val () = printPerson "pairs (missing+bad)" (readPerson src2)

(* -- urlencoded query-string source -- *)
val src3 = Fm.fromUrlEncoded "name=Carol&age=25&subscribed=on"
val () = printPerson "urlencoded (valid) " (readPerson src3)

(* -- flat JSON object source -- *)
val json = Json.JObj [ ("name", Json.JStr "Dana")
                      , ("age", Json.JInt (IntInf.fromInt 41))
                      , ("subscribed", Json.JBool false) ]
val src4 = Fm.fromJson json
val () = printPerson "json (valid)       " (readPerson src4)

(* -- optional / default readers never fail -- *)
val () = print ("optional missing nickname -> "
                ^ (case Fm.optional src2 "nickname" of
                       Fm.Valid NONE => "NONE"
                     | Fm.Valid (SOME s) => s
                     | Fm.Invalid _ => "?")
                ^ "\n")
val () = print ("default missing country   -> "
                ^ (case Fm.default "US" src2 "country" of
                       Fm.Valid c => c
                     | Fm.Invalid _ => "?")
                ^ "\n")

(* ---------------------------------------------------------------------
   Validators, repeated keys, nested input and error reports. *)

val () = print "\nSignup form (validators)\n"

type signup = { email : string, age : int, plan : string, newsletter : bool }

(* A browser sends untouched inputs as "name=", so trim and treat blanks as
   missing; then read each field and check it. *)
fun readSignup body =
  let
    val src = Fm.blankAsMissing (Fm.trimmed (Fm.fromUrlEncoded body))
    val password = Fm.minLength 8 "password" (Fm.string src "password")
  in
    Fm.map (fn (e, a, p, n, _, _) => { email = e, age = a, plan = p, newsletter = n } : signup)
      (Fm.and6 ( Fm.email "email" (Fm.string src "email")
               , Fm.range (13, 120) "age" (Fm.int src "age")
               , Fm.withDefault "free" (fn s => fn k => Fm.oneOf ["free", "pro"] k (Fm.string s k))
                                src "plan"
               , Fm.checkbox src "newsletter"
               , password
               , Fm.equalTo "confirm" password (Fm.string src "confirm") ))
  end

fun printSignup tag body =
  case readSignup body of
      Fm.Valid { email, age, plan, newsletter } =>
        print (tag ^ ": valid    " ^ email ^ " age=" ^ Int.toString age ^ " plan=" ^ plan
               ^ " newsletter=" ^ Bool.toString newsletter ^ "\n")
    | Fm.Invalid errs =>
        ( print (tag ^ ": invalid\n")
        ; List.app (fn e => print ("    " ^ Fm.errorToString e
                                   ^ "  [" ^ Option.getOpt (Fm.code e, "-") ^ "]\n")) errs )

val () = printSignup "good"
           "email=+ada%40example.org+&age=36&newsletter=on&password=correct-horse&confirm=correct-horse"
val () = printSignup "bad "
           "email=ada%40example&age=7&plan=gold&password=correct-horse&confirm=correct-house"

(* -- repeated keys and unknown fields need the richer Source -- *)
val () = print "\nRepeated keys (FormSource)\n"
val search = FormSource.fromUrlEncoded "tag=sml&tag=forms&page=2&tag=json&debug=1"
val () = print ("keys: " ^ String.concatWith ", " (FormSource.keys search) ^ "\n")
val () = print ("tags: " ^ String.concatWith ", " (FormSource.getAll search "tag") ^ "\n")
val () = print ("unknown fields: "
                ^ errsToString (Fm.errors (Fm.rejectUnknown ["tag", "page"] search)) ^ "\n")

(* -- nested input: the same decoder over bracketed keys and nested JSON -- *)
val () = print "\nOrder with line items (nested input)\n"

fun readItem src =
  Fm.and2 (Fm.nonEmpty "sku" (Fm.string src "sku"), Fm.range (1, 99) "qty" (Fm.int src "qty"))

fun readOrder source =
  Fm.and2 ( Fm.nested "customer" (fn src => Fm.string src "name") (FormSource.toSource source)
          , Fm.subforms source "items" readItem )

fun printOrder tag v =
  case v of
      Fm.Valid (name, items) =>
        print (tag ^ ": valid    " ^ name ^ " orders "
               ^ String.concatWith ", "
                   (List.map (fn (sku, qty) => Int.toString qty ^ " x " ^ sku) items) ^ "\n")
    | Fm.Invalid errs => print (tag ^ ": invalid  " ^ errsToString errs ^ "\n")

val () = printOrder "urlencoded"
           (readOrder (FormSource.fromUrlEncodedNested
              "customer[name]=Erin&items[0][sku]=nut-m4&items[0][qty]=12&items[1][sku]=bolt-m4&items[1][qty]=6"))

val orderJson =
  "{\"customer\":{\"name\":\"Femi\"},\"items\":[{\"sku\":\"washer\",\"qty\":40},{\"sku\":\"\",\"qty\":400},{\"qty\":\"two\"}]}"
val badOrder =
  Fm.andThen readOrder (Fm.andThen Fm.nestedJson (Fm.jsonObject orderJson))
val () = printOrder "json      " badOrder

(* -- the same errors as JSON for an API client -- *)
val () = print "\nError reports\n"
val () = print (JsonPretty.toString (Fm.errorsToJson (Fm.errors badOrder)) ^ "\n")
val () = print (JsonPretty.toString
                  (Fm.toProblemJson { typeUri = "https://example.org/problems/invalid-order"
                                    , title = "The order has errors", status = 422 }
                                    (Fm.errors badOrder)) ^ "\n")
val () = print ("a body that is not JSON: "
                ^ String.concatWith "; "
                    (List.map Fm.errorToString (Fm.errors (Fm.fromJsonString "{\"customer\": ")))
                ^ "\n")
