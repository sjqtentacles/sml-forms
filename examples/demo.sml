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
