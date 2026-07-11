(* Tests for sml-forms. *)

structure FormsTests =
struct
  open Harness
  open Forms

  (* a sample target record *)
  type signup = { name : string, age : int, admin : bool }

  fun decodeSignup src =
    map (fn (n, a, ad) => { name = n, age = a, admin = ad })
        (and3 (string src "name", int src "age", bool src "admin"))

  fun run () =
    let
      val () = section "sources"
      val src = fromPairs [("name", "ada"), ("age", "36")]
      val () = checkBool "fromPairs hit" (true, src "name" = SOME "ada")
      val () = checkBool "fromPairs miss" (true, src "nope" = NONE)
      val srcU = fromUrlEncoded "a=1&b=hello+world&c=%2F"
      val () = checkBool "urlencoded decode space" (true, srcU "b" = SOME "hello world")
      val () = checkBool "urlencoded decode percent" (true, srcU "c" = SOME "/")

      val () = section "field readers"
      val () = checkBool "string ok" (true, string src "name" = Valid "ada")
      val () = checkBool "int ok" (true, int src "age" = Valid 36)
      val () = checkBool "int strict rejects trailing"
                 (true, not (isValid (int (fromPairs [("n","12ab")]) "n")))
      val () = checkBool "missing required is invalid"
                 (true, not (isValid (string src "missing")))
      val () = checkBool "optional always valid"
                 (true, optional src "missing" = Valid NONE)
      val () = checkBool "default fills"
                 (true, default "x" src "missing" = Valid "x")
      val () = checkBool "bool true" (true, bool (fromPairs [("b","true")]) "b" = Valid true)
      val () = checkBool "bool 1" (true, bool (fromPairs [("b","1")]) "b" = Valid true)
      val () = checkBool "bool invalid"
                 (true, not (isValid (bool (fromPairs [("b","maybe")]) "b")))

      val () = section "applicative success"
      val good = fromPairs [("name","grace"), ("age","45"), ("admin","true")]
      val r1 = decodeSignup good
      val () = checkBool "valid record"
                 (true, r1 = Valid { name = "grace", age = 45, admin = true })

      val () = section "error accumulation"
      (* all three fields wrong: missing name, bad age, bad admin *)
      val bad = fromPairs [("age","NaN"), ("admin","huh")]
      val r2 = decodeSignup bad
      val () = checkBool "invalid" (true, not (isValid r2))
      val () = checkInt "accumulates 3 errors" (3, List.length (errors r2))
      val fields = List.map #field (errors r2)
      val () = checkBool "name error present" (true, List.exists (fn f => f = "name") fields)
      val () = checkBool "age error present" (true, List.exists (fn f => f = "age") fields)
      val () = checkBool "admin error present" (true, List.exists (fn f => f = "admin") fields)

      val () = section "JSON source"
      val SOME jsonStr =
        (case Json.parseJson "{\"name\":\"neo\",\"age\":30,\"admin\":false}" of
             CharParsec.Ok j => SOME j
           | CharParsec.Err _ => NONE)
      val jsrc = fromJson jsonStr
      val () = checkBool "json string" (true, jsrc "name" = SOME "neo")
      val () = checkBool "json number coerced" (true, jsrc "age" = SOME "30")
      val () = checkBool "json bool coerced" (true, jsrc "admin" = SOME "false")
      val r3 = decodeSignup jsrc
      val () = checkBool "json decodes record"
                 (true, r3 = Valid { name = "neo", age = 30, admin = false })

      val () = section "and2 partial failure keeps the one error"
      val r4 = and2 (string good "name", int bad "age")
      val () = checkInt "one error" (1, List.length (errors r4))

      val () = section "JSON large integer"
      (* 1700000000000 (a ms timestamp) exceeds 2^31, so it would overflow
       * MLton's fixed-width default `int`. sml-json now carries JInt as
       * arbitrary-precision IntInf, and fromJson stringifies via
       * IntInf.toString, so a large integer field survives losslessly and
       * identically under MLton and Poly/ML. *)
      val SOME bigJson =
        (case Json.parseJson "{\"ts\":1700000000000}" of
             CharParsec.Ok j => SOME j
           | CharParsec.Err _ => NONE)
      val bigSrc = fromJson bigJson
      val () = checkBool "json large int stringified"
                 (true, bigSrc "ts" = SOME "1700000000000")

      val () = section "JSON real"
      (* Stringified via a deterministic fixed-decimal formatter, not
       * Real.toString (which MLton and Poly/ML render differently). *)
      val SOME realJson =
        (case Json.parseJson "{\"score\":3.5,\"tiny\":0.001}" of
             CharParsec.Ok j => SOME j
           | CharParsec.Err _ => NONE)
      val realSrc = fromJson realJson
      val () = checkBool "json real stringified"
                 (true, realSrc "score" = SOME "3.5")
      val () = checkBool "json small real stringified"
                 (true, realSrc "tiny" = SOME "0.001")
    in
      ()
    end
end
