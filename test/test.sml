(* Tests for sml-forms. *)

(* Tests for the existing surface that had none, and for everything added
   after the first release. All test data here was written for this file. *)

structure FormsMoreTests =
struct
  structure F = Forms
  structure S = FormSource
  structure J = Json

  val check = Harness.check
  val checkInt = Harness.checkInt
  val checkString = Harness.checkString
  val checkStringList = Harness.checkStringList
  val checkIntList = Harness.checkIntList
  val section = Harness.section

  (* errors as "field|message" *)
  fun shown es = List.map (fn { field, message } => field ^ "|" ^ message) es
  fun errs v = shown (F.errors v)
  fun inv pairs = F.Invalid (List.map (fn (f, m) => { field = f, message = m }) pairs)
  fun e (f, m) = { field = f, message = m } : F.error

  (* deterministic pseudo-random numbers, the same on both compilers *)
  val seed = ref (0w2463534242 : Word32.word)
  fun next () =
    ( seed := !seed * 0w1664525 + 0w1013904223
    ; Word32.toInt (Word32.>> (!seed, 0w16)) )
  fun rnd n = next () mod n

  (* true when the thunk returns without raising *)
  fun total thunk = (ignore (thunk ()); true) handle _ => false

  fun json text =
    case J.parseText text of
        J.Parsed j => j
      | J.ParseFailed _ => J.JNull

  (* `fromJsonNested` for documents within its limit *)
  fun nestedOf j = Option.getOpt (S.fromJsonNested j, S.fromPairs [("over", "limit")])

  fun upto n = List.tabulate (n, fn i => i)

  val big = 100000

  (* ------------------------------------------------------------------ *)
  (* the surface that existed before *)

  fun existingCombinators () =
    let
      val () = section "pure, fail, map, and4"
      val () = check "pure" (F.pure 7 = F.Valid 7)
      val () = check "fail" ((F.fail "f" "m" : int F.validation) = inv [("f", "m")])
      val () = check "map over Invalid keeps the errors"
                 (F.map (fn x => x + 1) (F.fail "f" "m") = inv [("f", "m")])
      val () = check "map over Valid" (F.map (fn x => x + 1) (F.pure 1) = F.Valid 2)
      val () = check "and4 all valid"
                 (F.and4 (F.pure 1, F.pure "b", F.pure true, F.pure #"d")
                  = F.Valid (1, "b", true, #"d"))
      val () = check "and4 keeps error order"
                 (F.and4 (F.fail "a" "1", F.pure 2, F.fail "c" "3", F.fail "d" "4")
                  = (inv [("a", "1"), ("c", "3"), ("d", "4")]
                     : (int * int * int * int) F.validation))
      val () = check "isValid" (F.isValid (F.pure 1) andalso not (F.isValid (F.fail "a" "b")))
      val () = checkStringList "errors of Valid" ([], errs (F.pure 1))
    in () end

  fun existingReaders () =
    let
      val () = section "bool spellings"
      fun b text = F.bool (F.fromPairs [("b", text)]) "b"
      val () = check "false" (b "false" = F.Valid false)
      val () = check "0" (b "0" = F.Valid false)
      val () = check "on" (b "on" = F.Valid true)
      val () = check "TRUE" (b "TRUE" = F.Valid true)
      val () = check "On" (b "On" = F.Valid true)
      val () = check "off is rejected" (b "off" = inv [("b", "must be a boolean")])
      val () = check "yes is rejected" (b "yes" = inv [("b", "must be a boolean")])
      val () = check "empty is rejected" (b "" = inv [("b", "must be a boolean")])
      val () = check "absent is required"
                 (F.bool (F.fromPairs []) "b" = inv [("b", "is required")])

      val () = section "int syntax and bounds"
      fun i text = F.int (F.fromPairs [("n", text)]) "n"
      val bad = inv [("n", "must be an integer")]
      val () = check "+5" (i "+5" = F.Valid 5)
      val () = check "-5" (i "-5" = F.Valid ~5)
      val () = check "007" (i "007" = F.Valid 7)
      val () = check "-0" (i "-0" = F.Valid 0)
      val () = check "empty" (i "" = bad)
      val () = check "lone minus" (i "-" = bad)
      val () = check "leading space" (i " 42" = bad)
      val () = check "trailing space" (i "42 " = bad)
      val () = check "SML minus" (i "~5" = bad)
      val () = check "double sign" (i "+-5" = bad)
      val () = check "decimal point" (i "4.0" = bad)
      val () = check "hex" (i "0x10" = bad)
      val () = check "2147483647" (i "2147483647" = F.Valid 2147483647)
      val () = check "2147483648" (i "2147483648" = bad)
      val () = check "-2147483648" (F.isValid (i "-2147483648"))
      val () = check "-2147483648 is one below -2147483647"
                 (F.map (fn x => x + 1) (i "-2147483648") = F.Valid ~2147483647)
      val () = check "-2147483649" (i "-2147483649" = bad)
      val () = check "40 digits" (i "1234567890123456789012345678901234567890" = bad)
      val () = check "absent" (F.int (F.fromPairs []) "n" = inv [("n", "is required")])
    in () end

  fun existingSources () =
    let
      val () = section "fromPairs and fromUrlEncoded edges"
      val dup = F.fromPairs [("k", "first"), ("k", "second")]
      val () = check "fromPairs: first value wins" (dup "k" = SOME "first")
      val () = check "urlencoded: empty string" (F.fromUrlEncoded "" "a" = NONE)
      val () = check "urlencoded: bare key is the empty value"
                 (F.fromUrlEncoded "flag&x=1" "flag" = SOME "")
      val skip = F.fromUrlEncoded "a=1&&b=2&"
      val () = check "urlencoded: empty fields skipped"
                 (skip "a" = SOME "1" andalso skip "b" = SOME "2" andalso skip "" = NONE)
      val () = check "urlencoded: repeated key, first wins"
                 (F.fromUrlEncoded "t=x&t=y" "t" = SOME "x")
      val () = check "urlencoded: bad escape kept literally"
                 (F.fromUrlEncoded "p=%zz" "p" = SOME "%zz")
      val () = check "urlencoded: value may contain ="
                 (F.fromUrlEncoded "eq=a=b" "eq" = SOME "a=b")
      val () = check "urlencoded: key is decoded"
                 (F.fromUrlEncoded "a%20b=1" "a b" = SOME "1")
      val () = check "urlencoded: a leading ? belongs to the key"
                 (F.fromUrlEncoded "?a=1" "a" = NONE
                  andalso F.fromUrlEncoded "?a=1" "?a" = SOME "1")

      val () = section "fromJson edges"
      val () = check "array document is an empty form"
                 (F.fromJson (json "[1,2]") "0" = NONE)
      val () = check "string document is an empty form"
                 (F.fromJson (J.JStr "x") "x" = NONE)
      val src = F.fromJson (json "{\"n\":null,\"a\":[1],\"o\":{\"k\":1},\"d\":1,\"d\":2,\"e\":3e1,\"t\":true}")
      val () = check "null is absent" (src "n" = NONE)
      val () = check "array member is absent" (src "a" = NONE)
      val () = check "object member is absent" (src "o" = NONE)
      val () = check "duplicate key: first wins" (src "d" = SOME "1")
      val () = check "3e1 is the text 30" (src "e" = SOME "30")
      val () = check "3e1 read by int" (F.int src "e" = F.Valid 30)
      val () = check "true read by bool" (F.bool src "t" = F.Valid true)
      val () = check "a first null hides a later value"
                 (F.fromJson (json "{\"k\":null,\"k\":5}") "k" = NONE)
    in () end

  (* a small random validation with its errors *)
  fun randomValidation tag =
    if rnd 3 = 0 then F.Valid (rnd 100)
    else F.Invalid (List.tabulate (1 + rnd 3, fn i => e (tag ^ Int.toString i, Int.toString (rnd 10))))

  fun existingLaws () =
    let
      val () = section "accumulation against a list-append oracle"
      val bad = F.fromPairs [("age", "NaN"), ("admin", "huh")]
      val three = F.and3 (F.string bad "name", F.int bad "age", F.bool bad "admin")
      val () = checkStringList "exact error list"
                 ( ["name|is required", "age|must be an integer", "admin|must be a boolean"]
                 , errs three )
      fun trial _ =
        let
          val a = randomValidation "a" and b = randomValidation "b"
          val c = randomValidation "c" and d = randomValidation "d"
          fun expect (vs, value) =
            case List.concat (List.map F.errors vs) of
                [] => F.Valid value
              | es => F.Invalid es
          fun v x = case x of F.Valid n => n | F.Invalid _ => 0
        in
          F.and2 (a, b) = expect ([a, b], (v a, v b))
          andalso F.and3 (a, b, c) = expect ([a, b, c], (v a, v b, v c))
          andalso F.and4 (a, b, c, d) = expect ([a, b, c, d], (v a, v b, v c, v d))
          andalso F.and5 (a, b, c, d, a) = expect ([a, b, c, d, a], (v a, v b, v c, v d, v a))
          andalso F.and6 (a, b, c, d, a, b)
                  = expect ([a, b, c, d, a, b], (v a, v b, v c, v d, v a, v b))
          andalso F.and7 (a, b, c, d, a, b, c)
                  = expect ([a, b, c, d, a, b, c], (v a, v b, v c, v d, v a, v b, v c))
          andalso F.and8 (a, b, c, d, a, b, c, d)
                  = expect ([a, b, c, d, a, b, c, d], (v a, v b, v c, v d, v a, v b, v c, v d))
          andalso F.ap (F.map (fn x => fn y => x - y) a) b = expect ([a, b], v a - v b)
          andalso F.sequence [a, b, c, d] = expect ([a, b, c, d], [v a, v b, v c, v d])
          (* left identity and composition *)
          andalso F.map (fn ((), x) => x) (F.and2 (F.pure (), a)) = a
          andalso F.map (fn ((x, y), z) => (x, (y, z))) (F.and2 (F.and2 (a, b), c))
                  = F.and2 (a, F.and2 (b, c))
        end
      val () = check "and2..and8, ap, sequence: 2000 random cases"
                 (List.all trial (upto 2000))
    in () end

  (* ------------------------------------------------------------------ *)
  (* combinators *)

  fun combinators () =
    let
      val () = section "ap, andThen, orElse, mapError, fold"
      val () = check "ap applies"
                 (F.ap (F.ap (F.pure (fn a => fn b => a ^ b)) (F.pure "x")) (F.pure "y")
                  = F.Valid "xy")
      val () = check "ap accumulates, function side first"
                 (F.ap (F.fail "f" "1" : (int -> int) F.validation) (F.fail "x" "2")
                  = inv [("f", "1"), ("x", "2")])
      val calls = ref 0
      fun step x = (calls := !calls + 1; if x > 0 then F.Valid (x * 2) else F.fail "x" "positive")
      val () = check "andThen runs on Valid" (F.andThen step (F.pure 4) = F.Valid 8)
      val () = check "andThen may fail" (F.andThen step (F.pure 0) = inv [("x", "positive")])
      val callsBefore = !calls
      val () = check "andThen skips the step on Invalid"
                 (F.andThen step (F.fail "a" "b") = inv [("a", "b")] andalso !calls = callsBefore)
      val () = check "orElse: first valid" (F.orElse (F.pure 1, F.pure 2) = F.Valid 1)
      val () = check "orElse: second valid" (F.orElse (F.fail "a" "b", F.pure 2) = F.Valid 2)
      val () = check "orElse: first valid, second not"
                 (F.orElse (F.pure 1, F.fail "a" "b") = F.Valid 1)
      val () = check "orElse: both fail"
                 (F.orElse (F.fail "a" "1", F.fail "b" "2")
                  = (inv [("a", "1"), ("b", "2")] : int F.validation))
      fun shout { field, message } = { field = field ^ "!", message = message }
      val () = check "mapError rewrites each error"
                 (F.mapError shout (F.Invalid [e ("a", "1"), e ("b", "2")])
                  = (inv [("a!", "1"), ("b!", "2")] : int F.validation))
      val () = check "mapError leaves Valid" (F.mapError shout (F.pure 3) = F.Valid 3)
      val () = checkInt "fold on Valid" (5, F.fold (fn x => x + 1) List.length (F.pure 4))
      val () = checkInt "fold on Invalid"
                 (2, F.fold (fn x => x + 1) List.length (F.Invalid [e ("a", "1"), e ("b", "2")]))
      val () = check "toOption" (F.toOption (F.pure 1) = SOME 1
                                 andalso F.toOption (F.fail "a" "b" : int F.validation) = NONE)

      val () = section "sequence and traverse"
      val () = check "sequence of nothing" (F.sequence [] = (F.Valid [] : int list F.validation))
      val () = check "sequence keeps order"
                 (F.sequence [F.pure 1, F.pure 2, F.pure 3] = F.Valid [1, 2, 3])
      val () = check "sequence collects every error in order"
                 (F.sequence [F.fail "a" "1", F.pure 2, F.Invalid [e ("c", "3"), e ("c", "4")]]
                  = inv [("a", "1"), ("c", "3"), ("c", "4")])
      fun even x = if x mod 2 = 0 then F.Valid (x div 2) else F.fail (Int.toString x) "odd"
      val () = check "traverse valid" (F.traverse even [2, 4, 6] = F.Valid [1, 2, 3])
      val () = check "traverse invalid"
                 (F.traverse even [1, 2, 3] = inv [("1", "odd"), ("3", "odd")])
      val order = ref []
      val _ = F.traverse (fn x => (order := x :: !order; F.pure x)) [1, 2, 3]
      val () = checkIntList "traverse applies left to right" ([3, 2, 1], !order)
      val many = upto big
      val () = check "traverse over 100000 valid items"
                 (case F.traverse even (List.map (fn x => x * 2) many) of
                      F.Valid xs => List.length xs = big andalso List.last xs = big - 1
                    | F.Invalid _ => false)
      val () = check "sequence over 100000 failures keeps order"
                 (case F.sequence (List.map (fn x => (F.fail (Int.toString x) "m" : int F.validation)) many) of
                      F.Invalid es =>
                        List.length es = big andalso #field (hd es) = "0"
                        andalso #field (List.last es) = Int.toString (big - 1)
                    | F.Valid _ => false)

      val () = section "Invalid with an empty error list"
      val empty : int F.validation = F.Invalid []
      val () = check "sequence stays Invalid, wherever it is"
                 (List.all (fn vs => F.sequence vs = F.Invalid [])
                           [ [F.pure 1, empty], [empty, F.pure 1], [empty]
                           , [F.pure 1, empty, F.pure 2] ])
      val () = check "and keeps the errors of the others"
                 (F.sequence [empty, F.fail "a" "1", empty] = inv [("a", "1")])
      val () = check "traverse"
                 (F.traverse (fn x => if x = 2 then empty else F.pure x) [1, 2, 3] = F.Invalid [])
      val two = S.fromPairs [("a.0.x", "1"), ("a.1.y", "2")]
      fun xOnly src = if Option.isSome (src "x") then F.pure 1 else empty
      val () = check "subforms and subformsWith"
                 (F.subforms two "a" xOnly = F.Invalid []
                  andalso F.subformsWith two "a" (xOnly o S.toSource) = F.Invalid [])
    in () end

  (* ------------------------------------------------------------------ *)
  (* parsers and readers *)

  fun realIs (text, expected) =
    case F.parseReal text of
        SOME r => Real.== (r, expected)
      | NONE => false

  fun noReal text = not (Option.isSome (F.parseReal text))

  fun parsers () =
    let
      val () = section "parseInt and parseIntInf"
      val () = check "parseInt" (F.parseInt "-12" = SOME ~12 andalso F.parseInt "1x" = NONE)
      val () = check "parseInt bound" (F.parseInt "2147483648" = NONE)
      val () = check "parseIntInf past 64 bits"
                 (F.parseIntInf "-123456789012345678901234567890"
                  = SOME (~ (123456789012345678901234567890 : IntInf.int)))
      val () = check "parseIntInf +" (F.parseIntInf "+007" = SOME 7)
      val () = check "parseIntInf rejects"
                 (List.all (fn s => F.parseIntInf s = NONE)
                           ["", "-", "+", "~1", "1.0", " 1", "1 ", "--1", "1e3", "0x1"])
      val () = check "parseInt agrees with parseIntInf inside 32 bits: 2000 cases"
                 (List.all
                    (fn _ =>
                       let
                         val n = (rnd 65536 - 32768) * 65536 + rnd 65536
                         val text = (if n < 0 then "-" else "") ^ Int.toString (Int.abs n)
                       in
                         F.parseInt text = SOME n
                         andalso F.parseIntInf text = SOME (IntInf.fromInt n)
                       end)
                    (upto 2000))

      val () = section "parseReal"
      val () = check "integer text" (realIs ("42", 42.0))
      val () = check "fraction" (realIs ("-1.5", ~1.5))
      val () = check "plus sign" (realIs ("+0.25", 0.25))
      val () = check "no digit before the point" (realIs (".5", 0.5))
      val () = check "negative, no digit before the point" (realIs ("-.5", ~0.5))
      val () = check "no digit after the point" (realIs ("5.", 5.0))
      val () = check "leading zeros" (realIs ("007.50", 7.5))
      val () = check "exponent" (realIs ("1e3", 1000.0))
      val () = check "capital exponent with sign" (realIs ("2.5E-1", 0.25))
      val () = check "exponent with plus and zeros" (realIs ("1e+003", 1000.0))
      val () = check "zero" (realIs ("0", 0.0) andalso realIs ("-0.0", 0.0)
                             andalso realIs ("000.000e5", 0.0) andalso realIs ("0e999999999999", 0.0))
      fun negative text = case F.parseReal text of SOME r => Real.signBit r | NONE => false
      val () = check "a zero keeps its sign"
                 (negative "-0" andalso negative "-0.0e7" andalso negative "-1e-400"
                  andalso negative "-1e-99999999999" andalso not (negative "0")
                  andalso not (negative "+0.0") andalso not (negative "1e-400"))
      val () = check "underflow is zero" (realIs ("1e-400", 0.0) andalso realIs ("1e-99999999999", 0.0))
      val () = check "digits and exponent that cancel"
                 (realIs ("0." ^ CharVector.tabulate (500, fn _ => #"0") ^ "25e501", 2.5)
                  andalso realIs ("25" ^ CharVector.tabulate (500, fn _ => #"0") ^ "e-501", 2.5))
      val () = check "smallest subnormal survives"
                 (case F.parseReal "5e-324" of SOME r => r > 0.0 | NONE => false)
      val () = check "largest double"
                 (case F.parseReal "1.7976931348623157e308" of
                      SOME r => Real.isFinite r andalso r > 1.0E308
                    | NONE => false)
      val () = check "too large is NONE"
                 (noReal "1e309" andalso noReal "-1e400")
      val () = check "rejects"
                 (List.all (fn s => not (Option.isSome (F.parseReal s)))
                           [ "", "-", "+", ".", "-.", "e5", ".e5", "1e", "1e+", "1e5.0"
                           , "nan", "NaN", "inf", "-inf", "Infinity", "~1.5", "1.5~"
                           , " 1", "1 ", "1,5", "1.2.3", "0x10", "1e~5", "1d5", "--1", "1f" ])
      val () = check "0.1 + 0.2 is not 0.3 but parses to the nearest double"
                 (realIs ("0.1", 0.1) andalso realIs ("0.3", 0.3)
                  andalso realIs ("0.30000000000000004", 0.1 + 0.2))
      (* the text fromJson writes for a real reads back as the same real *)
      fun roundTrip _ =
        let
          val r = Real.fromInt (rnd 65536 - 32768) / Real.fromInt (1 + rnd 999)
                  * Math.pow (10.0, Real.fromInt (rnd 41 - 20))
        in
          case F.real (F.fromJson (J.JObj [("x", J.JReal r)])) "x" of
              F.Valid r' => Real.== (r, r')
            | F.Invalid _ => false
        end
      val () = check "round trip through fromJson text: 2000 cases"
                 (List.all roundTrip (upto 2000))
      (* 1 + 2^-53 is exactly halfway between 1 and the next double, so it
         rounds to even, which is 1; any digit after it must tip it upward,
         however far out it is. *)
      val half = "1.00000000000000011102230246251565404236316680908203125"
      val next = 1.0 + Math.pow (2.0, ~52.0)
      val () = check "a tie rounds to even" (realIs (half, 1.0))
      val () = check "a digit 2000 places out breaks the tie"
                 (realIs (half ^ CharVector.tabulate (2000, fn _ => #"0") ^ "1", next))
      val () = check "zeros 2000 places out do not"
                 (realIs (half ^ CharVector.tabulate (2000, fn _ => #"0"), 1.0))
      (* long mantissas against the exact reader given every digit *)
      fun longTrial _ =
        let
          val len = 700 + rnd 400
          val ds = CharVector.tabulate (len, fn i => if i = 0 then #"3" else Char.chr (48 + rnd 10))
          val ex = Int.toString (rnd 300)
          val direct =
            case J.parseText (String.substring (ds, 0, 1) ^ "." ^ String.extract (ds, 1, NONE) ^ "e-" ^ ex) of
                J.Parsed (J.JReal r) => r
              | _ => ~1.0
        in
          realIs (ds ^ "e-" ^ Int.toString (len - 1 + valOf (Int.fromString ex)), direct)
        end
      val () = check "700 to 1100 digits agree with the exact reader: 40 cases"
                 (List.all longTrial (upto 40))
      (* The point midway between m and m + 1 units of 2^-1074 is
         (2m + 1) * 5^1075 / 10^1075, written here with all its digits: 753
         for m = 2, 768 (the most there can be) at the top of the
         subnormal range. Every digit matters. *)
      fun halved (0, x : real) = x
        | halved (n, x) = halved (n - 1, x / 2.0)
      val unit = halved (1074, 1.0)
      fun midpoint m = IntInf.toString ((2 * m + 1) * IntInf.pow (5, 1075))
      val top = IntInf.pow (2, 52) - 1
      val () = checkIntList "midpoints have 753 and 768 digits"
                 ([753, 768], List.map (String.size o midpoint) [2, top])
      val () = check "a midpoint of 753 digits: tie, and just above it"
                 (realIs (midpoint 3 ^ "e-1075", 4.0 * unit)
                  andalso realIs (midpoint 2 ^ "e-1075", 2.0 * unit)
                  andalso realIs (midpoint 2 ^ "1e-1076", 3.0 * unit))
      val () = check "a midpoint of 768 digits: tie, and just below it"
                 (realIs (midpoint top ^ "e-1075", halved (1022, 1.0))
                  andalso realIs (IntInf.toString ((2 * top + 1) * IntInf.pow (5, 1075) - 1) ^ "e-1075",
                                  halved (1022, 1.0) - unit))

      val () = section "parseBool and parseDate"
      val () = check "parseBool"
                 (List.map F.parseBool ["true", "False", "1", "0", "ON", "off", ""]
                  = [SOME true, SOME false, SOME true, SOME false, SOME true, NONE, NONE])
      val () = check "date" (F.parseDate "2031-07-04" = SOME { year = 2031, month = 7, day = 4 })
      val () = check "leap day" (Option.isSome (F.parseDate "2024-02-29"))
      val () = check "no leap day in 2023" (F.parseDate "2023-02-29" = NONE)
      val () = check "1900 is not a leap year" (F.parseDate "1900-02-29" = NONE)
      val () = check "2000 is a leap year" (Option.isSome (F.parseDate "2000-02-29"))
      val () = check "30-day months"
                 (List.all (fn m => F.parseDate ("2031-" ^ m ^ "-31") = NONE
                                    andalso Option.isSome (F.parseDate ("2031-" ^ m ^ "-30")))
                           ["04", "06", "09", "11"])
      val () = check "31-day months"
                 (List.all (fn m => Option.isSome (F.parseDate ("2031-" ^ m ^ "-31")))
                           ["01", "03", "05", "07", "08", "10", "12"])
      val () = check "31-day month" (Option.isSome (F.parseDate "2031-12-31")
                                     andalso F.parseDate "2031-12-32" = NONE)
      val () = check "month and day bounds"
                 (List.all (fn s => F.parseDate s = NONE)
                           ["2031-00-10", "2031-13-10", "2031-01-00"])
      val () = check "shape"
                 (List.all (fn s => F.parseDate s = NONE)
                           [ "", "2031-7-4", "31-07-04", "2031/07/04", "2031-07-04 "
                           , " 2031-07-04", "2031-07-04T00:00", "20310704", "2031-0a-04"
                           , "+031-07-04", "2031-07--4" ])

      val () = section "hostile text raises nothing"
      val digits = CharVector.tabulate (big, fn i => Char.chr (48 + (i * 7) mod 10))
      val nasty =
        [ "", "-", "\000", "\255\254", digits, "-" ^ digits, digits ^ "." ^ digits
        , "1e" ^ digits, "1e-" ^ digits, "0." ^ digits ^ "e" ^ digits
        , CharVector.tabulate (big, fn _ => #"-"), CharVector.tabulate (big, fn _ => #".")
        , "9999999999-99-99", "1e99999999999999999999", "-1e-99999999999999999999" ]
      val () = check "parseInt" (List.all (fn s => F.parseInt s = NONE) nasty)
      val () = check "parseInt: 100000 zeros then a digit"
                 (F.parseInt (CharVector.tabulate (big, fn _ => #"0") ^ "7") = SOME 7)
      (* IntInf conversion is quadratic on Poly/ML, so the long digit
         strings are left out here; see the 3000-digit check below *)
      val () = check "parseIntInf"
                 (List.all (fn s => String.size s > 50000 orelse total (fn () => F.parseIntInf s)) nasty)
      val () = check "parseReal" (List.all (fn s => total (fn () => F.parseReal s)) nasty)
      val () = check "parseBool" (List.all (fn s => total (fn () => F.parseBool s)) nasty)
      val () = check "parseDate" (List.all (fn s => total (fn () => F.parseDate s)) nasty)
      val () = check "100000 digits: too large for a double" (noReal digits)
      val () = check "100000 fraction digits parse"
                 (case F.parseReal ("0." ^ digits) of
                      SOME r => r > 0.07 andalso r < 0.08
                    | NONE => false)
      val () = check "100000 significant digits parse"
                 (case F.parseReal (digits ^ "e-100000") of
                      SOME r => r > 0.07 andalso r < 0.08
                    | NONE => false)
      val () = check "3000-digit integer parses"
                 (case F.parseIntInf ("-" ^ String.substring (digits, 0, 3000)) of
                      SOME n => n mod 10 = 7 andalso n < 0 andalso IntInf.toString (~ n) = String.substring (digits, 1, 2999)
                    | NONE => false)
    in () end

  datatype colour = Red | Green

  fun readers () =
    let
      val () = section "real, intInf, char, date readers"
      val src = F.fromPairs [ ("r", "2.5"), ("i", "99999999999999999999"), ("c", "x")
                            , ("d", "2031-07-04"), ("bad", "zz"), ("e", "") ]
      val () = check "real" (case F.real src "r" of F.Valid r => Real.== (r, 2.5) | _ => false)
      val () = checkStringList "real bad" (["bad|must be a number"], errs (F.real src "bad"))
      val () = checkStringList "real absent" (["no|is required"], errs (F.real src "no"))
      val () = checkStringList "real empty" (["e|must be a number"], errs (F.real src "e"))
      val () = check "intInf" (F.intInf src "i" = F.Valid (99999999999999999999 : IntInf.int))
      val () = check "int rejects what intInf takes" (F.int src "i" = inv [("i", "must be an integer")])
      val () = check "intInf bad" (F.intInf src "bad" = inv [("bad", "must be an integer")])
      val () = check "intInf absent" (F.intInf src "no" = inv [("no", "is required")])
      val () = check "char" (F.char src "c" = F.Valid #"x")
      val () = check "char of two" (F.char src "bad" = inv [("bad", "must be a single character")])
      val () = check "char of none" (F.char src "e" = inv [("e", "must be a single character")])
      val () = check "char absent" (F.char src "no" = inv [("no", "is required")])
      val () = check "date" (F.date src "d" = F.Valid { year = 2031, month = 7, day = 4 })
      val () = check "date bad" (F.date src "bad" = inv [("bad", "must be a date (YYYY-MM-DD)")])
      val () = check "date absent" (F.date src "no" = inv [("no", "is required")])

      val () = section "checkbox"
      fun cb text = F.checkbox (F.fromPairs [("c", text)]) "c"
      val () = check "absent is false" (F.checkbox (F.fromPairs []) "c" = F.Valid false)
      val () = check "on" (cb "on" = F.Valid true)
      val () = check "true, 1" (cb "True" = F.Valid true andalso cb "1" = F.Valid true)
      val () = check "off" (cb "off" = F.Valid false andalso cb "OFF" = F.Valid false)
      val () = check "false, 0" (cb "false" = F.Valid false andalso cb "0" = F.Valid false)
      val () = check "other text" (cb "maybe" = inv [("c", "must be a boolean")])
      val () = check "empty value" (cb "" = inv [("c", "must be a boolean")])

      val () = section "enum"
      val colours = [("red", Red), ("green", Green), ("rouge", Red)]
      fun col text = F.enum colours (F.fromPairs [("c", text)]) "c"
      val () = check "first spelling" (case col "red" of F.Valid Red => true | _ => false)
      val () = check "second value" (case col "green" of F.Valid Green => true | _ => false)
      val () = check "alias" (case col "rouge" of F.Valid Red => true | _ => false)
      val () = check "a spelling listed twice: the first wins"
                 (F.enum [("x", 1), ("y", 2), ("x", 3)] (F.fromPairs [("c", "x")]) "c" = F.Valid 1)
      val () = checkStringList "unknown spelling lists the choices"
                 (["c|must be one of: red, green, rouge"], errs (col "Red"))
      val () = checkStringList "absent"
                 (["c|is required"], errs (F.enum colours (F.fromPairs []) "c"))

      val () = section "trimmed, opt, withDefault"
      val padded = F.trimmed (F.fromPairs [("a", "  x y\t\n"), ("b", "   "), ("n", " 42 ")])
      val () = check "trimmed strips both ends only" (padded "a" = SOME "x y")
      val () = check "trimmed: all space becomes empty" (padded "b" = SOME "")
      val () = check "trimmed: absent stays absent" (padded "z" = NONE)
      val () = check "trimmed lets int read a padded number" (F.int padded "n" = F.Valid 42)
      val () = check "blankAsMissing over trimmed" (F.blankAsMissing padded "b" = NONE)
      val () = check "opt absent" (F.opt F.int padded "z" = F.Valid NONE)
      val () = check "opt present" (F.opt F.int padded "n" = F.Valid (SOME 42))
      val () = check "opt present but bad is an error"
                 (F.opt F.int padded "a" = inv [("a", "must be an integer")])
      val () = check "withDefault absent" (F.withDefault 7 F.int padded "z" = F.Valid 7)
      val () = check "withDefault present" (F.withDefault 7 F.int padded "n" = F.Valid 42)
      val () = check "withDefault present but bad is an error"
                 (F.withDefault 7 F.int padded "a" = inv [("a", "must be an integer")])
    in () end

  (* ------------------------------------------------------------------ *)
  (* validators *)

  fun validators () =
    let
      val () = section "ensure and ensureAll"
      val () = check "ensure passes" (F.ensure "n" "even" (fn x => x mod 2 = 0) (F.pure 4) = F.Valid 4)
      val () = check "ensure fails"
                 (F.ensure "n" "even" (fn x => x mod 2 = 0) (F.pure 3) = inv [("n", "even")])
      val ran = ref false
      val () = check "ensure leaves an Invalid alone and does not run the test"
                 (F.ensure "n" "even" (fn (_ : int) => (ran := true; false)) (F.fail "n" "first")
                  = inv [("n", "first")] andalso not (!ran))
      val tests = [("even", fn x => x mod 2 = 0), ("small", fn x => x < 10), ("positive", fn x => x > 0)]
      val () = check "ensureAll passes" (F.ensureAll "n" tests (F.pure 4) = F.Valid 4)
      val () = check "ensureAll reports every failure in order"
                 (F.ensureAll "n" tests (F.pure 11) = inv [("n", "even"), ("n", "small")])
      val () = check "ensureAll leaves an Invalid alone"
                 (F.ensureAll "n" tests (F.fail "q" "first") = inv [("q", "first")])

      val () = section "string validators"
      val () = check "nonEmpty ok" (F.nonEmpty "s" (F.pure "a") = F.Valid "a")
      val () = check "nonEmpty fails" (F.nonEmpty "s" (F.pure "") = inv [("s", "must not be empty")])
      val () = check "nonEmpty accepts a space" (F.nonEmpty "s" (F.pure " ") = F.Valid " ")
      val () = check "minLength at the bound" (F.minLength 3 "s" (F.pure "abc") = F.Valid "abc")
      val () = check "minLength below"
                 (F.minLength 3 "s" (F.pure "ab") = inv [("s", "must be at least 3 characters")])
      val () = check "minLength 1 is singular"
                 (F.minLength 1 "s" (F.pure "") = inv [("s", "must be at least 1 character")])
      val () = check "maxLength at the bound" (F.maxLength 3 "s" (F.pure "abc") = F.Valid "abc")
      val () = check "maxLength above"
                 (F.maxLength 3 "s" (F.pure "abcd") = inv [("s", "must be at most 3 characters")])
      (* "na\195\175ve": five characters in six bytes of UTF-8 *)
      val naive = "na\195\175ve"
      val () = check "lengths count UTF-8 characters, not bytes"
                 (F.maxLength 5 "s" (F.pure naive) = F.Valid naive
                  andalso F.minLength 6 "s" (F.pure naive)
                          = inv [("s", "must be at least 6 characters")])
      val () = check "maxBytes counts bytes"
                 (F.maxBytes 5 "s" (F.pure naive) = inv [("s", "must be at most 5 bytes")]
                  andalso F.maxBytes 6 "s" (F.pure naive) = F.Valid naive)
      val () = check "oneOf ok" (F.oneOf ["a", "b"] "s" (F.pure "b") = F.Valid "b")
      val () = check "oneOf fails"
                 (F.oneOf ["a", "b"] "s" (F.pure "c") = inv [("s", "must be one of: a, b")])
      val () = check "validators pass an Invalid through"
                 (List.all (fn f => f (F.fail "s" "first") = inv [("s", "first")])
                           [ F.nonEmpty "s", F.minLength 3 "s", F.maxLength 3 "s", F.maxBytes 1 "s"
                           , F.oneOf ["a"] "s", F.email "s", F.url "s" ])

      val () = section "number validators"
      val () = check "range inside and at both ends"
                 (List.all (fn x => F.range (~2, 5) "n" (F.pure x) = F.Valid x) [~2, 0, 5])
      val () = check "range below"
                 (F.range (~2, 5) "n" (F.pure ~3) = inv [("n", "must be between -2 and 5")])
      val () = check "range above"
                 (F.range (~2, 5) "n" (F.pure 6) = inv [("n", "must be between -2 and 5")])
      fun rr x = errs (F.realRange (~0.5, 2.0) "r" (F.pure x))
      val () = checkStringList "realRange inside" ([], rr 0.0 @ rr ~0.5 @ rr 2.0)
      val () = checkStringList "realRange below" (["r|must be between -0.5 and 2"], rr ~0.75)
      val () = checkStringList "realRange above" (["r|must be between -0.5 and 2"], rr 2.25)
      val () = checkStringList "realRange rejects NaN"
                 (["r|must be between -0.5 and 2"], rr (0.0 / 0.0))
      (* numbers on which Real.fmt of Poly/ML 5.9.2 goes wrong; the digits
         are those of the exact integer value of the double *)
      fun realOf text = Option.getOpt (F.parseReal text, 0.0)
      val () = checkStringList "realRange writes large bounds in full"
                 ( ["r|must be between -65499999999999999887125239634448876082930451606993615734766121271629555387331285940319132365282489415410028606069978531849738697598905981458756470423471602727030777407134916928610161056123600391634944 and 1212337271312288197207030881092964026869192827672560245051213280670605548008759453629536235188912128"]
                 , errs (F.realRange (realOf "-655e197", realOf "1.2123372713122882e99") "r"
                           (F.pure (realOf "1e300"))) )

      val () = section "text of JSON reals"
      fun texts text =
        let val j = json ("{\"x\":" ^ text ^ "}")
        in
          [ Option.getOpt (S.get (S.fromJson j) "x", "NONE")
          , Option.getOpt (S.get (nestedOf j) "x", "NONE")
          , case F.fromJsonChecked j of
                F.Valid src => Option.getOpt (src "x", "NONE")
              | F.Invalid _ => "Invalid" ]
        end
      fun same (text, expected) =
        checkStringList text ([expected, expected, expected], texts text)
      val () = same ("1.2123372713122882e+99", "1212337271312288197207030881092964026869192827672560245051213280670605548008759453629536235188912128")
      val () = same ("-655e197", "-65499999999999999887125239634448876082930451606993615734766121271629555387331285940319132365282489415410028606069978531849738697598905981458756470423471602727030777407134916928610161056123600391634944")
      val () = List.app same
                 [ ("3e1", "30"), ("-3.50", "-3.5"), ("1e-20", "1e-20"), ("-1.5e-7", "-0.00000015"), ("1.5e-14", "0.000000000000015"), ("1.5e-15", "1.5e-15")
                 , ("1e-15", "0.000000000000001"), ("1e-16", "1e-16")
                 , ("0.000001", "0.000001"), ("0.30000000000000004", "0.30000000000000004")
                 , ("-0.0", "0"), ("1e22", "10000000000000000000000")
                 , ("9007199254740993.0", "9007199254740992"), ("2251799813685249.5", "2251799813685249.5") ]
      fun ordinary _ =
        let
          val r = Real.fromInt (rnd 60000 - 30000) / Real.fromInt (1 + rnd 999)
                  * Math.pow (2.0, Real.fromInt (rnd 120 - 60))
          val j = J.JObj [("x", J.JReal r)]
        in
          S.get (S.fromJson j) "x" = F.fromJson j "x"
        end
      val () = check "the same text as Forms.fromJson for 3000 ordinary reals"
                 (List.all ordinary (upto 3000))
      fun short _ =
        let
          val j = json ("{\"x\":" ^ Int.toString (rnd 2000) ^ "." ^ Int.toString (rnd 1000)
                        ^ "e-" ^ Int.toString (rnd 24) ^ "}")
        in
          S.get (S.fromJson j) "x" = F.fromJson j "x"
        end
      val () = check "and for 3000 with few digits" (List.all short (upto 3000))

      val () = section "equalTo"
      val () = check "equal" (F.equalTo "again" (F.pure "pw") (F.pure "pw") = F.Valid "pw")
      val () = check "different"
                 (F.equalTo "again" (F.pure "pw") (F.pure "pW") = inv [("again", "does not match")])
      val () = check "other invalid: v unchanged, other's errors not repeated"
                 (F.equalTo "again" (F.fail "first" "is required") (F.pure "pw") = F.Valid "pw")
      val () = check "v invalid: unchanged"
                 (F.equalTo "again" (F.pure "pw") (F.fail "again" "is required")
                  = inv [("again", "is required")])
    in () end

  fun emailAndUrl () =
    let
      val () = section "email"
      val label63 = CharVector.tabulate (63, fn _ => #"a")
      val local64 = CharVector.tabulate (64, fn _ => #"b")
      (* 1 + 1 + four labels of 62 and three dots = 253 bytes of domain *)
      val label62 = CharVector.tabulate (62, fn _ => #"c")
      val domain251 = String.concatWith "." [label62, label62, label62, label62]
      val good =
        [ "ada@example.org", "a@b.co", "first.last@sub.example.org", "x+tag@example.org"
        , "o'neil@example.org", "a!#$%&'*+-/=?^_`{|}~z@example.org", "9@8.7"
        , "u@xn--bcher-kva.example", "u@a-b.example", local64 ^ "@example.org"
        , "u@" ^ label63 ^ ".org", "u@" ^ domain251 ]
      val bad =
        [ "", "@", "ada", "ada@", "@example.org", "ada@example", "ada@@example.org"
        , "a@b@example.org", ".ada@example.org", "ada.@example.org", "a..b@example.org"
        , "ada@.example.org", "ada@example.org.", "ada@exa..mple.org", "ada@-example.org"
        , "ada@example-.org", "ada@exam_ple.org", "ad a@example.org", "ada@exa mple.org"
        , "\"ada\"@example.org", "ada@[192.0.2.1]", "ada(comment)@example.org"
        , "ada@example.org\n", " ada@example.org", "ad\195\169@example.org"
        , "ada@b\195\188cher.example", "a,b@example.org", "a<b>@example.org"
        , local64 ^ "b@example.org", "u@" ^ label63 ^ "a.org", "u@" ^ domain251 ^ ".dd"
          (* 65 bytes of local part in two runs *)
        , String.substring (local64, 0, 32) ^ "." ^ String.substring (local64, 0, 32) ^ "@example.org" ]
      val () = check "a 64-byte local part in two runs is accepted"
                 (F.isEmail (String.substring (local64, 0, 32) ^ "." ^ String.substring (local64, 0, 31) ^ "@example.org"))
      val () = check "accepted" (List.all F.isEmail good)
      val () = check "rejected" (not (List.exists F.isEmail bad))
      val () = checkStringList "each rejected one on its own"
                 ([], List.filter F.isEmail bad)
      val () = check "email validator"
                 (F.email "e" (F.pure "ada@example.org") = F.Valid "ada@example.org"
                  andalso F.email "e" (F.pure "ada") = inv [("e", "must be an email address")])
      val long = CharVector.tabulate (big, fn i => if i = 50 then #"@" else #"a")
      val () = check "a 100000-byte address is rejected without an exception"
                 (total (fn () => F.isEmail long) andalso not (F.isEmail long))

      val () = section "url"
      val good =
        [ "https://example.org", "http://example.org/a/b?c=d#e", "ftp://files.example.org/x"
        , "https://user@example.org:8443/", "http://192.0.2.7/", "http://[2001:db8::1]/x"
        , "HTTPS://EXAMPLE.ORG/%41" ]
      val bad =
        [ "", "example.org", "/just/a/path", "//example.org/x", "mailto:ada@example.org"
        , "javascript:alert(1)", "http://", "http:///path", "https://exa mple.org"
        , "https://example.org/a b", "https://example.org/%zz", "1http://example.org"
        , "https://example.org/<x>", " https://example.org" ]
      val () = check "accepted" (List.all F.isUrl good)
      val () = checkStringList "rejected" ([], List.filter F.isUrl bad)
      val () = check "url validator"
                 (F.url "u" (F.pure "https://example.org") = F.Valid "https://example.org"
                  andalso F.url "u" (F.pure "nope") = inv [("u", "must be a URL")])
      val longUrl = "https://example.org/" ^ CharVector.tabulate (big, fn _ => #"p")
      val () = check "a 100000-byte URL is accepted" (F.isUrl longUrl)
      val script = "javascript://h/%0aalert(1)"
      val () = check "url accepts any scheme with a host, as documented" (F.isUrl script)
      val web = ["http", "HTTPS"]
      val () = check "urlWith accepts the listed schemes in any letter case"
                 (List.all (F.isUrlWith web) ["http://a.example/", "https://a.example", "HtTp://a.example"])
      val () = checkStringList "urlWith rejects other schemes and non-URLs"
                 ([], List.filter (F.isUrlWith web)
                        [ script, "JavaScript://h/%0aalert(1)", "ftp://a.example/", "https:", "http:a"
                        , "a.example", "", " https://a.example", "java\tscript://h/", "httpss://a.example" ])
      val () = check "no scheme listed: nothing passes" (not (F.isUrlWith [] "http://a.example/"))
      val () = check "urlWith validator"
                 (F.urlWith ["http", "https"] "u" (F.pure "https://a.example") = F.Valid "https://a.example"
                  andalso F.urlWith ["http", "https"] "u" (F.pure script)
                          = inv [("u", "must be a URL (http, https)")]
                  andalso F.urlWith ["http"] "u" (F.fail "u" "first") = inv [("u", "first")])
    in () end

  (* ------------------------------------------------------------------ *)
  (* JSON bodies *)

  fun jsonBodies () =
    let
      val () = section "jsonObject, fromJsonChecked, fromJsonString"
      val () = check "jsonObject of an object"
                 (case F.jsonObject " {\"a\":1} " of
                      F.Valid (J.JObj [("a", J.JInt n)]) => n = 1
                    | _ => false)
      val () = checkStringList "array body" (["|must be a JSON object"], errs (F.jsonObject "[1]"))
      val () = checkStringList "scalar body" (["|must be a JSON object"], errs (F.jsonObject "3"))
      val () = checkStringList "null body" (["|must be a JSON object"], errs (F.jsonObject "null"))
      val () = checkStringList "syntax error has its position"
                 (["|is not valid JSON (line 2, column 5)"], errs (F.jsonObject "{\n\"a\":}"))
      val () = checkStringList "empty body"
                 (["|is not valid JSON (line 1, column 1)"], errs (F.jsonObject ""))
      val () = check "trailing text is an error" (not (F.isValid (F.jsonObject "{} x")))
      val deep = String.concat (List.tabulate (600, fn _ => "{\"a\":"))
                 ^ "1" ^ String.concat (List.tabulate (600, fn _ => "}"))
      val () = check "nesting past the limit is an error, not a crash"
                 (total (fn () => F.jsonObject deep) andalso not (F.isValid (F.jsonObject deep)))
      val () = check "fromJsonChecked of an object reads like fromJson"
                 (case F.fromJsonChecked (json "{\"n\":-5,\"s\":\"x\"}") of
                      F.Valid src => F.int src "n" = F.Valid ~5 andalso src "s" = SOME "x"
                    | F.Invalid _ => false)
      val () = checkStringList "fromJsonChecked of an array"
                 (["|must be a JSON object"], errs (F.fromJsonChecked (json "[]")))
      val () = checkStringList "fromJsonChecked of null"
                 (["|must be a JSON object"], errs (F.fromJsonChecked J.JNull))
      val () = check "fromJsonString reads fields"
                 (case F.fromJsonString "{\"name\":\"ada\",\"age\":36}" of
                      F.Valid src => F.and2 (F.string src "name", F.int src "age") = F.Valid ("ada", 36)
                    | F.Invalid _ => false)
      val () = checkStringList "fromJsonString syntax error"
                 (["|is not valid JSON (line 1, column 9)"], errs (F.fromJsonString "{\"name\":"))
      val () = checkStringList "fromJsonString non-object"
                 (["|must be a JSON object"], errs (F.fromJsonString "\"x\""))

      val () = section "checkScalars"
      val body = json "{\"a\":[1],\"o\":{},\"n\":null,\"s\":1,\"d\":2,\"d\":[3]}"
      val () = check "scalars, null and absent are fine"
                 (F.checkScalars ["s", "n", "missing", "d"] body = F.Valid ())
      val () = check "arrays and objects are reported in the order asked"
                 (F.checkScalars ["o", "s", "a"] body
                  = inv [("o", "must be a scalar"), ("a", "must be a scalar")])
      val () = check "non-object is valid" (F.checkScalars ["a"] (json "[1]") = F.Valid ())
      val () = check "combined with readers"
                 (F.and2 (F.checkScalars ["a"] body, F.string (F.fromJson body) "a")
                  = inv [("a", "must be a scalar"), ("a", "is required")])
    in () end

  (* ------------------------------------------------------------------ *)
  (* Source *)

  fun sourceBasics () =
    let
      val () = section "Source: pairs"
      val t = S.fromPairs [("b", "1"), ("a", "2"), ("b", "3"), ("", "4"), ("a", "")]
      val () = check "get: first value" (S.get t "b" = SOME "1" andalso S.get t "a" = SOME "2")
      val () = check "get: absent" (S.get t "c" = NONE)
      val () = checkStringList "getAll keeps order" (["1", "3"], S.getAll t "b")
      val () = checkStringList "getAll of an empty value" (["2", ""], S.getAll t "a")
      val () = checkStringList "getAll absent" ([], S.getAll t "zz")
      val () = checkStringList "the empty key" (["4"], S.getAll t "")
      val () = check "has" (S.has t "a" andalso S.has t "" andalso not (S.has t "c"))
      val () = checkStringList "keys by first occurrence" (["b", "a", ""], S.keys t)
      val () = check "toPairs is the input"
                 (S.toPairs t = [("b", "1"), ("a", "2"), ("b", "3"), ("", "4"), ("a", "")])
      val () = checkInt "size" (5, S.size t)
      val () = check "toSource is get" (S.toSource t "b" = SOME "1" andalso S.toSource t "q" = NONE)
      val () = check "empty"
                 (S.size S.empty = 0 andalso S.keys S.empty = [] andalso S.get S.empty "" = NONE
                  andalso S.getAll S.empty "a" = [] andalso S.toPairs S.empty = [])

      val () = section "Source: urlencoded"
      val u = S.fromUrlEncoded "tag=a&x=1&tag=b+c&tag=%2F&flag"
      val () = checkStringList "repeated key" (["a", "b c", "/"], S.getAll u "tag")
      val () = checkStringList "keys" (["tag", "x", "flag"], S.keys u)
      val () = check "bare key" (S.get u "flag" = SOME "")
      val () = checkInt "empty string" (0, S.size (S.fromUrlEncoded ""))
      val () = check "brackets are left alone here"
                 (S.keys (S.fromUrlEncoded "a[b]=1") = ["a[b]"])

      val () = section "Source: flat JSON"
      val j = S.fromJson (json "{\"s\":\"x\",\"i\":-3,\"r\":0.5,\"b\":true,\"n\":null,\"tag\":[\"a\",2,null,[9],{\"k\":1},false],\"o\":{\"k\":1},\"i\":4,\"e\":[]}")
      val () = check "scalars"
                 (S.get j "s" = SOME "x" andalso S.get j "r" = SOME "0.5" andalso S.get j "b" = SOME "true")
      val () = checkStringList "array of scalars, non-scalars dropped"
                 (["a", "2", "false"], S.getAll j "tag")
      val () = check "null, object and empty array are absent"
                 (not (S.has j "n") andalso not (S.has j "o") andalso not (S.has j "e")
                  andalso not (S.has j "o.k") andalso not (S.has j "tag.3"))
      val () = checkStringList "same key twice: both, in order" (["-3", "4"], S.getAll j "i")
      val () = checkStringList "keys" (["s", "i", "r", "b", "tag"], S.keys j)
      val () = checkInt "a non-object is empty" (0, S.size (S.fromJson (json "[1,2]")))
      val () = check "a later member shows where Forms.fromJson stops at a null"
                 (S.get (S.fromJson (json "{\"k\":null,\"k\":5}")) "k" = SOME "5")
    in () end

  (* random pairs over a few keys, checked against a list oracle *)
  fun randomPairs n =
    List.tabulate (n, fn _ =>
      ( List.nth (["a", "b", "a.b", "a.0", "a.1.x", "a.10", "a!", "ab", "", "a.", "a.01.y", "a.1"], rnd 12)
      , Int.toString (rnd 50) ))

  fun sourceProperties () =
    let
      val () = section "Source against a list oracle"
      val probes = ["a", "b", "a.b", "a.0", "a.1.x", "a.10", "a!", "ab", "", "a.", "a.01.y", "a.1", "zz", "a.1.", "A"]
      fun firstKeys pairs =
        List.rev (List.foldl (fn ((k, _), acc) =>
                                if List.exists (fn x => x = k) acc then acc else k :: acc)
                             [] pairs)
      fun trial _ =
        let
          val pairs = randomPairs (rnd 30)
          val t = S.fromPairs pairs
          fun oracleAll k = List.map #2 (List.filter (fn (k', _) => k' = k) pairs)
        in
          S.toPairs t = pairs
          andalso S.size t = List.length pairs
          andalso S.keys t = firstKeys pairs
          andalso List.all (fn k =>
                    S.getAll t k = oracleAll k
                    andalso S.get t k = Query.get pairs k
                    andalso S.has t k = Query.member pairs k
                    andalso S.toSource t k = F.fromPairs pairs k) probes
        end
      val () = check "get, getAll, has, keys, toPairs: 2000 random sources"
                 (List.all trial (upto 2000))

      fun withinOracle prefix pairs =
        List.mapPartial
          (fn (k, v) =>
             if k = prefix then SOME ("", v)
             else if k = prefix ^ "." then NONE   (* no name leads to it *)
             else if String.isPrefix (prefix ^ ".") k
             then SOME (String.extract (k, String.size prefix + 1, NONE), v)
             else NONE)
          pairs
      fun withinTrial _ =
        let val pairs = randomPairs (rnd 30)
        in
          List.all (fn p => S.toPairs (S.within p (S.fromPairs pairs)) = withinOracle p pairs)
                   ["a", "a.1", "b", "", "a.", "zz"]
        end
      val () = check "within: 2000 random sources" (List.all withinTrial (upto 2000))

      fun indicesOracle pairs =
        List.filter
          (fn i => List.exists (fn (k, _) =>
                      k = "a." ^ Int.toString i
                      orelse String.isPrefix ("a." ^ Int.toString i ^ ".") k) pairs)
          (upto 12)
      fun indicesTrial _ =
        let val pairs = randomPairs (rnd 30)
        in S.indices (S.fromPairs pairs) "a" = indicesOracle pairs end
      val () = check "indices: 2000 random sources" (List.all indicesTrial (upto 2000))

      fun urlTrial _ =
        let
          val pairs = randomPairs (rnd 20)
          val body = Query.build pairs
          val t = S.fromUrlEncoded body
        in
          List.all (fn k => S.toSource t k = F.fromUrlEncoded body k) probes
          andalso S.toPairs t = Query.parse body
        end
      val () = check "fromUrlEncoded agrees with Forms.fromUrlEncoded: 2000 bodies"
                 (List.all urlTrial (upto 2000))
    in () end

  fun brackets () =
    let
      val () = section "bracketKey"
      fun bk (input, expected) = checkString input (expected, S.bracketKey input)
      val () = List.app bk
        [ ("plain", "plain"), ("a[b]", "a.b"), ("a[b][c]", "a.b.c")
        , ("items[0][name]", "items.0.name"), ("tags[]", "tags"), ("a[b][]", "a.b")
        , ("a.b[c]", "a.b.c"), ("a[b.c]", "a.b.c"), ("a[ b ]", "a. b ")
        , ("", ""), ("a.b", "a.b")
          (* malformed: unchanged *)
        , ("a[b", "a[b"), ("a[b]c", "a[b]c"), ("[a]", "[a]"), ("a[][b]", "a[][b]")
        , ("a]", "a]"), ("a[[b]]", "a[[b]]"), ("a[b]]", "a[b]]"), ("a]b[c]", "a]b[c]")
        , ("a[", "a["), ("[]", "[]"), ("a[b][", "a[b]["), ("a[b]x[c]", "a[b]x[c]")
        , ("a[][]", "a[][]"), ("a[[b]", "a[[b]"), ("a[b[c]", "a[b[c]") ]
      val long = "k" ^ String.concat (List.tabulate (big, fn _ => "[s]"))
      val () = check "100000 segments"
                 (String.size (S.bracketKey long) = 1 + 2 * big
                  andalso String.isPrefix "k.s.s.s" (S.bracketKey long))
      val unclosed = "k" ^ CharVector.tabulate (big, fn _ => #"[")
      val () = check "100000 open brackets: unchanged" (S.bracketKey unclosed = unclosed)

      val () = section "Source: nested urlencoded"
      val t = S.fromUrlEncodedNested
                "user[name]=ada&user[address][city]=Oslo&tags[]=a&tags[]=b&items[0][n]=1&items[1][n]=2&plain=p&odd[x=1&user%5Bage%5D=36"
      val () = check "nested keys"
                 (S.get t "user.name" = SOME "ada" andalso S.get t "user.address.city" = SOME "Oslo"
                  andalso S.get t "items.1.n" = SOME "2" andalso S.get t "plain" = SOME "p")
      val () = checkStringList "tags[] repeats" (["a", "b"], S.getAll t "tags")
      val () = check "a malformed key keeps its spelling" (S.get t "odd[x" = SOME "1")
      val () = check "percent-encoded brackets count" (S.get t "user.age" = SOME "36")
      val () = checkStringList "keys"
                 ( ["user.name", "user.address.city", "tags", "items.0.n", "items.1.n", "plain", "odd[x", "user.age"]
                 , S.keys t )
    in () end

  fun nestedJson () =
    let
      val () = section "Source: nested JSON"
      val t = nestedOf (json
        "{\"user\":{\"name\":\"ada\",\"address\":{\"city\":\"Oslo\",\"zip\":null}},\"items\":[{\"n\":1},{\"n\":2,\"tags\":[\"x\",\"y\"]}],\"tags\":[\"a\",\"b\"],\"grid\":[[1,2],[3]],\"mixed\":[\"s\",{\"k\":true},null,7],\"top\":-1.5,\"none\":{},\"nil\":[]}")
      val () = check "object paths"
                 (S.get t "user.name" = SOME "ada" andalso S.get t "user.address.city" = SOME "Oslo")
      val () = check "null is absent" (not (S.has t "user.address.zip"))
      val () = check "array of objects is indexed"
                 (S.get t "items.0.n" = SOME "1" andalso S.get t "items.1.n" = SOME "2")
      val () = checkStringList "scalar array repeats its key" (["a", "b"], S.getAll t "tags")
      val () = checkStringList "scalar array inside an indexed object" (["x", "y"], S.getAll t "items.1.tags")
      val () = check "array of arrays"
                 (S.getAll t "grid.0" = ["1", "2"] andalso S.getAll t "grid.1" = ["3"])
      val () = check "mixed array: scalars under the key, the object under its own index"
                 (S.getAll t "mixed" = ["s", "7"] andalso S.get t "mixed.1.k" = SOME "true")
      val () = check "top-level scalar" (S.get t "top" = SOME "-1.5")
      val () = check "empty containers give nothing"
                 (not (S.has t "none") andalso not (S.has t "nil"))
      val () = check "pairs come out in document order"
                 (S.toPairs t
                  = [ ("user.name", "ada"), ("user.address.city", "Oslo"), ("items.0.n", "1")
                    , ("items.1.n", "2"), ("items.1.tags", "x"), ("items.1.tags", "y")
                    , ("tags", "a"), ("tags", "b"), ("grid.0", "1"), ("grid.0", "2")
                    , ("grid.1", "3"), ("mixed", "s"), ("mixed.1.k", "true"), ("mixed", "7")
                    , ("top", "-1.5") ])
      val () = checkInt "a non-object is empty" (0, S.size (nestedOf (json "[{\"a\":1}]")))
      val () = check "flat and nested agree on a flat object"
                 (let val j = json "{\"a\":1,\"b\":[\"x\",\"y\"],\"c\":null,\"a\":2}"
                  in S.toPairs (S.fromJson j) = S.toPairs (nestedOf j) end)
      val () = checkIntList "indices" ([0, 1], S.indices t "items")
      val () = checkIntList "indices of a mixed array" ([1], S.indices t "mixed")
      val () = checkIntList "indices of a scalar array" ([], S.indices t "tags")

      (* 100000 levels of nesting, built directly *)
      fun nest (0, acc) = acc
        | nest (n, acc) = nest (n - 1, J.JObj [("d", acc)])
      val deep = nestedOf (nest (big, J.JStr "leaf"))
      val () = check "100000 levels deep"
                 (case S.toPairs deep of
                      [(k, "leaf")] => String.size k = 2 * big - 1
                    | _ => false)
      fun nestArr (0, acc) = acc
        | nestArr (n, acc) = nestArr (n - 1, J.JArr [acc])
      val deepArr = nestedOf (J.JObj [("a", nestArr (big, J.JInt 5))])
      val () = check "100000 nested arrays"
                 (case S.toPairs deepArr of
                      [(k, "5")] => String.isPrefix "a.0.0.0" k
                    | _ => false)
      val wide = nestedOf
                   (J.JObj [("rows", J.JArr (List.tabulate (big, fn i =>
                                 J.JObj [("id", J.JInt (IntInf.fromInt i))])))])
      val () = check "100000 array elements"
                 (S.size wide = big andalso S.get wide "rows.99999.id" = SOME "99999"
                  andalso List.length (S.indices wide "rows") = big)
    in () end

  fun sourceNarrowing () =
    let
      val () = section "Source.within and Source.indices"
      val t = S.fromPairs [ ("u.name", "ada"), ("x", "1"), ("u.tag", "a"), ("u", "self")
                          , ("u.tag", "b"), ("u.a.b", "deep"), ("ux", "no"), ("u!", "no") ]
      val u = S.within "u" t
      val () = check "pairs under the prefix, in order, the exact key as the empty key"
                 (S.toPairs u
                  = [("name", "ada"), ("tag", "a"), ("", "self"), ("tag", "b"), ("a.b", "deep")])
      val () = check "within twice" (S.toPairs (S.within "a" u) = [("b", "deep")])
      val dotted = S.fromPairs [("a.", "1"), ("a", "2"), ("a.b", "3"), ("c.", "4")]
      val () = check "a key that is only the prefix and a dot is left out, as with Forms.within"
                 (S.toPairs (S.within "a" dotted) = [("", "2"), ("b", "3")]
                  andalso List.all (fn p =>
                            List.all (fn k => S.get (S.within p dotted) k
                                              = F.within p (S.toSource dotted) k) ["", "b", "."])
                            ["a", "c"])
      val () = checkInt "within of an absent prefix" (0, S.size (S.within "nope" t))
      val i = S.fromPairs [ ("r.10.x", "a"), ("r.2", "b"), ("r.2.y", "c"), ("r.0.x", "d")
                          , ("r.01.x", "e"), ("r.-1.x", "f"), ("r.x.1", "g"), ("r.", "h")
                          , ("r.1234567890.x", "i"), ("r.999999999", "j"), ("r.3x.y", "k")
                          , ("r..1", "l"), ("r.+4", "m"), ("r.00", "n") ]
      val () = checkIntList "plain decimal indices only, increasing, no repeats"
                 ([0, 2, 10, 999999999], S.indices i "r")
      val () = checkIntList "no such name" ([], S.indices i "q")
      val () = checkIntList "a name that is only a prefix of keys" ([], S.indices i "")
    in () end

  fun sourceReaders () =
    let
      val () = section "strings, listOf, rejectUnknown"
      val t = S.fromUrlEncoded "n=1&n=20&n=-3&s=x&s=&w=1&w=two"
      val () = check "strings" (F.strings t "s" = F.Valid ["x", ""])
      val () = check "strings absent" (F.strings t "q" = F.Valid [])
      val () = check "listOf" (F.listOf F.parseInt "must be integers" t "n" = F.Valid [1, 20, ~3])
      val () = check "listOf absent" (F.listOf F.parseInt "must be integers" t "q" = F.Valid [])
      val () = check "listOf: one error whatever the number of bad values"
                 (F.listOf F.parseInt "must be integers" t "s" = inv [("s", "must be integers")])
      val () = check "listOf: a later bad value"
                 (F.listOf F.parseInt "must be integers" t "w" = inv [("w", "must be integers")])
      val () = check "listOf with ensure for a minimum count"
                 (F.ensure "q" "pick at least one" (not o List.null)
                    (F.listOf F.parseInt "must be integers" t "q")
                  = inv [("q", "pick at least one")])
      val () = check "rejectUnknown: all known"
                 (F.rejectUnknown ["n", "s", "w", "extra"] t = F.Valid ())
      val () = check "rejectUnknown: unknown keys once each, in key order"
                 (F.rejectUnknown ["s"] t
                  = inv [("n", "is not a known field"), ("w", "is not a known field")])
      val () = check "rejectUnknown on an empty source" (F.rejectUnknown [] S.empty = F.Valid ())
    in () end

  type item = { name : string, qty : int }

  fun decodeItem src =
    F.map (fn (n, q) => { name = n, qty = q } : item)
          (F.and2 (F.string src "name", F.range (1, 99) "qty" (F.int src "qty")))

  fun nesting () =
    let
      val () = section "within, prefixErrors, nested"
      val flat = F.fromPairs [("user.name", "ada"), ("user.age", "x"), ("user", "self"), ("name", "top")]
      val user = F.within "user" flat
      val () = check "within looks up under the prefix"
                 (user "name" = SOME "ada" andalso user "" = SOME "self" andalso user "zip" = NONE)
      val () = check "within twice"
                 (F.within "b" (F.within "a" (F.fromPairs [("a.b.c", "1")])) "c" = SOME "1")
      val () = check "prefixErrors"
                 (F.prefixErrors "p" (F.Invalid [e ("a", "1"), e ("", "2")])
                  = (inv [("p.a", "1"), ("p", "2")] : int F.validation))
      val () = check "prefixErrors leaves Valid" (F.prefixErrors "p" (F.pure 1) = F.Valid 1)
      fun decodeUser src = F.and2 (F.string src "name", F.int src "age")
      val () = check "nested reports full paths"
                 (F.nested "user" decodeUser flat = inv [("user.age", "must be an integer")])
      val () = check "nested inside nested"
                 (F.nested "a" (F.nested "b" (fn src => F.int src "c")) (F.fromPairs [("a.b.c", "z")])
                  = inv [("a.b.c", "must be an integer")])
      val () = check "nested valid"
                 (F.nested "user" (fn src => F.string src "name") flat = F.Valid "ada")

      val () = section "subforms"
      val order = S.fromUrlEncodedNested
                    "items[0][name]=nut&items[0][qty]=4&items[2][name]=bolt&items[2][qty]=0&items[5][qty]=x&note=hi"
      val () = checkStringList "errors carry the index path; gaps are skipped"
                 ( ["items.2.qty|must be between 1 and 99", "items.5.name|is required", "items.5.qty|must be an integer"]
                 , errs (F.subforms order "items" decodeItem) )
      val good = nestedOf (json "{\"items\":[{\"name\":\"nut\",\"qty\":4},{\"name\":\"bolt\",\"qty\":12}]}")
      val () = check "valid list, in index order"
                 (F.subforms good "items" decodeItem
                  = F.Valid [{ name = "nut", qty = 4 }, { name = "bolt", qty = 12 }])
      val () = check "no such group" (F.subforms good "nothing" decodeItem = F.Valid [])
      val () = check "numeric, not alphabetic, order"
                 (F.subforms (S.fromPairs [("r.10.v", "c"), ("r.9.v", "b"), ("r.1.v", "a")]) "r"
                             (fn src => F.string src "v")
                  = F.Valid ["a", "b", "c"])
      val () = check "subformsWith gives the narrowed Source"
                 (F.subformsWith (nestedOf (json "{\"g\":[{\"t\":[\"a\",\"b\"]},{\"t\":[]},{\"t\":[\"c\"]}]}"))
                                 "g" (fn sub => F.strings sub "t")
                  = F.Valid [["a", "b"], ["c"]])
      val () = check "subforms inside subforms"
                 (F.subformsWith
                    (nestedOf (json "{\"o\":[{\"i\":[{\"q\":1},{\"q\":\"x\"}]},{\"i\":[{\"q\":3}]}]}"))
                    "o" (fn sub => F.subforms sub "i" (fn src => F.int src "q"))
                  = inv [("o.0.i.1.q", "must be an integer")])

      (* 50000 groups of two fields: 100000 pairs *)
      val n = big div 2
      val pairs = List.concat (List.tabulate (n, fn i =>
                    [ ("items." ^ Int.toString i ^ ".name", "w" ^ Int.toString i)
                    , ("items." ^ Int.toString i ^ ".qty", Int.toString (1 + i mod 99)) ]))
      val many = S.fromPairs pairs
      val () = check "50000 subforms out of 100000 pairs"
                 (case F.subforms many "items" decodeItem of
                      F.Valid items =>
                        List.length items = n
                        andalso #name (List.last items) = "w" ^ Int.toString (n - 1)
                        andalso #qty (List.nth (items, 98)) = 99
                    | F.Invalid _ => false)
    in () end

  fun largeSources () =
    let
      val () = section "Source at 100000 pairs"
      val pairs = List.tabulate (big, fn i => ("k" ^ Int.toString (i mod 1000), Int.toString i))
      val t = S.fromPairs pairs
      val () = checkInt "size" (big, S.size t)
      val () = checkInt "distinct keys" (1000, List.length (S.keys t))
      val () = check "key order" (hd (S.keys t) = "k0" andalso List.last (S.keys t) = "k999")
      val () = check "getAll of one key"
                 (let val vs = S.getAll t "k7"
                  in List.length vs = 100 andalso hd vs = "7" andalso List.last vs = "99007" end)
      val () = check "100000 lookups"
                 (List.all (fn i => S.get t ("k" ^ Int.toString (i mod 1000)) = SOME (Int.toString (i mod 1000)))
                           (upto big))
      val () = check "toPairs" (S.toPairs t = pairs)
      val one = S.fromPairs (List.tabulate (big, fn i => ("same", Int.toString i)))
      val () = check "one key with 100000 values"
                 (List.length (S.getAll one "same") = big andalso S.keys one = ["same"]
                  andalso S.get one "same" = SOME "0")
      val body = String.concatWith "&" (List.tabulate (big, fn i => "f[" ^ Int.toString i ^ "]=v"))
      val u = S.fromUrlEncodedNested body
      val () = check "100000 urlencoded bracket pairs"
                 (S.size u = big andalso S.get u "f.99999" = SOME "v"
                  andalso List.length (S.indices u "f") = big)
      val () = check "rejectUnknown with 100000 keys and 100000 known names"
                 (F.rejectUnknown (List.tabulate (big, fn i => "f." ^ Int.toString i)) u = F.Valid ()
                  andalso List.length (errs (F.rejectUnknown [] u)) = big)
      val () = check "listOf over 100000 values"
                 (case F.listOf F.parseInt "m" one "same" of
                      F.Valid xs => List.length xs = big
                    | F.Invalid _ => false)
      val arr = S.fromJson (J.JObj [("v", J.JArr (List.tabulate (big, fn i => J.JInt (IntInf.fromInt i))))])
      val () = check "a JSON array of 100000 scalars"
                 (S.size arr = big andalso List.last (S.getAll arr "v") = "99999")
      val () = check "checkScalars with 100000 members"
                 (F.checkScalars ["m5", "m99999"]
                    (J.JObj (List.tabulate (big, fn i =>
                               ("m" ^ Int.toString i, if i = 99999 then J.JArr [] else J.JNull))))
                  = inv [("m99999", "must be a scalar")])
    in () end

  (* Request bodies of a few hundred KB made to be slow: long keys over big
     arrays, many equal keys, deep nesting. Each case takes a fraction of a
     second; comparing or copying the long key once per value takes minutes
     and gigabytes, so the time limit only has to be generous. *)
  fun hostileBodies () =
    let
      val () = section "hostile bodies"
      fun quick name thunk =
        let
          val timer = Timer.startCPUTimer ()
          val ok = thunk ()
          val { usr, sys } = Timer.checkCPUTimer timer
        in
          check (name ^ ": right") ok;
          check (name ^ ": in time") (Time.< (Time.+ (usr, sys), Time.fromSeconds 8))
        end
      fun rep (n, text) = String.concat (List.tabulate (n, fn _ => text))
      fun items (n, f) = String.concatWith "," (List.tabulate (n, f))
      val n = 75000
      val long = CharVector.tabulate (150000, fn _ => #"k")
      val ones = "[" ^ items (n, fn _ => "1") ^ "]"
      fun body text = case F.jsonObject text of F.Valid j => j | F.Invalid _ => J.JNull
      fun values (t, key) = List.length (S.getAll t key)

      val () = quick "flat, one long key over an array" (fn () =>
                 let val t = S.fromJson (body ("{\"" ^ long ^ "\":" ^ ones ^ "}"))
                 in values (t, long) = n andalso S.size t = n andalso S.keys t = [long] end)
      val () = quick "nested, one long key over an array" (fn () =>
                 let val t = nestedOf (body ("{\"" ^ long ^ "\":{\"a\":" ^ ones ^ "}}"))
                 in
                   values (t, long ^ ".a") = n andalso S.keys t = [long ^ ".a"]
                   andalso values (S.within long t, "a") = n
                 end)
      val () = quick "a long key inside a list of sub-forms" (fn () =>
                 let val t = nestedOf (body ("{\"r\":[{\"" ^ long ^ "\":" ^ ones ^ "}]}"))
                 in
                   F.subformsWith t "r" (fn sub => F.pure (values (sub, long))) = F.Valid [n]
                 end)
      val () = quick "scalars and objects mixed under a long key" (fn () =>
                 let val t = nestedOf (body ("{\"" ^ long ^ "\":[" ^ items (n, fn i => if i = 9 then "{\"x\":2}" else "1") ^ "]}"))
                 in
                   values (t, long) = n - 1 andalso S.get t (long ^ ".9.x") = SOME "2"
                   andalso #2 (List.nth (S.toPairs t, 9)) = "2"
                 end)

      val () = quick "a long key over many members: over the limit" (fn () =>
                 let val j = body ("{\"" ^ long ^ "\":{" ^ items (20000, fn i => "\"" ^ Int.toString i ^ "\":1") ^ "}}")
                 in
                   not (Option.isSome (S.fromJsonNested j))
                   andalso errs (F.nestedJson j) = ["|has too much nested data"]
                 end)
      val () = quick "a long key over many equal members: over the limit" (fn () =>
                 not (Option.isSome (S.fromJsonNested
                        (body ("{\"" ^ long ^ "\":{" ^ items (30000, fn _ => "\"a\":1") ^ "}}")))))
      val () = quick "a long key over many small arrays: over the limit" (fn () =>
                 not (Option.isSome (S.fromJsonNested
                        (body ("{\"" ^ long ^ "\":[" ^ items (30000, fn _ => "[1]") ^ "]}")))))
      (* 400 levels, each with 20 values and a 300-byte name: 200 KB or so *)
      val deep = rep (400, "{\"v\":[1,2],\"w\":{\"x\":3},\"" ^ String.substring (long, 0, 300) ^ "\":")
                 ^ "1" ^ rep (400, "}")
      val () = quick "a value at each of 400 levels: over the limit" (fn () =>
                 not (Option.isSome (S.fromJsonNested (body deep))))
      val () = quick "the same with a higher limit" (fn () =>
                 case S.fromJsonNestedMax 100000000 (body deep) of
                     SOME t => S.size t = 1201
                   | NONE => false)
      val () = quick "60000 equal members" (fn () =>
                 let
                   val j = body ("{" ^ items (60000, fn _ => "\"a\":1") ^ "}")
                 in
                   values (S.fromJson j, "a") = 60000 andalso values (nestedOf j, "a") = 60000
                 end)

      val () = quick "urlencoded: one long bracketed key, many equal ones" (fn () =>
                 let val t = S.fromUrlEncodedNested (long ^ "[a][]=1&" ^ rep (50000, "a[]=1&") ^ "b=2")
                 in values (t, long ^ ".a") = 1 andalso values (t, "a") = 50000 end)
      val () = quick "urlencoded: 300 equal keys of 1000 bytes, 100000 segments" (fn () =>
                 let
                   val k = String.substring (long, 0, 1000)
                   val t = S.fromUrlEncodedNested (rep (300, k ^ "[a]=1&") ^ "a" ^ rep (big, "[b]") ^ "=3")
                 in values (t, k ^ ".a") = 300 andalso S.size t = 301 end)

      val () = section "the limit on nested keys"
      val j = json "{\"ab\":{\"c\":1,\"d\":[1,2,3],\"e\":null,\"f\":[null]},\"g\":[[5]]}"
      (* ab.c, ab.d and g.0: 11 bytes *)
      val () = check "exactly at the limit" (Option.isSome (S.fromJsonNestedMax 11 j))
      val () = check "one byte over" (not (Option.isSome (S.fromJsonNestedMax 10 j)))
      val () = check "the limit counts every key" (not (Option.isSome (S.fromJsonNestedMax 4 j)))
      val () = check "zero and negative limits"
                 (not (Option.isSome (S.fromJsonNestedMax 0 j))
                  andalso not (Option.isSome (S.fromJsonNestedMax ~1 j))
                  andalso Option.isSome (S.fromJsonNestedMax 0 (json "{\"a\":{}}")))
      val () = checkInt "the default" (8388608, S.maxKeyBytes)
      val () = check "nestedJson"
                 (case F.nestedJson j of
                      F.Valid t => S.getAll t "ab.d" = ["1", "2", "3"]
                    | F.Invalid _ => false)
      val () = checkStringList "nestedJson of a non-object"
                 (["|must be a JSON object"], errs (F.nestedJson (json "[1]")))

      val () = section "flattening against a list oracle"
      fun path (p, k) = if p = NONE then SOME k else SOME (valOf p ^ "." ^ k)
      fun text v = F.fromJson (J.JObj [("x", v)]) "x"
      fun flat (p, v) =
        case v of
            J.JObj kvs => List.concat (List.map (fn (k, x) => flat (path (p, k), x)) kvs)
          | J.JArr xs =>
              List.concat (List.tabulate (List.length xs, fn i =>
                let val x = List.nth (xs, i)
                in
                  case x of
                      J.JObj _ => flat (path (p, Int.toString i), x)
                    | J.JArr _ => flat (path (p, Int.toString i), x)
                    | _ => flat (p, x)
                end))
          | _ => (case text v of SOME s => [(Option.getOpt (p, ""), s)] | NONE => [])
      fun value d =
        case rnd (if d = 0 then 4 else 8) of
            0 => J.JNull
          | 1 => J.JInt (IntInf.fromInt (rnd 20 - 10))
          | 2 => J.JStr (Int.toString (rnd 9))
          | 3 => J.JBool (rnd 2 = 0)
          | 4 => object d
          | 5 => object d
          | _ => J.JArr (List.tabulate (rnd 4, fn _ => value (d - 1)))
      and object d =
        J.JObj (List.tabulate (rnd 4, fn _ =>
                  (List.nth (["a", "b", "", "a.b", "1", "a.1"], rnd 6), value (d - 1))))
      fun sameAs (t, pairs) =
        let val s = S.fromPairs pairs
        in
          S.toPairs t = pairs andalso S.keys t = S.keys s andalso S.size t = S.size s
          andalso List.all (fn k => S.getAll t k = S.getAll s k) ("zz" :: S.keys s)
        end
      fun flatTrial _ =
        let
          val j = object 4
          val t = nestedOf j
          val pairs = flat (NONE, j)
          val bare = J.JObj [("p", j)]
        in
          sameAs (t, pairs)
          andalso sameAs (S.within "p" (nestedOf bare), List.filter (fn (k, _) => k <> "") pairs)
        end
      val () = check "fromJsonNested and within: 3000 random documents"
                 (List.all flatTrial (upto 3000))
    in () end

  (* ------------------------------------------------------------------ *)
  (* reporting *)

  fun reporting () =
    let
      val () = section "errorToString, errorsByField, errorsToJson"
      val es = [e ("b", "1"), e ("a", "2"), e ("b", "3"), e ("", "4"), e ("a", "5"), e ("b", "1")]
      val () = checkString "errorToString" ("age: must be an integer", F.errorToString (e ("age", "must be an integer")))
      val () = checkString "errorToString without a field" ("must be a JSON object", F.errorToString (e ("", "must be a JSON object")))
      val () = check "errorsByField: first-occurrence fields, original message order, repeats kept"
                 (F.errorsByField es = [("b", ["1", "3", "1"]), ("a", ["2", "5"]), ("", ["4"])])
      val () = check "errorsByField of nothing" (F.errorsByField [] = [])
      val () = checkString "errorsToJson"
                 ( "{\"b\":[\"1\",\"3\",\"1\"],\"a\":[\"2\",\"5\"],\"\":[\"4\"]}"
                 , JsonPretty.toString (F.errorsToJson es) )
      val () = checkString "errorsToJson of nothing" ("{}", JsonPretty.toString (F.errorsToJson []))
      val many = List.tabulate (big, fn i => e ("f" ^ Int.toString (i mod 500), Int.toString i))
      val grouped = F.errorsByField many
      val () = check "errorsByField over 100000 errors"
                 (List.length grouped = 500 andalso #1 (hd grouped) = "f0"
                  andalso List.length (#2 (hd grouped)) = 200
                  andalso List.last (#2 (List.last grouped)) = "99999")

      val () = section "code"
      fun codeOf v = List.map (fn x => Option.getOpt (F.code x, "-")) (F.errors v)
      val none = F.fromPairs [("x", "?"), ("e", "")]
      val () = checkStringList "codes of the readers"
                 ( [ "required", "not_int", "not_bool", "not_number", "not_char", "not_date"
                   , "not_one_of", "not_bool", "not_int" ]
                 , codeOf (F.sequence
                     [ F.map ignore (F.string none "q"), F.map ignore (F.int none "x")
                     , F.map ignore (F.bool none "x"), F.map ignore (F.real none "x")
                     , F.map ignore (F.char none "e"), F.map ignore (F.date none "x")
                     , F.map ignore (F.enum [("a", 1)] none "x"), F.map ignore (F.checkbox none "x")
                     , F.map ignore (F.intInf none "x") ]) )
      val () = checkStringList "codes of the validators"
                 ( [ "empty", "too_short", "too_short", "too_long", "too_long", "too_long", "out_of_range"
                   , "out_of_range", "not_one_of", "not_email", "not_url", "mismatch" ]
                 , codeOf (F.sequence
                     [ F.nonEmpty "f" (F.pure ""), F.minLength 2 "f" (F.pure ""), F.minLength 1 "f" (F.pure "")
                     , F.maxLength 1 "f" (F.pure "abc"), F.maxLength 0 "f" (F.pure "abc")
                     , F.maxBytes 1 "f" (F.pure "abc")
                     , F.map Int.toString (F.range (1, 2) "f" (F.pure 3))
                     , F.map (fn _ => "") (F.realRange (1.0, 2.0) "f" (F.pure 3.0))
                     , F.oneOf ["a"] "f" (F.pure "b"), F.email "f" (F.pure "b"), F.url "f" (F.pure "b")
                     , F.equalTo "f" (F.pure "a") (F.pure "b") ]) )
      val () = checkStringList "codes of the source checks"
                 ( ["unknown_field", "not_object", "invalid_json", "not_scalar"]
                 , codeOf (F.sequence
                     [ F.rejectUnknown [] (S.fromPairs [("k", "v")])
                     , F.map ignore (F.fromJsonChecked J.JNull), F.map ignore (F.jsonObject "{")
                     , F.checkScalars ["a"] (json "{\"a\":[]}") ]) )
      val () = checkStringList "codes of urlWith and nestedJson" (["not_url", "too_large"],
                 codeOf (F.urlWith ["http"] "f" (F.pure "b")) @ codeOf (F.fail "" "has too much nested data"))
      val () = check "other messages have no code"
                 (List.all (fn m => F.code (e ("f", m)) = NONE)
                           [ "", "is Required", "must be an integer ", "must be at least 3", "pick one"
                           , "must be at most 3 items", "must be", "is required." ])

      val () = section "withMessages"
      fun norsk c =
        case c of
            "required" => SOME "m\195\165 fylles ut"
          | "not_int" => SOME "m\195\165 v\195\166re et heltall"
          | _ => NONE
      val src = F.fromPairs [("age", "x"), ("ok", "maybe")]
      val () = checkStringList "translated by code; unknown codes and custom messages kept"
                 ( [ "name|m\195\165 fylles ut", "age|m\195\165 v\195\166re et heltall"
                   , "ok|must be a boolean", "z|custom" ]
                 , errs (F.withMessages norsk
                           (F.and4 (F.string src "name", F.int src "age", F.bool src "ok", F.fail "z" "custom"))) )
      val () = check "withMessages leaves Valid" (F.withMessages norsk (F.pure 1) = F.Valid 1)

      val () = section "toProblemJson"
      val problem = F.toProblemJson { typeUri = "https://example.org/problems/invalid-form"
                                    , title = "The form has errors", status = 422 }
                                    [e ("age", "must be an integer"), e ("note", "too \"long\"")]
      val () = checkString "document"
                 ( "{\"type\":\"https://example.org/problems/invalid-form\",\"title\":\"The form has errors\",\"status\":422,\"errors\":[{\"field\":\"age\",\"detail\":\"must be an integer\",\"code\":\"not_int\"},{\"field\":\"note\",\"detail\":\"too \\\"long\\\"\"}]}"
                 , JsonPretty.toString problem )
      val () = checkString "no errors"
                 ( "{\"type\":\"about:blank\",\"title\":\"t\",\"status\":400,\"errors\":[]}"
                 , JsonPretty.toString (F.toProblemJson { typeUri = "about:blank", title = "t", status = 400 } []) )
    in () end

  fun run () =
    ( existingCombinators ()
    ; existingReaders ()
    ; existingSources ()
    ; existingLaws ()
    ; combinators ()
    ; parsers ()
    ; readers ()
    ; validators ()
    ; emailAndUrl ()
    ; jsonBodies ()
    ; sourceBasics ()
    ; sourceProperties ()
    ; brackets ()
    ; nestedJson ()
    ; sourceNarrowing ()
    ; sourceReaders ()
    ; nesting ()
    ; largeSources ()
    ; hostileBodies ()
    ; reporting () )
end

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

      val () = section "JSON negative numbers"
      fun jsonX text =
        case Json.parseJson ("{\"x\":" ^ text ^ "}") of
            CharParsec.Ok j => fromJson j
          | CharParsec.Err _ => (fn _ => SOME "parse error")
      fun checkX (text, expected) =
        checkString ("json " ^ text)
          (expected, Option.getOpt (jsonX text "x", "NONE"))
      val () = checkBool "int reads -5" (true, int (jsonX "-5") "x" = Valid ~5)
      val () = checkBool "int reads the smallest 32-bit value"
                 (true, isValid (int (jsonX "-2147483648") "x"))
      val () = List.app checkX
                 [ ("-5", "-5"), ("-1700000000000", "-1700000000000")
                 , ("-1.5", "-1.5"), ("0", "0"), ("-0.0", "0") ]

      val () = section "JSON reals past 15 decimals"
      val () = List.app checkX
                 [ ("1e-15", "0.000000000000001")
                 , ("1e-16", "1e-16")
                 , ("1e-20", "1e-20")
                 , ("-1e-20", "-1e-20")
                 , ("4.35e-18", "4.35e-18")
                 , ("5e-324", "5e-324")
                 , ("0.30000000000000004", "0.30000000000000004")
                 , ("1.0000000000000002", "1.0000000000000002")
                 , ("0.00012345678901234567", "0.00012345678901234567") ]

      (* Poly/ML 5.9.2 reads these decimals as half their value. *)
      val () = section "JSON reals that are powers of two"
      fun realX r = Option.getOpt (fromJson (Json.JObj [("x", Json.JReal r)]) "x", "NONE")
      val () = checkString "2^-52" ("2.220446049250313e-16", realX (Math.pow (2.0, ~52.0)))
      val () = checkString "2^63" ("9223372036854775808", realX (Math.pow (2.0, 63.0)))
      val () = checkString "-2^63" ("-9223372036854775808", realX (~ (Math.pow (2.0, 63.0))))

      val () = section "blank values"
      val rawBlank = fromUrlEncoded "name=&nick=+%09&age=3"
      val blank = blankAsMissing rawBlank
      val () = checkBool "an empty value is present by default"
                 (true, string rawBlank "name" = Valid "")
      val () = checkBool "blankAsMissing: empty is required"
                 (true, string blank "name"
                        = Invalid [{ field = "name", message = "is required" }])
      val () = checkBool "blankAsMissing: whitespace is required"
                 (true, not (isValid (string blank "nick")))
      val () = checkBool "blankAsMissing: optional gives NONE"
                 (true, optional blank "name" = Valid NONE)
      val () = checkBool "blankAsMissing: default applies"
                 (true, default "US" blank "name" = Valid "US")
      val () = checkBool "blankAsMissing: other values unchanged"
                 (true, blank "age" = SOME "3"
                        andalso blankAsMissing (fromPairs [("a", " b ")]) "a" = SOME " b ")
      val () = checkBool "blankAsMissing: absent stays absent"
                 (true, blank "zip" = NONE)

      val () = FormsMoreTests.run ()
    in
      ()
    end
end
