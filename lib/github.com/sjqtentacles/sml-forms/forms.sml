(* forms.sml -- error-accumulating validation over form/query/JSON sources. *)

structure Forms :> FORMS =
struct
  type error = { field : string, message : string }

  datatype 'a validation = Valid of 'a | Invalid of error list

  type source = string -> string option

  fun fromPairs pairs name =
    Option.map #2 (List.find (fn (k, _) => k = name) pairs)

  fun fromUrlEncoded s = fromPairs (Query.parse s)

  fun blankAsMissing (src : source) name =
    case src name of
        SOME v => if CharVector.all Char.isSpace v then NONE else SOME v
      | NONE => NONE

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  (* Deterministic real formatting: Real.toString differs between MLton and
     Poly/ML (e.g. "30" vs "30.0"). Searches Real.fmt FIX(0), FIX(1), ... for
     the first fixed-decimal rendering that reparses to the same real
     (Real.fmt is byte-identical across both compilers). Past 15 decimals it
     takes the shortest scientific rendering that reparses equal and writes it
     as JSON would: `0.30000000000000004`, or `1e-20` below 1e-6. *)
  fun fmtRealDet (r : real) : string =
    if Real.isNan r then "nan"
    else if Real.== (r, Real.posInf) then "inf"
    else if Real.== (r, Real.negInf) then "-inf"
    else
      let
        val neg = r < 0.0
        val a = Real.abs r
        fun tryDigits n =
          if n > 15 then NONE
          else
            let val s = Real.fmt (StringCvt.FIX (SOME n)) a
            in case realFromString s of
                   SOME a' => if Real.== (a', a) then SOME s else tryDigits (n + 1)
                 | NONE => tryDigits (n + 1)
            end
        fun shortestSci n =
          let val s = Real.fmt (StringCvt.SCI (SOME n)) a
          in
            if n >= 16 then (n, s)
            else case realFromString s of
                     SOME a' => if Real.== (a', a) then (n, s) else shortestSci (n + 1)
                   | NONE => shortestSci (n + 1)
          end
        fun scientific () =
          let
            val (n, s) = shortestSci 0
            val (m, e) = Substring.splitl (fn c => c <> #"E") (Substring.full s)
            val exp = Option.getOpt (Int.fromString (Substring.string (Substring.triml 1 e)), 0)
          in
            if exp >= ~6 then Real.fmt (StringCvt.FIX (SOME (n - exp))) a
            else Substring.string m ^ "e-" ^ Int.toString (Int.abs exp)
          end
        val body =
          case tryDigits 0 of
              SOME s => s
            | NONE => scientific ()
      in if neg then "-" ^ body else body end

  (* JInt is IntInf.int (arbitrary precision). The minus sign is `-` as in
     the JSON text, not SML's `~`. *)
  fun intToString i =
    if i < 0 then "-" ^ IntInf.toString (~ i) else IntInf.toString i

  fun fromJson json =
    let
      val members =
        case json of
            Json.JObj kvs => kvs
          | _ => []
      fun valueToString v =
        case v of
            Json.JStr s => SOME s
          | Json.JInt i => SOME (intToString i)
          | Json.JReal r => SOME (fmtRealDet r)
          | Json.JBool b => SOME (Bool.toString b)
          | _ => NONE
    in
      fn name =>
        case List.find (fn (k, _) => k = name) members of
            NONE => NONE
          | SOME (_, v) => valueToString v
    end

  fun pure x = Valid x
  fun fail field message = Invalid [{ field = field, message = message }]

  fun map f (Valid x) = Valid (f x)
    | map _ (Invalid es) = Invalid es

  fun and2 (a, b) =
    case (a, b) of
        (Valid x, Valid y) => Valid (x, y)
      | (Invalid e1, Invalid e2) => Invalid (e1 @ e2)
      | (Invalid e1, _) => Invalid e1
      | (_, Invalid e2) => Invalid e2

  fun and3 (a, b, c) =
    map (fn ((x, y), z) => (x, y, z)) (and2 (and2 (a, b), c))

  fun and4 (a, b, c, d) =
    map (fn (((w, x), y), z) => (w, x, y, z)) (and2 (and2 (and2 (a, b), c), d))

  fun string (src : source) name =
    case src name of
        SOME v => Valid v
      | NONE => fail name "is required"

  (* strict integer: optional sign then all digits *)
  fun parseIntStrict s =
    let
      val (sign, digits) =
        if String.size s > 0 andalso (String.sub (s, 0) = #"-" orelse String.sub (s, 0) = #"+")
        then (String.substring (s, 0, 1), String.extract (s, 1, NONE))
        else ("", s)
    in
      if digits <> "" andalso CharVector.all Char.isDigit digits
      (* Parse via `IntInf` (never overflows) and bound to the portable signed
         32-bit range, so an oversized field value yields NONE identically on
         MLton and Poly/ML rather than raising `Overflow` under MLton's 32-bit
         `int`. *)
      then (case IntInf.fromString (if sign = "-" then "~" ^ digits else digits) of
                SOME n => if n >= ~2147483648 andalso n <= 2147483647
                          then SOME (IntInf.toInt n) else NONE
              | NONE => NONE)
      else NONE
    end

  fun int (src : source) name =
    case src name of
        NONE => fail name "is required"
      | SOME v =>
          (case parseIntStrict v of
               SOME i => Valid i
             | NONE => fail name "must be an integer")

  fun bool (src : source) name =
    case src name of
        NONE => fail name "is required"
      | SOME v =>
          (case String.map Char.toLower v of
               "true" => Valid true
             | "false" => Valid false
             | "1" => Valid true
             | "0" => Valid false
             | "on" => Valid true
             | _ => fail name "must be a boolean")

  fun optional (src : source) name = Valid (src name)

  fun default d (src : source) name =
    case src name of SOME v => Valid v | NONE => Valid d

  fun isValid (Valid _) = true
    | isValid (Invalid _) = false

  fun errors (Valid _) = []
    | errors (Invalid es) = es
end
