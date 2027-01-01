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

  (* ================================================================
     Added after the first release. The code above is unchanged. *)

  (* ---- helpers ---- *)

  (* Stable merge sort, bottom up; every loop is tail recursive. `le` is
     "less or equal". *)
  fun sortBy (le : 'a * 'a -> bool) (xs : 'a list) : 'a list =
    let
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (x :: xs, y :: ys, acc) =
            if le (x, y) then merge (xs, y :: ys, x :: acc)
            else merge (x :: xs, ys, y :: acc)
      fun pass ([], acc) = List.rev acc
        | pass ([a], acc) = List.rev (a :: acc)
        | pass (a :: b :: rest, acc) = pass (rest, merge (a, b, []) :: acc)
      fun loop [] = []
        | loop [a] = a
        | loop runs = loop (pass (runs, []))
      fun singles ([], acc) = List.rev acc
        | singles (x :: rest, acc) = singles (rest, [x] :: acc)
    in
      loop (singles (xs, []))
    end

  (* Tail-recursive map. *)
  fun mapT f xs =
    let fun go ([], acc) = List.rev acc
          | go (x :: rest, acc) = go (rest, f x :: acc)
    in go (xs, []) end

  (* Group runs of values by key. A run is a key with some values and their
     positions in the input; runs of the same key must be in input order and
     must not overlap. The result is sorted by key and has one entry per key,
     its values in input order. Keys are compared once per run and sort step,
     never once per value. *)
  fun groupRuns (runs : (string * (int * 'a) list) list) : (string * (int * 'a) list) list =
    let
      val sorted =
        sortBy (fn ((k1, _), (k2, _)) => String.compare (k1, k2) <> GREATER) runs
      (* vs is the group being filled, newest value first *)
      fun go ([], NONE, acc) = List.rev acc
        | go ([], SOME (k, vs), acc) = List.rev ((k, List.rev vs) :: acc)
        | go ((k, new) :: rest, NONE, acc) = go (rest, SOME (k, List.rev new), acc)
        | go ((k, new) :: rest, SOME (k0, vs), acc) =
            if k = k0 then go (rest, SOME (k0, List.revAppend (new, vs)), acc)
            else go (rest, SOME (k, List.rev new), (k0, List.rev vs) :: acc)
    in
      go (sorted, NONE, [])
    end

  (* `groupRuns` with every pair a run of its own. *)
  fun groupSorted (kvs : (string * 'a) list) : (string * (int * 'a) list) list =
    let
      fun number ([], _, acc) = List.rev acc
        | number ((k, v) :: rest, i, acc) = number (rest, i + 1, (k, [(i, v)]) :: acc)
    in
      groupRuns (number (kvs, 0, []))
    end

  (* The groups of `groupSorted` in order of first occurrence. *)
  fun byFirstOccurrence (groups : (string * (int * 'a) list) list) =
    let
      fun first (_, (i, _) :: _) = i
        | first (_, []) = 0
    in
      sortBy (fn (a, b) => first a <= first b) groups
    end

  (* The text `fmtRealDet` gives, without `Real.fmt`, which on Poly/ML 5.9.2
     writes wrong digits for some numbers from about 1e99 up. A whole number
     is written out in full from its exact value; any other number is the
     shortest text that reads back the same, which sml-json produces with
     integer arithmetic, in plain form if it is 1e-6 or more or needs at most
     15 decimals. So the text is the same on both compilers. *)
  fun realText (r : real) : string =
    if Real.isNan r then "nan"
    else if not (Real.isFinite r) then (if r > 0.0 then "inf" else "-inf")
    else
      let
        val a = Real.abs r
        (* not written as decimal literals: Poly/ML misreads some of those
           that are powers of two *)
        val two26 = Real.fromInt 67108864
        val two53 = two26 * two26 * 2.0
        val two79 = two53 * two26
        (* dividing by a power of two is exact here, as is the split into 27
           and 26 bits *)
        fun whole (x, e) =
          if x >= two79 then whole (x / two26, e + 26)
          else if x >= two53 then whole (x / 2.0, e + 1)
          else
            let
              val hi = Real.realFloor (x / two26)
              val lo = x - hi * two26
              val m = IntInf.fromInt (Real.floor hi) * 67108864
                      + IntInf.fromInt (Real.floor lo)
            in
              IntInf.toString (m * IntInf.pow (2, e))
            end
        (* "1.5e-7" as "0.00000015" when that has at most 15 decimals *)
        fun plain text =
          let
            val (m, e) = Substring.splitl (fn c => c <> #"e") (Substring.full text)
            val digits = String.translate (fn #"." => "" | c => String.str c)
                                          (Substring.string m)
            (* e is empty or "e-N" *)
            val n = Option.getOpt (Int.fromString (Substring.string (Substring.triml 2 e)), 0)
          in
            if n = 0 orelse n + String.size digits - 1 > 15 then text
            else "0." ^ CharVector.tabulate (n - 1, fn _ => #"0") ^ digits
          end
        val body =
          if a >= two53 orelse Real.== (Real.realFloor a, a) then whole (a, 0)
          else plain (JsonPretty.realToString a)
      in
        if r < 0.0 then "-" ^ body else body
      end

  (* A JSON scalar as form text; NONE for null, arrays and objects. *)
  fun scalarText (v : Json.json) : string option =
    case v of
        Json.JStr s => SOME s
      | Json.JInt i => SOME (intToString i)
      | Json.JReal r => SOME (realText r)
      | Json.JBool b => SOME (Bool.toString b)
      | _ => NONE

  structure Source =
  struct
    (* pairs: the input in order. index: one entry per distinct key, sorted
       by key, holding (position, value) in input order. order: the keys by
       first occurrence. *)
    datatype t = T of { pairs : (string * string) vector
                      , index : (string * (int * string) list) vector
                      , order : string list }

    fun fromPairs (kvs : (string * string) list) : t =
      let val groups = groupSorted kvs
      in
        T { pairs = Vector.fromList kvs
          , index = Vector.fromList groups
          , order = mapT #1 (byFirstOccurrence groups) }
      end

    val empty = fromPairs []

    (* Index of the first entry whose key is >= k. *)
    fun lowerBound (index : (string * (int * string) list) vector, k : string) : int =
      let
        fun go (lo, hi) =
          if lo >= hi then lo
          else
            let val mid = lo + (hi - lo) div 2
            in
              if String.compare (#1 (Vector.sub (index, mid)), k) = LESS
              then go (mid + 1, hi)
              else go (lo, mid)
            end
      in
        go (0, Vector.length index)
      end

    fun entry (T { index, ... }, k) : (int * string) list =
      let val i = lowerBound (index, k)
      in
        if i < Vector.length index andalso #1 (Vector.sub (index, i)) = k
        then #2 (Vector.sub (index, i))
        else []
      end

    fun get t k =
      case entry (t, k) of
          (_, v) :: _ => SOME v
        | [] => NONE

    fun getAll t k = mapT #2 (entry (t, k))

    fun has t k = not (List.null (entry (t, k)))

    fun keys (T { order, ... }) = order

    fun toPairs (T { pairs, ... }) =
      Vector.foldr (fn (p, acc) => p :: acc) [] pairs

    fun size (T { pairs, ... }) = Vector.length pairs

    val toSource = get

    fun fromUrlEncoded s = fromPairs (Query.parse s)

    fun bracketKey (k : string) : string =
      let
        val n = String.size k
        fun findFrom (c, i) =
          if i >= n then n
          else if String.sub (k, i) = c then i
          else findFrom (c, i + 1)
        val openAt = findFrom (#"[", 0)
        val head = String.substring (k, 0, openAt)
        (* i is at a "[" or at the end; segs newest first *)
        fun groups (i, segs) =
          if i = n then SOME segs
          else if String.sub (k, i) <> #"[" then NONE
          else
            let
              val close = findFrom (#"]", i + 1)
              val seg = String.substring (k, i + 1, Int.min (close, n) - i - 1)
            in
              if close >= n then NONE
              else if CharVector.exists (fn c => c = #"[") seg then NONE
              else if seg = "" then (if close = n - 1 then SOME segs else NONE)
              else groups (close + 1, seg :: segs)
            end
      in
        if openAt = n orelse openAt = 0
           orelse CharVector.exists (fn c => c = #"]") head
        then k
        else
          case groups (openAt, []) of
              NONE => k
            | SOME segs => String.concatWith "." (head :: List.rev segs)
      end

    fun fromUrlEncodedNested s =
      fromPairs (mapT (fn (k, v) => (bracketKey k, v)) (Query.parse s))

    (* Flattening uses an explicit stack, so that depth costs heap and not
       stack. A dotted path is joined at most once for each object member and
       once for each array, and the scalars of an array refer to it by
       number: with a long path over a long array neither the path nor its
       comparisons are repeated per element. *)
    datatype work =
        (* reversed path, length of the joined path, value *)
        Visit of string list * int * Json.json
        (* key number, text *)
      | Emit of int * string

    (* `deep`: descend into nested objects and non-scalar array elements.
       `limit`: NONE is returned as soon as the joined paths would take more
       bytes than this in all. Otherwise the joined paths, in order of their
       numbers from 0, and the values with their key numbers, in input order.
       The same path may have several numbers (repeated members). *)
    fun flatten (deep : bool, limit : int option) (json : Json.json)
        : (string list * (int * string) list) option =
      let
        fun fits (used, len) =
          case limit of
              NONE => true
            | SOME most => len <= most - used
        fun total (used, len) = case limit of NONE => 0 | SOME _ => used + len
        fun join rev = String.concatWith "." (List.rev rev)
        fun isText v =
          case v of
              Json.JNull => false
            | Json.JArr _ => false
            | Json.JObj _ => false
            | _ => true
        fun child (rev, len, k, v) = Visit (k :: rev, len + 1 + String.size k, v)
        (* the work for the elements of an array, last one first *)
        fun elements (_, _, _, [], _, acc) = acc
          | elements (rev, len, key, x :: rest, i, acc) =
              let
                val acc' =
                  case scalarText x of
                      SOME s => Emit (key, s) :: acc
                    | NONE =>
                        (case x of
                             Json.JNull => acc
                           | _ => if deep then child (rev, len, Int.toString i, x) :: acc
                                  else acc)
              in
                elements (rev, len, key, rest, i + 1, acc')
              end
        (* keys and out are newest first; n is the number of keys *)
        fun go ([], keys, _, _, out) = SOME (List.rev keys, List.rev out)
          | go (Emit item :: stack, keys, n, used, out) =
              go (stack, keys, n, used, item :: out)
          | go (Visit (rev, len, v) :: stack, keys, n, used, out) =
              (case v of
                   Json.JObj kvs =>
                     if deep
                     then go (List.foldl (fn ((k, x), st) => child (rev, len, k, x) :: st)
                                         stack (List.rev kvs), keys, n, used, out)
                     else go (stack, keys, n, used, out)
                 | Json.JArr xs =>
                     let
                       val stack' = List.revAppend (elements (rev, len, n, xs, 0, []), stack)
                     in
                       if not (List.exists isText xs) then go (stack', keys, n, used, out)
                       else if fits (used, len)
                       then go (stack', join rev :: keys, n + 1, total (used, len), out)
                       else NONE
                     end
                 | _ =>
                     (case scalarText v of
                          NONE => go (stack, keys, n, used, out)
                        | SOME s =>
                            if fits (used, len)
                            then go (stack, join rev :: keys, n + 1, total (used, len),
                                     (n, s) :: out)
                            else NONE))
      in
        case json of
            Json.JObj kvs =>
              go (mapT (fn (k, v) => Visit ([k], String.size k, v)) kvs, [], 0, 0, [])
          | _ => SOME ([], [])
      end
      (* a path longer than the largest `int` *)
      handle Overflow => NONE

    (* A source from the output of `flatten`. Runs with the same key do not
       overlap: a path met while the elements of an array are being read is
       longer than the path of the array. *)
    fun fromFlat (keys : string list, items : (int * string) list) : t =
      let
        val keyV = Vector.fromList keys
        val runs = Array.array (Vector.length keyV, [] : (int * string) list)
        fun fill ([], _) = ()
          | fill ((key, v) :: rest, i) =
              ( Array.update (runs, key, (i, v) :: Array.sub (runs, key))
              ; fill (rest, i + 1) )
        val () = fill (items, 0)
        val groups =
          groupRuns
            (Vector.foldri (fn (key, k, acc) => (k, List.rev (Array.sub (runs, key))) :: acc)
                           [] keyV)
      in
        T { pairs = Vector.fromList (mapT (fn (key, v) => (Vector.sub (keyV, key), v)) items)
          , index = Vector.fromList groups
          , order = mapT #1 (byFirstOccurrence groups) }
      end

    (* Without a limit `flatten` always answers. *)
    fun fromJson json =
      case flatten (false, NONE) json of
          SOME flat => fromFlat flat
        | NONE => empty

    val maxKeyBytes = 8388608

    fun fromJsonNestedMax limit json =
      Option.map fromFlat (flatten (true, SOME limit) json)

    fun fromJsonNested json = fromJsonNestedMax maxKeyBytes json

    (* Entries whose key starts with p, from the sorted index: they are
       contiguous and start at lowerBound p. *)
    fun withPrefix (T { index, ... }, p : string) : (string * (int * string) list) list =
      let
        val n = Vector.length index
        fun go (i, acc) =
          if i >= n then List.rev acc
          else
            let val e = Vector.sub (index, i)
            in if String.isPrefix p (#1 e) then go (i + 1, e :: acc) else List.rev acc end
      in
        go (lowerBound (index, p), [])
      end

    (* The groups found in the index stay sorted and distinct once the common
       prefix is removed, so no key is compared again. *)
    fun within (prefix : string) (t : t) : t =
      let
        val p = prefix ^ "."
        val plen = String.size p
        val own = entry (t, prefix)
        fun strip ([], acc) = List.rev acc
          | strip ((k, vs) :: rest, acc) =
              if String.size k = plen then strip (rest, acc)
              else strip (rest, (String.extract (k, plen, NONE), vs) :: acc)
        val below = strip (withPrefix (t, p), [])
        val groups = if List.null own then below else ("", own) :: below
        fun entries ((k, vs), acc) = List.foldl (fn ((i, v), acc) => (i, (k, v)) :: acc) acc vs
        val ordered =
          sortBy (fn ((i : int, _), (j, _)) => i <= j) (List.foldl entries [] groups)
      in
        T { pairs = Vector.fromList (mapT #2 ordered)
          , index = Vector.fromList groups
          , order = mapT #1 (byFirstOccurrence groups) }
      end

    fun indices (t : t) (name : string) : int list =
      let
        val p = name ^ "."
        val plen = String.size p
        fun indexOf k =
          let
            val n = String.size k
            fun stop i = if i >= n orelse String.sub (k, i) = #"." then i else stop (i + 1)
            val j = stop plen
            val seg = String.substring (k, plen, j - plen)
            val len = j - plen
          in
            if len >= 1 andalso len <= 9
               andalso CharVector.all Char.isDigit seg
               andalso (len = 1 orelse String.sub (seg, 0) <> #"0")
            then Int.fromString seg
            else NONE
          end
        val found = List.mapPartial (fn (k, _) => indexOf k) (withPrefix (t, p))
        fun uniq ([], acc) = List.rev acc
          | uniq (x :: rest, []) = uniq (rest, [x])
          | uniq (x :: rest, y :: acc) =
              if x = y then uniq (rest, y :: acc) else uniq (rest, x :: y :: acc)
      in
        uniq (sortBy (fn (a : int, b) => a <= b) found, [])
      end
  end

  (* ---- more combinators ---- *)

  fun ap vf vx = map (fn (f, x) => f x) (and2 (vf, vx))

  fun andThen f (Valid x) = f x
    | andThen _ (Invalid es) = Invalid es

  fun traverse f xs =
    let
      (* oks and errs newest first; errs is a reversed flat list. `ok` is
         kept apart from errs because an `Invalid []` has no errors. *)
      fun go ([], true, oks, _) = Valid (List.rev oks)
        | go ([], false, _, errs) = Invalid (List.rev errs)
        | go (x :: rest, ok, oks, errs) =
            (case f x of
                 Valid y => go (rest, ok, y :: oks, errs)
               | Invalid es => go (rest, false, oks, List.revAppend (es, errs)))
    in
      go (xs, true, [], [])
    end

  fun sequence vs = traverse (fn v => v) vs

  fun orElse (a, b) =
    case (a, b) of
        (Valid _, _) => a
      | (Invalid _, Valid _) => b
      | (Invalid e1, Invalid e2) => Invalid (e1 @ e2)

  fun mapError _ (Valid x) = Valid x
    | mapError f (Invalid es) = Invalid (mapT f es)

  fun fold onValid _ (Valid x) = onValid x
    | fold _ onInvalid (Invalid es) = onInvalid es

  fun toOption (Valid x) = SOME x
    | toOption (Invalid _) = NONE

  fun and5 (a, b, c, d, e) =
    map (fn ((a, b, c, d), e) => (a, b, c, d, e)) (and2 (and4 (a, b, c, d), e))

  fun and6 (a, b, c, d, e, f) =
    map (fn ((a, b, c, d), (e, f)) => (a, b, c, d, e, f))
        (and2 (and4 (a, b, c, d), and2 (e, f)))

  fun and7 (a, b, c, d, e, f, g) =
    map (fn ((a, b, c, d), (e, f, g)) => (a, b, c, d, e, f, g))
        (and2 (and4 (a, b, c, d), and3 (e, f, g)))

  fun and8 (a, b, c, d, e, f, g, h) =
    map (fn ((a, b, c, d), (e, f, g, h)) => (a, b, c, d, e, f, g, h))
        (and2 (and4 (a, b, c, d), and4 (e, f, g, h)))

  (* ---- text parsers ---- *)

  (* `parseIntStrict` behind a length check: more than 10 characters after
     the sign and leading zeros cannot be a 32-bit number, and turning a
     long run of digits into an IntInf first is quadratic on Poly/ML. *)
  fun parseInt (s : string) : int option =
    let
      val n = String.size s
      val start =
        if n > 0 andalso (String.sub (s, 0) = #"-" orelse String.sub (s, 0) = #"+")
        then 1 else 0
      fun significant i =
        if i < n andalso String.sub (s, i) = #"0" then significant (i + 1) else i
    in
      if n - significant start > 10 then NONE else parseIntStrict s
    end

  fun parseIntInf (s : string) : IntInf.int option =
    let
      val n = String.size s
      val signed = n > 0 andalso (String.sub (s, 0) = #"-" orelse String.sub (s, 0) = #"+")
      val digits = if signed then String.extract (s, 1, NONE) else s
    in
      if digits <> "" andalso CharVector.all Char.isDigit digits
      then
        (case IntInf.fromString digits of
             SOME v => SOME (if String.sub (s, 0) = #"-" then ~ v else v)
           | NONE => NONE)
      else NONE
    end

  val realOptions : Json.parseOptions =
    { maxDepth = SOME 0, duplicateKeys = Json.KeepAll
    , allowBom = false, validateUtf8 = false }

  (* Check the syntax by hand, rewrite to a JSON number of the form
     d.ddd e N, and let sml-json's exact decimal reader produce the double.

     At most 800 significant digits are passed on; when a non-zero digit is
     cut off, a final "1" stands in for the rest. That cannot change the
     result: a decimal that lies exactly between two adjacent doubles has at
     most 768 significant digits, so the number written and its shortened
     form are on the same side of every such midpoint. It keeps the work
     linear in the length of the text. Exponents that put the value far
     outside the range of a double are answered without calling the reader. *)
  fun parseReal (s : string) : real option =
    let
      val n = String.size s
      fun at i = String.sub (s, i)
      fun digitsEnd i = if i < n andalso Char.isDigit (at i) then digitsEnd (i + 1) else i
      fun isSign c = c = #"-" orelse c = #"+"
      val i0 = if n > 0 andalso isSign (at 0) then 1 else 0
      val neg = n > 0 andalso at 0 = #"-"
      val i1 = digitsEnd i0
      val (f0, i2) =
        if i1 < n andalso at i1 = #"." then (i1 + 1, digitsEnd (i1 + 1)) else (i1, i1)
      val ni = i1 - i0
      val nt = ni + (i2 - f0)
      (* digit number k of the mantissa, integer part first *)
      fun digit k = if k < ni then at (i0 + k) else at (f0 + k - ni)
      (* the exponent, limited to +-1000000000; NONE when malformed *)
      val exponent : int option =
        if i2 = n then SOME 0
        else if at i2 = #"e" orelse at i2 = #"E" then
          let
            val signed = i2 + 1 < n andalso isSign (at (i2 + 1))
            val j = if signed then i2 + 2 else i2 + 1
            val k = digitsEnd j
            fun nonZero i = if i < k - 1 andalso at i = #"0" then nonZero (i + 1) else i
            val z = nonZero j
            val magnitude =
              if k - z > 9 then 1000000000
              else Option.getOpt (Int.fromString (String.substring (s, z, k - z)), 0)
          in
            if k = n andalso k > j
            then SOME (if signed andalso at (i2 + 1) = #"-" then ~ magnitude else magnitude)
            else NONE
          end
        else NONE
      fun firstNonZero k = if k < nt andalso digit k = #"0" then firstNonZero (k + 1) else k
      fun anyNonZero k = k < nt andalso (digit k <> #"0" orelse anyNonZero (k + 1))
      val zero = if neg then ~0.0 else 0.0
      val maxDigits = 800
    in
      case (nt > 0, exponent) of
          (true, SOME ex) =>
            (let
              val lead = firstNonZero 0
              (* the value is d.ddd * 10^e10, d the digit at `lead` *)
              val e10 = ni - 1 - lead + ex
              val stop = Int.min (nt, lead + maxDigits)
            in
              if lead = nt then SOME zero
              else if e10 > 400 then NONE
              else if e10 < ~400 then SOME zero
              else
                let
                  val text =
                    String.concat
                      [ if neg then "-" else ""
                      , String.str (digit lead), "."
                      , CharVector.tabulate (stop - lead - 1, fn k => digit (lead + 1 + k))
                      , if stop - lead = 1 then "0" else ""
                      , if anyNonZero stop then "1" else ""
                      , "e", intToString (IntInf.fromInt e10) ]
                in
                  case Json.parseTextWith realOptions text of
                      Json.Parsed (Json.JReal r) => if Real.isFinite r then SOME r else NONE
                    | _ => NONE
                end
            end
            handle _ => NONE)
        | _ => NONE
    end

  fun parseBool (s : string) : bool option =
    case String.map Char.toLower s of
        "true" => SOME true
      | "false" => SOME false
      | "1" => SOME true
      | "0" => SOME false
      | "on" => SOME true
      | _ => NONE

  fun parseDate (s : string) : { year : int, month : int, day : int } option =
    let
      fun digit i = Char.ord (String.sub (s, i)) - Char.ord #"0"
      fun isDigitAt i = Char.isDigit (String.sub (s, i))
    in
      if String.size s = 10
         andalso String.sub (s, 4) = #"-" andalso String.sub (s, 7) = #"-"
         andalso List.all isDigitAt [0, 1, 2, 3, 5, 6, 8, 9]
      then
        let
          val y = digit 0 * 1000 + digit 1 * 100 + digit 2 * 10 + digit 3
          val m = digit 5 * 10 + digit 6
          val d = digit 8 * 10 + digit 9
          val leap = y mod 4 = 0 andalso (y mod 100 <> 0 orelse y mod 400 = 0)
          val last =
            case m of
                2 => if leap then 29 else 28
              | 4 => 30 | 6 => 30 | 9 => 30 | 11 => 30
              | _ => 31
        in
          if m >= 1 andalso m <= 12 andalso d >= 1 andalso d <= last
          then SOME { year = y, month = m, day = d }
          else NONE
        end
      else NONE
    end

  (* ---- more readers ---- *)

  fun parsed (parse : string -> 'a option) (message : string) (src : source) name =
    case src name of
        NONE => fail name "is required"
      | SOME v =>
          (case parse v of
               SOME x => Valid x
             | NONE => fail name message)

  fun real src name = parsed parseReal "must be a number" src name
  fun intInf src name = parsed parseIntInf "must be an integer" src name
  fun date src name = parsed parseDate "must be a date (YYYY-MM-DD)" src name
  fun char src name =
    parsed (fn v => if String.size v = 1 then SOME (String.sub (v, 0)) else NONE)
           "must be a single character" src name

  fun checkbox (src : source) name =
    case src name of
        NONE => Valid false
      | SOME v =>
          (case String.map Char.toLower v of
               "off" => Valid false
             | lower =>
                 (case parseBool lower of
                      SOME b => Valid b
                    | NONE => fail name "must be a boolean"))

  fun oneOfMessage (choices : string list) =
    "must be one of: " ^ String.concatWith ", " choices

  fun enum (choices : (string * 'a) list) (src : source) name =
    case src name of
        NONE => fail name "is required"
      | SOME v =>
          (case List.find (fn (k, _) => k = v) choices of
               SOME (_, x) => Valid x
             | NONE => fail name (oneOfMessage (mapT #1 choices)))

  fun trimmed (src : source) name =
    case src name of
        SOME v =>
          SOME (Substring.string
                  (Substring.dropr Char.isSpace
                     (Substring.dropl Char.isSpace (Substring.full v))))
      | NONE => NONE

  fun opt reader (src : source) name =
    case src name of
        NONE => Valid NONE
      | SOME _ => map SOME (reader src name)

  fun withDefault d reader (src : source) name =
    case src name of
        NONE => Valid d
      | SOME _ => reader src name

  (* ---- validators ---- *)

  fun ensure field message test v =
    case v of
        Valid x => if test x then v else fail field message
      | Invalid _ => v

  fun ensureAll field tests v =
    case v of
        Valid x =>
          (case List.mapPartial
                  (fn (message, test) =>
                     if test x then NONE else SOME { field = field, message = message })
                  tests of
               [] => v
             | es => Invalid es)
      | Invalid _ => v

  (* "-" for negative numbers, as everywhere else in this library. *)
  fun intText (i : int) = intToString (IntInf.fromInt i)

  fun plural (n : int, unit) =
    intText n ^ " " ^ unit ^ (if n = 1 then "" else "s")

  (* UTF-8 characters: every byte except continuation bytes 10xxxxxx. *)
  fun charCount (s : string) : int =
    CharVector.foldl
      (fn (c, n) => if Char.ord c >= 128 andalso Char.ord c < 192 then n else n + 1)
      0 s

  fun nonEmpty field v = ensure field "must not be empty" (fn s => s <> "") v

  fun minLength n field v =
    ensure field ("must be at least " ^ plural (n, "character"))
           (fn s => charCount s >= n) v

  fun maxLength n field v =
    ensure field ("must be at most " ^ plural (n, "character"))
           (fn s => charCount s <= n) v

  fun maxBytes n field v =
    ensure field ("must be at most " ^ plural (n, "byte"))
           (fn s => String.size s <= n) v

  fun range (lo : int, hi : int) field v =
    ensure field ("must be between " ^ intText lo ^ " and " ^ intText hi)
           (fn x => lo <= x andalso x <= hi) v

  fun realRange (lo : real, hi : real) field v =
    ensure field ("must be between " ^ realText lo ^ " and " ^ realText hi)
           (fn x => lo <= x andalso x <= hi) v

  fun oneOf (choices : string list) field v =
    ensure field (oneOfMessage choices)
           (fn s => List.exists (fn c => c = s) choices) v

  (* RFC 5322 section 3.2.3 atext. *)
  fun isAtext c =
    Char.isAlphaNum c orelse CharVector.exists (fn x => x = c) "!#$%&'*+-/=?^_`{|}~"

  fun isEmail (s : string) : bool =
    let
      val n = String.size s
      fun findAt i = if i >= n then n else if String.sub (s, i) = #"@" then i else findAt (i + 1)
      val a = findAt 0
      (* s[lo, hi) is dot-separated runs of `ok` characters, each run of
         1..maxRun bytes; returns the number of runs, or 0 when malformed *)
      fun runs (ok, maxRun, lo, hi) =
        let
          fun go (i, len, count) =
            if i = hi then (if len >= 1 andalso len <= maxRun then count + 1 else 0)
            else
              let val c = String.sub (s, i)
              in
                if c = #"." then
                  (if len >= 1 andalso len <= maxRun then go (i + 1, 0, count + 1) else 0)
                else if ok c then go (i + 1, len + 1, count)
                else 0
              end
        in
          go (lo, 0, 0)
        end
      fun isLdh c = (Char.isAlphaNum c orelse c = #"-")
      (* no label may start or end with "-" *)
      fun hyphensOk (lo, hi) =
        let
          fun go i =
            if i >= hi then true
            else if String.sub (s, i) = #"-"
                    andalso (i = lo orelse String.sub (s, i - 1) = #"."
                             orelse i = hi - 1 orelse String.sub (s, i + 1) = #".")
            then false
            else go (i + 1)
        in
          go lo
        end
    in
      a >= 1 andalso a <= 64
      andalso n - a - 1 >= 1 andalso n - a - 1 <= 253
      andalso runs (isAtext, 64, 0, a) >= 1
      andalso runs (isLdh, 63, a + 1, n) >= 2
      andalso hyphensOk (a + 1, n)
    end

  fun isUrl (s : string) : bool =
    (case Uri.parseStrict s of
         SOME u =>
           Option.isSome (#scheme u)
           andalso (case Uri.host u of SOME h => h <> "" | NONE => false)
       | NONE => false)
    handle _ => false

  fun lowerCase s = String.map Char.toLower s

  fun isUrlWith (schemes : string list) (s : string) : bool =
    isUrl s
    andalso
    (case Uri.parseStrict s of
         SOME u =>
           (case #scheme u of
                SOME scheme =>
                  List.exists (fn x => lowerCase x = lowerCase scheme) schemes
              | NONE => false)
       | NONE => false)

  fun email field v = ensure field "must be an email address" isEmail v
  fun url field v = ensure field "must be a URL" isUrl v
  fun urlWith schemes field v =
    ensure field ("must be a URL (" ^ String.concatWith ", " schemes ^ ")")
           (isUrlWith schemes) v

  fun equalTo field other v =
    case (other, v) of
        (Valid a, Valid b) => if a = b then v else fail field "does not match"
      | _ => v

  (* ---- JSON bodies ---- *)

  fun jsonObject (text : string) : Json.json validation =
    (case Json.parseText text of
         Json.Parsed (j as Json.JObj _) => Valid j
       | Json.Parsed _ => fail "" "must be a JSON object"
       | Json.ParseFailed { line, col, ... } =>
           fail "" ("is not valid JSON (line " ^ intText line
                    ^ ", column " ^ intText col ^ ")"))
    handle _ => fail "" "is not valid JSON"

  (* `fromJson` with the numbers written by `realText`. *)
  fun fromJsonChecked (json : Json.json) : source validation =
    case json of
        Json.JObj kvs =>
          Valid (fn name =>
                   case List.find (fn (k, _) => k = name) kvs of
                       SOME (_, v) => scalarText v
                     | NONE => NONE)
      | _ => fail "" "must be a JSON object"

  fun fromJsonString (text : string) : source validation =
    andThen fromJsonChecked (jsonObject text)

  fun nestedJson (json : Json.json) : Source.t validation =
    case json of
        Json.JObj _ =>
          (case Source.fromJsonNested json of
               SOME t => Valid t
             | NONE => fail "" "has too much nested data")
      | _ => fail "" "must be a JSON object"

  fun checkScalars (names : string list) (json : Json.json) : unit validation =
    case json of
        Json.JObj kvs =>
          let
            val members = Source.fromPairs
                            (mapT (fn (k, v) =>
                                     (k, case v of
                                             Json.JArr _ => "n"
                                           | Json.JObj _ => "n"
                                           | _ => "s"))
                                  kvs)
            fun bad name = Source.get members name = SOME "n"
          in
            case List.filter bad names of
                [] => Valid ()
              | bads => Invalid (mapT (fn name => { field = name, message = "must be a scalar" })
                                      bads)
          end
      | _ => Valid ()

  (* ---- readers over Source.t ---- *)

  fun strings (t : Source.t) name = Valid (Source.getAll t name)

  fun listOf (parse : string -> 'a option) (message : string) (t : Source.t) name =
    let
      fun go ([], acc) = Valid (List.rev acc)
        | go (v :: rest, acc) =
            (case parse v of
                 SOME x => go (rest, x :: acc)
               | NONE => fail name message)
    in
      go (Source.getAll t name, [])
    end

  fun rejectUnknown (known : string list) (t : Source.t) : unit validation =
    let
      val set = Source.fromPairs (mapT (fn k => (k, "")) known)
    in
      case List.filter (fn k => not (Source.has set k)) (Source.keys t) of
          [] => Valid ()
        | unknown =>
            Invalid (mapT (fn k => { field = k, message = "is not a known field" }) unknown)
    end

  (* ---- nested input ---- *)

  fun joinPath (prefix, name) = if name = "" then prefix else prefix ^ "." ^ name

  fun within (prefix : string) (src : source) name = src (joinPath (prefix, name))

  fun prefixErrors prefix v =
    mapError (fn { field, message } =>
                { field = joinPath (prefix, field), message = message }) v

  fun nested prefix decode (src : source) = prefixErrors prefix (decode (within prefix src))

  fun subformsWith (t : Source.t) name decode =
    traverse
      (fn i =>
         let val p = name ^ "." ^ Int.toString i
         in prefixErrors p (decode (Source.within p t)) end)
      (Source.indices t name)

  fun subforms t name decode = subformsWith t name (fn sub => decode (Source.toSource sub))

  (* ---- reporting errors ---- *)

  fun errorToString ({ field, message } : error) =
    if field = "" then message else field ^ ": " ^ message

  fun errorsByField (es : error list) : (string * string list) list =
    mapT (fn (field, ms) => (field, mapT #2 ms))
         (byFirstOccurrence (groupSorted (mapT (fn { field, message } => (field, message)) es)))

  fun errorsToJson es =
    Json.JObj (mapT (fn (field, ms) => (field, Json.JArr (mapT Json.JStr ms)))
                    (errorsByField es))

  fun code ({ message, ... } : error) : string option =
    case message of
        "is required" => SOME "required"
      | "must be an integer" => SOME "not_int"
      | "must be a boolean" => SOME "not_bool"
      | "must be a number" => SOME "not_number"
      | "must be a single character" => SOME "not_char"
      | "must be a date (YYYY-MM-DD)" => SOME "not_date"
      | "must not be empty" => SOME "empty"
      | "must be an email address" => SOME "not_email"
      | "must be a URL" => SOME "not_url"
      | "does not match" => SOME "mismatch"
      | "is not a known field" => SOME "unknown_field"
      | "must be a JSON object" => SOME "not_object"
      | "must be a scalar" => SOME "not_scalar"
      | "has too much nested data" => SOME "too_large"
      | _ =>
          let
            fun starts p = String.isPrefix p message
            fun ends p = String.isSuffix p message
            val sized = ends " character" orelse ends " characters"
                        orelse ends " byte" orelse ends " bytes"
          in
            if starts "must be one of: " then SOME "not_one_of"
            else if starts "must be at least " andalso sized then SOME "too_short"
            else if starts "must be at most " andalso sized then SOME "too_long"
            else if starts "must be between " then SOME "out_of_range"
            else if starts "must be a URL (" then SOME "not_url"
            else if starts "is not valid JSON" then SOME "invalid_json"
            else NONE
          end

  fun withMessages (translate : string -> string option) v =
    mapError
      (fn (e as { field, message }) =>
         case code e of
             NONE => e
           | SOME c =>
               (case translate c of
                    SOME m => { field = field, message = m }
                  | NONE => e))
      v

  fun toProblemJson { typeUri : string, title : string, status : int } (es : error list) =
    let
      fun one (e as { field, message }) =
        Json.JObj
          ([ ("field", Json.JStr field), ("detail", Json.JStr message) ]
           @ (case code e of SOME c => [ ("code", Json.JStr c) ] | NONE => []))
    in
      Json.JObj [ ("type", Json.JStr typeUri)
                , ("title", Json.JStr title)
                , ("status", Json.JInt (IntInf.fromInt status))
                , ("errors", Json.JArr (mapT one es)) ]
    end
end

(* `Forms.Source` under a shorter name. *)
structure FormSource = Forms.Source
