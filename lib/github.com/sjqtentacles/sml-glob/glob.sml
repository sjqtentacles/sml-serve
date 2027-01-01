(* glob.sml

   Implementation of GLOB.

   A pattern compiles to a list of tokens. Matching walks the token list and
   the input characters together; `Star` is handled by backtracking (try to
   match the rest of the pattern at each suffix), which is simple and correct.
   To avoid exponential blow-up on patterns with many stars, consecutive stars
   collapse during compilation and `Star` matching advances greedily with
   backtracking only as needed.

   Matching is anchored: the whole string must be consumed.

   Note on the paragraph above: collapsing stars does not bound the
   backtracking. `matches` on a `compile` pattern, and `matchPath`, can take
   time that grows like the subject length to the power of the number of
   stars. They are kept as they are; patterns from compileWith, and
   matchesLinear on any pattern, use the position-set matcher further down,
   which is O(pattern size * subject size). *)

structure Glob :> GLOB =
struct
  (* A class item is a single char or an inclusive range. *)
  datatype classItem = One of char | Range of char * char

  datatype token =
      Lit of char
    | AnyChar            (* ? *)
    | Star               (* * *)
    | Class of bool * classItem list   (* negated?, items *)

  (* Tokens of the linear-time engine behind compileWith (see the second
     half of this file). *)
  datatype ntok =
      NLit of char
    | NSep               (* '/' under the pathname option *)
    | NAny
    | NStar
    | NDouble            (* ** : any run, crossing separators *)
    | NDirs              (* a segment-initial double star with its slash *)
    | NSet of Word8Vector.vector       (* a class as a 256-bit member set *)
    | NOld of bool * classItem list    (* a class of a `compile` pattern *)

  type options = { pathname : bool, period : bool, nocase : bool,
                   noescape : bool, globstar : bool, classes : bool }

  type prog = { code : ntok vector, opts : options }

  (* [nocase] patterns match letters in either case. A pattern from `compile`
     or `caseInsensitive` has its tokens in [toks] and no [prog]; a pattern
     from compileWith has a [prog] and no [toks]. [src] is the source text. *)
  type pattern = { toks : token list, nocase : bool,
                   src : string, prog : prog option }

  (* ---- character classes ---- *)

  (* Parse a [...] class of [s] starting just after the '['. Returns
     (negated?, items, nextIndex), or NONE if the class is unterminated.
     This is the only class parser: compile, validate and matchPath share it,
     so they always agree on where a class ends. *)
  fun parseClass (s, start) =
      let
        val n = String.size s
        fun at i = String.sub (s, i)
        (* one member character at i; a backslash escapes the next one *)
        fun member i =
            if i >= n then NONE
            else if at i <> #"\\" then SOME (at i, i + 1)
            else if i + 1 < n then SOME (at (i + 1), i + 2)
            else NONE
        (* a leading ! or ^ negates *)
        val neg = start < n andalso (at start = #"!" orelse at start = #"^")
        val i0 = if neg then start + 1 else start
        fun loop (i, acc) =
            if i < n andalso at i = #"]" then
              (* a ']' right after the (optional) negation is a literal *)
              if i = i0 then loop (i + 1, One #"]" :: acc)
              else SOME (neg, List.rev acc, i + 1)
            else
              case member i of
                  NONE => NONE
                | SOME (c, j) =>
                    (* range? c '-' d  where d is not a bare ']' *)
                    if j + 1 < n andalso at j = #"-" andalso at (j + 1) <> #"]"
                    then
                      (case member (j + 1) of
                           NONE => NONE
                         | SOME (d, k) => loop (k, Range (c, d) :: acc))
                    else loop (j, One c :: acc)
      in
        loop (i0, [])
      end

  (* ---- compilation ---- *)

  fun compileTokens nocase s : pattern =
      let
        val n = String.size s
        fun peek i = if i < n then SOME (String.sub (s, i)) else NONE

        fun go i acc =
            case peek i of
                NONE => List.rev acc
              | SOME #"*" =>
                  (* collapse consecutive stars *)
                  (case acc of
                       Star :: _ => go (i + 1) acc
                     | _ => go (i + 1) (Star :: acc))
              | SOME #"?" => go (i + 1) (AnyChar :: acc)
              | SOME #"\\" =>
                  (case peek (i + 1) of
                       SOME c => go (i + 2) (Lit c :: acc)
                     | NONE => go (i + 1) (Lit #"\\" :: acc))
              | SOME #"[" =>
                  (case parseClass (s, i + 1) of
                       SOME (neg, items, next) => go next (Class (neg, items) :: acc)
                     | NONE => go (i + 1) (Lit #"[" :: acc))  (* unterminated *)
              | SOME c => go (i + 1) (Lit c :: acc)
      in
        { toks = go 0 [], nocase = nocase, src = s, prog = NONE }
      end

  fun compile s = compileTokens false s
  fun caseInsensitive s = compileTokens true s

  (* ---- matching ---- *)

  fun charEq nocase (x, c) =
      x = c orelse (nocase andalso Char.toLower x = Char.toLower c)

  fun classMatch nocase (neg, items) c =
      let
        (* For a range, fold the subject and not the endpoints: folding "A-_"
           or "0-Z" would reorder or widen the range. *)
        fun inRange (lo, hi) x = lo <= x andalso x <= hi
        fun itemHit (One x) = charEq nocase (x, c)
          | itemHit (Range r) =
              inRange r c
              orelse (nocase andalso (inRange r (Char.toLower c)
                                      orelse inRange r (Char.toUpper c)))
        val hit = List.exists itemHit items
      in
        if neg then not hit else hit
      end

  (* ================= the engine behind compileWith =======================

     A second, independent engine for patterns built by compileWith. The
     functions that existed before it (`compile`, `matches`, `matchPath`,
     `expand` and the rest) still run the code they always ran for the
     patterns they always accepted; `matches` and the introspection
     functions only gained a branch for patterns that carry a [prog]. *)

  val defaults : options =
      { pathname = false, period = false, nocase = false,
        noescape = false, globstar = false, classes = false }

  val pathOptions : options =
      { pathname = true, period = false, nocase = false,
        noescape = false, globstar = true, classes = false }

  (* ---- 256-bit character sets ---- *)

  fun setFromPred (f : char -> bool) : Word8Vector.vector =
      Word8Vector.tabulate
        (32, fn b =>
               let
                 fun bit (k, acc) =
                     if k = 8 then acc
                     else bit (k + 1,
                               if f (Char.chr (b * 8 + k))
                               then Word8.orb (acc, Word8.<< (0w1, Word.fromInt k))
                               else acc)
               in bit (0, 0w0) end)

  fun setMem (v, c) =
      let val k = Char.ord c
      in
        Word8.andb (Word8Vector.sub (v, k div 8),
                    Word8.<< (0w1, Word.fromInt (k mod 8))) <> 0w0
      end

  (* ---- POSIX character classes over ASCII (POSIX.1-2017 XBD 7.3.1, the
     POSIX locale). Spelled out by code so that both compilers agree on
     bytes above 127 (none of which belongs to any class). ---- *)

  fun inR (lo, hi) c = let val k = Char.ord c in lo <= k andalso k <= hi end
  fun pUpper c = inR (65, 90) c
  fun pLower c = inR (97, 122) c
  fun pAlpha c = pUpper c orelse pLower c
  fun pDigit c = inR (48, 57) c
  fun pAlnum c = pAlpha c orelse pDigit c
  fun pBlank c = c = #" " orelse c = #"\t"
  fun pCntrl c = inR (0, 31) c orelse Char.ord c = 127
  fun pGraph c = inR (33, 126) c
  fun pPrint c = inR (32, 126) c
  fun pPunct c = pGraph c andalso not (pAlnum c)
  fun pSpace c = inR (9, 13) c orelse c = #" "
  fun pXdigit c = pDigit c orelse inR (65, 70) c orelse inR (97, 102) c

  fun namedClass name : (char -> bool) option =
      case name of
          "alnum" => SOME pAlnum | "alpha" => SOME pAlpha
        | "blank" => SOME pBlank | "cntrl" => SOME pCntrl
        | "digit" => SOME pDigit | "graph" => SOME pGraph
        | "lower" => SOME pLower | "print" => SOME pPrint
        | "punct" => SOME pPunct | "space" => SOME pSpace
        | "upper" => SOME pUpper | "xdigit" => SOME pXdigit
        | _ => NONE

  (* ---- the bracket parser of the new engine ----

     With noescape and classes both off it accepts exactly what parseClass
     accepts. A failed parse is remembered per position in [memo], so that a
     pattern made of many unclosed '[' is still compiled in linear time: from
     a given member position the rest of the scan does not depend on where
     the bracket began. memo: ~2 unknown, ~1 unterminated, k >= 0 bad item
     at offset k. *)

  datatype nitem =
      IOne of char
    | IRange of char * char
    | INamed of char -> bool

  datatype classResult =
      ClassOk of bool * nitem list * int * int option
        (* negated, items, index after ']', first reversed range *)
    | ClassOpen
    | ClassBad of int

  datatype member = MNone | MBad of int | MChar of char * int

  fun parseClassWith (opts : options, memo : int array) (s, start) =
      let
        val n = String.size s
        val noescape = #noescape opts
        val posix = #classes opts
        fun at i = String.sub (s, i)
        fun member i =
            if i >= n then MNone
            else
              let val c = at i in
                if c = #"\\" andalso not noescape then
                  (if i + 1 < n then MChar (at (i + 1), i + 2) else MNone)
                else if posix andalso c = #"[" andalso i + 1 < n
                        andalso (at (i + 1) = #"." orelse at (i + 1) = #"=")
                then
                  (if i + 4 < n andalso at (i + 3) = at (i + 1)
                      andalso at (i + 4) = #"]"
                   then MChar (at (i + 2), i + 5)
                   else MBad i)
                else MChar (c, i + 1)
              end
        val neg = start < n andalso (at start = #"!" orelse at start = #"^")
        val i0 = if neg then start + 1 else start
        fun failWith (code, visited) =
            (List.app (fn i => Array.update (memo, i, code)) visited;
             if code = ~1 then ClassOpen else ClassBad code)
        fun loop (i, acc, rev, visited) =
            if i < n andalso i <> i0 andalso Array.sub (memo, i) <> ~2
            then failWith (Array.sub (memo, i), visited)
            else
            let
              (* the first position has its own rule for ']', so it is not a
                 position whose outcome can be shared *)
              val visited = if i < n andalso i <> i0 then i :: visited else visited
            in
            if i < n andalso at i = #"]" then
              if i = i0 then loop (i + 1, IOne #"]" :: acc, rev, visited)
              else ClassOk (neg, List.rev acc, i + 1, rev)
            else if posix andalso i + 1 < n andalso at i = #"["
                    andalso at (i + 1) = #":"
            then
              let
                fun scan k = if k < n andalso pAlpha (at k) then scan (k + 1) else k
                val k = scan (i + 2)
              in
                if k + 1 < n andalso at k = #":" andalso at (k + 1) = #"]" then
                  (case namedClass (String.substring (s, i + 2, k - i - 2)) of
                       SOME p => loop (k + 2, INamed p :: acc, rev, visited)
                     | NONE => failWith (i, visited))
                else failWith (i, visited)
              end
            else
              case member i of
                  MNone => failWith (~1, visited)
                | MBad k => failWith (k, visited)
                | MChar (c, j) =>
                    if j + 1 < n andalso at j = #"-" andalso at (j + 1) <> #"]"
                    then
                      if posix andalso j + 2 < n andalso at (j + 1) = #"["
                         andalso at (j + 2) = #":"
                      then failWith (j + 1, visited)
                      else
                        (case member (j + 1) of
                             MNone => failWith (~1, visited)
                           | MBad k => failWith (k, visited)
                           | MChar (d, k) =>
                               loop (k, IRange (c, d) :: acc,
                                     if d < c andalso not (Option.isSome rev)
                                     then SOME i else rev,
                                     visited))
                    else loop (j, IOne c :: acc, rev, visited)
            end
      in
        loop (i0, [], NONE, [])
      end

  (* The member set of a parsed bracket: fold case, then negate, then (with
     pathname) drop '/', the order classMatch and matchPathToks use. *)
  fun itemsToSet (opts : options) (neg, items) =
      let
        val a = Array.array (256, false)
        fun mark (IOne c) = Array.update (a, Char.ord c, true)
          | mark (IRange (lo, hi)) =
              let
                fun go k = if k > Char.ord hi then ()
                           else (Array.update (a, k, true); go (k + 1))
              in go (Char.ord lo) end
          | mark (INamed p) =
              let
                fun go k = if k = 256 then ()
                           else (if p (Char.chr k) then Array.update (a, k, true)
                                 else (); go (k + 1))
              in go 0 end
        val () = List.app mark items
        fun hit c =
            Array.sub (a, Char.ord c)
            orelse (#nocase opts
                    andalso (Array.sub (a, Char.ord (Char.toLower c))
                             orelse Array.sub (a, Char.ord (Char.toUpper c))))
      in
        setFromPred (fn c =>
                        (if neg then not (hit c) else hit c)
                        andalso not (#pathname opts andalso c = #"/"))
      end

  (* ---- tokenizer of the new engine: tokens (reversed) and first error ---- *)

  datatype error =
      UnterminatedClass of int
    | TrailingBackslash of int
    | ReversedRange of int
    | BadClassName of int

  fun scanWith (opts : options) s =
      let
        val n = String.size s
        val memo = Array.array (n + 1, ~2)
        val pathname = #pathname opts
        val star2 = pathname andalso #globstar opts
        val noescape = #noescape opts
        fun peek i = if i < n then SOME (String.sub (s, i)) else NONE
        fun first (NONE, e) = SOME e
          | first (err, _) = err
        (* does a token appended to the reversed list [acc] start a segment?
           (the rule of parsePath) *)
        fun atStart [] = true
          | atStart (NSep :: _) = true
          | atStart (NDirs :: _) = true
          | atStart (NLit #"/" :: _) = true
          | atStart _ = false
        (* (seg/)* twice is (seg/)* once *)
        fun dirs (acc as NDirs :: _) = acc
          | dirs acc = NDirs :: acc
        fun go (i, acc, err) =
            case peek i of
                NONE => (acc, err)
              | SOME #"*" =>
                  if star2 then
                    (case peek (i + 1) of
                         SOME #"*" =>
                           (case (acc, peek (i + 2)) of
                                (_, SOME #"/") =>
                                  (case acc of
                                       NDouble :: acc' =>
                                         if atStart acc' then go (i + 3, dirs acc', err)
                                         else go (i + 2, acc, err)
                                     | _ =>
                                         if atStart acc then go (i + 3, dirs acc, err)
                                         else go (i + 2, NDouble :: acc, err))
                              | (NDouble :: _, _) => go (i + 2, acc, err)
                              | _ => go (i + 2, NDouble :: acc, err))
                       | _ => go (i + 1, NStar :: acc, err))
                  else
                    (case acc of
                         NStar :: _ => go (i + 1, acc, err)
                       | _ => go (i + 1, NStar :: acc, err))
              | SOME #"?" => go (i + 1, NAny :: acc, err)
              | SOME #"\\" =>
                  if noescape then go (i + 1, NLit #"\\" :: acc, err)
                  else
                    (case peek (i + 1) of
                         SOME c => go (i + 2, NLit c :: acc, err)
                       | NONE => go (i + 1, NLit #"\\" :: acc,
                                     first (err, TrailingBackslash i)))
              | SOME #"[" =>
                  (case parseClassWith (opts, memo) (s, i + 1) of
                       ClassOk (neg, items, next, rev) =>
                         go (next, NSet (itemsToSet opts (neg, items)) :: acc,
                             case rev of
                                 NONE => err
                               | SOME k => first (err, ReversedRange k))
                     | ClassOpen =>
                         go (i + 1, NLit #"[" :: acc,
                             first (err, UnterminatedClass i))
                     | ClassBad k =>
                         go (i + 1, NLit #"[" :: acc, first (err, BadClassName k)))
              | SOME #"/" =>
                  go (i + 1, (if pathname then NSep else NLit #"/") :: acc, err)
              | SOME c => go (i + 1, NLit c :: acc, err)
      in
        go (0, [], NONE)
      end

  fun compileWith (opts : options) s : pattern =
      let val (rtoks, _) = scanWith opts s
      in
        { toks = [], nocase = #nocase opts, src = s,
          prog = SOME { code = Vector.fromList (List.rev rtoks), opts = opts } }
      end

  fun compilePath s = compileWith pathOptions s

  fun checkWith opts s = #2 (scanWith opts s)
  fun check s = checkWith defaults s

  fun errorOffset (UnterminatedClass i) = i
    | errorOffset (TrailingBackslash i) = i
    | errorOffset (ReversedRange i) = i
    | errorOffset (BadClassName i) = i

  fun errorToString e =
      (case e of
           UnterminatedClass _ => "unterminated '[' character class"
         | TrailingBackslash _ => "trailing backslash"
         | ReversedRange _ => "reversed range in character class"
         | BadClassName _ => "bad [: :], [. .] or [= =] item in character class")
      ^ " at offset " ^ Int.toString (errorOffset e)

  fun optionsOf ({ prog = SOME { opts, ... }, ... } : pattern) = opts
    | optionsOf { nocase, ... } =
        { pathname = false, period = false, nocase = nocase,
          noescape = false, globstar = false, classes = false }

  fun toString ({ src, ... } : pattern) = src

  (* May a '.' at token i match a leading period? POSIX.1-2017 XCU 2.13.3:
     only if it is the first character of the pattern or directly follows a
     slash. It may not follow a star, even one that matched nothing: "*.c"
     does not match ".c". A "**/" ends in a slash, so "**/.x" qualifies. *)
  fun leadingDotOk (code, i) =
      i = 0 orelse (case Vector.sub (code, i - 1) of
                        NSep => true
                      | NLit #"/" => true      (* an escaped slash *)
                      | NDirs => true
                      | _ => false)

  (* ---- the linear-time matcher ----

     A simulation of the pattern as a nondeterministic automaton (the
     position-set construction of Thompson, "Regular expression search
     algorithm", CACM 11(6), 1968). State i < m means "token i is next",
     state m is acceptance, and state m + 1 + i is "inside a segment being
     skipped by the NDirs token i". Each subject character maps the set of
     live states to the next set, so the work is at most
     (2 * tokens + 2) * (subject length), whatever the pattern. [seen] is
     stamped with the subject position instead of being cleared. *)

  fun runProg ({ code, opts } : prog) s =
      let
        val m = Vector.length code
        val n = String.size s
        val pathname = #pathname opts
        val period = #period opts
        val nocase = #nocase opts
        val seen = Array.array (2 * m + 2, ~1)
        fun tok i = Vector.sub (code, i)
        fun dotOk i = leadingDotOk (code, i)
        (* add a state and everything reachable from it without input *)
        fun add stamp (st, acc) =
            if Array.sub (seen, st) = stamp then acc
            else
              (Array.update (seen, st, stamp);
               if st < m then
                 (case tok st of
                      NStar => add stamp (st + 1, st :: acc)
                    | NDouble => add stamp (st + 1, st :: acc)
                    | NDirs => add stamp (st + 1, st :: acc)
                    | _ => st :: acc)
               else st :: acc)
        fun step (pos, active) =
            if pos = n then Array.sub (seen, m) = n
            else
              case active of
                  [] => false
                | _ =>
                  let
                    val c = String.sub (s, pos)
                    val slash = c = #"/"
                    val sep = pathname andalso slash
                    (* a leading '.': no wildcard may match it, and a literal
                       one only where leadingDotOk says so *)
                    val blocked =
                        period andalso c = #"."
                        andalso (pos = 0
                                 orelse (pathname
                                         andalso String.sub (s, pos - 1) = #"/"))
                    val wild = not sep andalso not blocked
                    val add = add (pos + 1)
                    fun one (st, acc) =
                        if st > m then
                          (* inside a skipped segment: it ends at '/' *)
                          if slash then add (st - m - 1, acc) else add (st, acc)
                        else if st = m then acc
                        else
                          case tok st of
                              NLit x =>
                                if charEq nocase (x, c)
                                   andalso (not blocked orelse dotOk st)
                                then add (st + 1, acc) else acc
                            | NSep => if slash then add (st + 1, acc) else acc
                            | NAny => if wild then add (st + 1, acc) else acc
                            | NSet v =>
                                if wild andalso setMem (v, c) then add (st + 1, acc)
                                else acc
                            | NOld cl =>
                                if classMatch nocase cl c then add (st + 1, acc)
                                else acc
                            | NStar => if wild then add (st, acc) else acc
                            | NDouble => if blocked then acc else add (st, acc)
                            | NDirs =>
                                if slash then add (st, acc)
                                else if blocked then acc
                                else add (st + m + 1, acc)
                  in
                    step (pos + 1, List.foldl one [] active)
                  end
      in
        step (0, add 0 (0, []))
      end

  (* A `compile`/`caseInsensitive` pattern as a program for runProg. The
     classes keep their item lists (NOld), so this is O(tokens). *)
  fun progOfToks (toks, nocase) : prog =
      { code = Vector.map (fn Lit c => NLit c
                            | AnyChar => NAny
                            | Star => NStar
                            | Class cl => NOld cl) (Vector.fromList toks),
        opts = { pathname = false, period = false, nocase = nocase,
                 noescape = false, globstar = false, classes = false } }

  fun progOf ({ prog = SOME pr, ... } : pattern) = pr
    | progOf { toks, nocase, ... } = progOfToks (toks, nocase)

  fun matchesLinear (p : pattern) s = runProg (progOf p) s

  (* ---- introspection of the new engine ---- *)

  fun nIsLit nocase (NLit c) = not nocase orelse Char.toLower c = Char.toUpper c
    | nIsLit _ NSep = true
    | nIsLit _ _ = false

  fun nIsLiteral ({ code, opts } : prog) =
      Vector.all (nIsLit (#nocase opts)) code

  fun nLiteralPrefix ({ code, opts } : prog) =
      let
        val m = Vector.length code
        val nocase = #nocase opts
        fun go (i, acc) =
            if i < m andalso nIsLit nocase (Vector.sub (code, i)) then
              go (i + 1, (case Vector.sub (code, i) of NLit c => c | _ => #"/") :: acc)
            else String.implode (List.rev acc)
      in go (0, []) end

  (* ---- regular expression rendering (POSIX.1-2017 XBD 9.4, ERE) ---- *)

  fun escRe c =
      if Char.contains ".^$*+?()[]{}|\\" c then "\\" ^ String.str c
      else String.str c

  (* A set as an ERE atom. Inside brackets ']' must come first, '-' last,
     '^' must not come first, and '[' must not be followed by '.', ':' or
     '=' (XBD 9.3.5); backslash is doubled, which is the same one-member set
     to POSIX and the escape Perl-style engines expect. The five characters
     ] [ \ ^ - are therefore kept out of the ranges and placed by hand.
     A set with byte 0 is printed negated and one without it is not, so no
     NUL is ever written: regcomp takes a C string and would stop there. *)
  fun reSet v =
      let
        fun mem k = setMem (v, Char.chr k)
        fun count (k, acc) = if k = 256 then acc
                             else count (k + 1, if mem k then acc + 1 else acc)
        val cnt = count (0, 0)
        fun special k = k = 93 orelse k = 91 orelse k = 92 orelse k = 94 orelse k = 45
        fun body inSet =
            let
              fun plain k = inSet k andalso not (special k)
              fun ch k = String.str (Char.chr k)
              (* maximal runs of consecutive plain members, built backwards *)
              fun runs (k, acc) =
                  if k < 0 then acc
                  else if not (plain k) then runs (k - 1, acc)
                  else
                    let
                      fun low j = if j > 0 andalso plain (j - 1) then low (j - 1) else j
                      val lo = low k
                      val piece =
                          if lo = k then ch k
                          else if lo + 1 = k then ch lo ^ ch k
                          else ch lo ^ "-" ^ ch k
                    in runs (lo - 1, piece :: acc) end
              val pieces = runs (255, [])
              val tail =
                  (if inSet 91 then "[" else "")
                  ^ (if inSet 92 then "\\\\" else "")
              val front = (if inSet 93 then "]" else "") ^ String.concat pieces ^ tail
            in
              if front = "" andalso inSet 94 andalso inSet 45 then "-^"
              else front ^ (if inSet 94 then "^" else "")
                   ^ (if inSet 45 then "-" else "")
            end
        fun only (k, found) =
            if k = 256 then found else only (k + 1, if mem k then k else found)
      in
        if cnt = 256 then "."
        else if cnt = 0 then ".^"
        else if mem 0 then "[^" ^ body (not o mem) ^ "]"
        else if cnt = 1 then escRe (Char.chr (only (0, 0)))
        else "[" ^ body mem ^ "]"
      end

  fun nToRegex ({ code, opts } : prog) =
      let
        val m = Vector.length code
        val pathname = #pathname opts
        val period = #period opts
        val nocase = #nocase opts
        (* what `?` matches, away from and at a leading position *)
        fun anySet lead =
            setFromPred (fn c => not (pathname andalso c = #"/")
                                 andalso not (lead andalso c = #"."))
        val xs = reSet (anySet false) ^ "*"
        (* a run that `*` may match at a leading position, when not empty *)
        val seg = reSet (anySet true) ^ xs
        val optSeg = "(" ^ seg ^ ")?"
        val segs = "(" ^ optSeg ^ "/)*"
        fun noDot v = setFromPred (fn c => c <> #"." andalso setMem (v, c))
        fun oldSet cl = setFromPred (classMatch nocase cl)
        (* the set of a one-character wildcard token *)
        fun wild (NAny, lead) = SOME (anySet lead)
          | wild (NSet v, lead) = SOME (if lead then noDot v else v)
          | wild (NOld cl, lead) =
              SOME (if lead then noDot (oldSet cl) else oldSet cl)
          | wild _ = NONE
        fun lit c =
            if nocase andalso Char.toLower c <> Char.toUpper c
            then reSet (setFromPred (fn x => x = Char.toLower c
                                             orelse x = Char.toUpper c))
            else if c = #"\000" then reSet (setFromPred (fn x => x = c))
            else escRe c
        fun tokAt i = if i < m then SOME (Vector.sub (code, i)) else NONE
        (* [lead]: the next subject character would be a leading one. It is
           tracked only under `period`; without it nothing depends on it. *)
        fun go (i, lead, acc) =
            if i >= m then String.concat (List.rev ("$" :: acc))
            else
              let val t = Vector.sub (code, i) in
                case t of
                    NLit c =>
                      go (i + 1, period andalso pathname andalso c = #"/", lit c :: acc)
                  | NSep => go (i + 1, period, "/" :: acc)
                  | NDirs =>
                      go (i + 1, period,
                          (if period then segs else "(" ^ xs ^ "/)*") :: acc)
                  | NStar =>
                      if not lead then go (i + 1, false, xs :: acc)
                      else
                        (* empty (what follows is still leading) or a run
                           that does not start with '.'; a literal '.' next
                           needs a run that is not empty *)
                        (case tokAt (i + 1) of
                             SOME NDouble => go (i + 1, true, acc)
                           | SOME (NLit #".") => go (i + 1, false, seg :: acc)
                           | SOME w =>
                               (case (wild (w, false), wild (w, true)) of
                                    (SOME a, SOME b) =>
                                      go (i + 2, false,
                                          ("(" ^ seg ^ reSet a ^ "|" ^ reSet b ^ ")")
                                          :: acc)
                                  | _ => go (i + 1, true, optSeg :: acc))
                           | NONE => go (i + 1, true, optSeg :: acc))
                  | NDouble =>
                      if not period then go (i + 1, false, ".*" :: acc)
                      else
                        let
                          (* a `*` after `**` adds nothing *)
                          fun skip j = case tokAt j of
                                           SOME NStar => skip (j + 1)
                                         | _ => j
                          val j = skip (i + 1)
                          (* runs after which the subject is not / is at a
                             leading position, and all runs *)
                          val (endsIn, endsLead, total) =
                              if lead then (segs ^ seg, segs, segs ^ optSeg)
                              else (xs ^ "(/" ^ segs ^ seg ^ ")?",
                                    xs ^ "/" ^ segs,
                                    xs ^ "(/" ^ optSeg ^ ")*")
                          val next = case tokAt j of
                                         SOME w => (wild (w, false), wild (w, true))
                                       | NONE => (NONE, NONE)
                        in
                          case (tokAt j, next) of
                              (SOME (NLit #"."), _) =>
                                go (j, false, endsIn :: acc)
                            | (_, (SOME a, SOME b)) =>
                                go (j + 1, false,
                                    ("(" ^ endsIn ^ reSet a ^ "|" ^ endsLead
                                     ^ reSet b ^ ")") :: acc)
                            | _ => go (j, true, total :: acc)
                        end
                  | _ =>
                      (case wild (t, lead) of
                           SOME v => go (i + 1, false, reSet v :: acc)
                         | NONE => go (i + 1, false, acc))
              end
      in
        go (0, period, ["^"])
      end

  fun toEreString (p : pattern) = nToRegex (progOf p)


  (* ================= the original matcher ================================ *)

  (* cs is the remaining input as a char list *)
  fun matchToks nocase toks cs =
      case (toks, cs) of
          ([], []) => true
        | ([], _ :: _) => false
        | (Star :: ts, _) =>
            (* match rest here, or consume one char and retry *)
            matchToks nocase ts cs
            orelse (case cs of [] => false | _ :: rest => matchToks nocase (Star :: ts) rest)
        | (_ :: _, []) =>
            (* only an all-stars remainder can match the empty input *)
            List.all (fn Star => true | _ => false) toks
        | (Lit x :: ts, c :: rest) =>
            charEq nocase (x, c) andalso matchToks nocase ts rest
        | (AnyChar :: ts, _ :: rest) => matchToks nocase ts rest
        | (Class cl :: ts, c :: rest) =>
            classMatch nocase cl c andalso matchToks nocase ts rest

  fun matches ({ toks, nocase, prog, ... } : pattern) s =
      case prog of
          NONE => matchToks nocase toks (String.explode s)
        | SOME pr => runProg pr s

  fun matchString pat s = matches (compile pat) s

  (* ---- strict compilation ---- *)

  (* Scan for the first structural error. Currently the only malformed case is
     an unterminated character class. Returns SOME message on error. *)
  fun scanError s =
      let
        val n = String.size s
        fun peek i = if i < n then SOME (String.sub (s, i)) else NONE
        fun go i =
            case peek i of
                NONE => NONE
              | SOME #"\\" => (case peek (i + 1) of SOME _ => go (i + 2) | NONE => go (i + 1))
              | SOME #"[" =>
                  (case parseClass (s, i + 1) of
                       SOME (_, _, next) => go next
                     | NONE => SOME "unterminated '[' character class")
              | SOME _ => go (i + 1)
      in
        go 0
      end

  fun validate s = scanError s

  fun compileOpt s =
      case scanError s of NONE => SOME (compile s) | SOME _ => NONE

  (* ---- list helpers ---- *)

  fun filter pat xs = List.filter (matches pat) xs

  fun partition pat xs = List.partition (matches pat) xs

  (* ---- brace expansion ---- *)

  (* Split the top-level comma-separated alternatives inside a brace group,
     respecting nesting. Returns the list of alternative strings. *)
  fun expand s =
      let
        val cs = String.explode s
        (* find a top-level '{' ... '}' group; expand it, recurse. *)
        fun findOpen (i, []) = NONE
          | findOpen (i, #"\\" :: _ :: rest) = findOpen (i + 2, rest)  (* skip escape *)
          | findOpen (i, #"{" :: _) = SOME i
          | findOpen (i, _ :: rest) = findOpen (i + 1, rest)
      in
        case findOpen (0, cs) of
            NONE => [s]
          | SOME openIdx =>
              let
                val n = String.size s
                (* scan from openIdx+1 collecting alternatives and tracking depth *)
                fun scan (i, depth, curStart, alts) =
                    if i >= n then (i, List.rev alts)  (* unterminated: handled below *)
                    else
                      let val c = String.sub (s, i) in
                        case c of
                            #"\\" => scan (i + 2, depth, curStart, alts)
                          | #"{" => scan (i + 1, depth + 1, curStart, alts)
                          | #"}" =>
                              if depth = 0
                              then (i, List.rev (String.substring (s, curStart, i - curStart) :: alts))
                              else scan (i + 1, depth - 1, curStart, alts)
                          | #"," =>
                              if depth = 0
                              then scan (i + 1, depth, i + 1,
                                         String.substring (s, curStart, i - curStart) :: alts)
                              else scan (i + 1, depth, curStart, alts)
                          | _ => scan (i + 1, depth, curStart, alts)
                      end
                val (closeIdx, alts) = scan (openIdx + 1, 0, openIdx + 1, [])
              in
                if closeIdx >= n then [s]  (* no closing brace: treat literally *)
                else
                  let
                    val prefix = String.substring (s, 0, openIdx)
                    val suffix = String.extract (s, closeIdx + 1, NONE)
                    (* each alternative may itself contain braces; recurse *)
                    val pieces =
                      List.concat
                        (List.map (fn alt => expand (prefix ^ alt ^ suffix)) alts)
                  in
                    pieces
                  end
              end
      end

  fun compileBrace s = List.map compile (expand s)

  (* ---- path-aware matching ---- *)

  (* Tokens for path matching: '/' is a literal separator; '**' is a globstar
     crossing separators; '*'/'?' do not cross '/'. A "**/" that starts a
     segment stands for whole leading segments and gets its own token; any
     other '**' (as in "a**b" or a final "**") is any run of characters. *)
  datatype ptok =
      PLit of char
    | PAny               (* ? : one non-separator char *)
    | PStar              (* * : run of non-separator chars *)
    | PSep               (* / *)
    | PDouble            (* ** : any, crossing separators *)
    | PDirs              (* **/ at a segment start: zero or more segments *)
    | PClass of bool * classItem list

  fun parsePath s =
      let
        val n = String.size s
        fun peek i = if i < n then SOME (String.sub (s, i)) else NONE
        (* does a token appended to the reversed list [acc] start a segment? *)
        fun atStart [] = true
          | atStart (PSep :: _) = true
          | atStart (PDirs :: _) = true
          | atStart (PLit #"/" :: _) = true
          | atStart _ = false
        fun go i acc =
            case peek i of
                NONE => List.rev acc
              | SOME #"*" =>
                  (case peek (i + 1) of
                       SOME #"*" =>
                         (case (acc, peek (i + 2)) of
                              (_, SOME #"/") =>
                                (case acc of
                                     PDouble :: acc' =>   (* "****/" is "**/" *)
                                       if atStart acc' then go (i + 3) (PDirs :: acc')
                                       else go (i + 2) acc
                                   | _ =>
                                       if atStart acc then go (i + 3) (PDirs :: acc)
                                       else go (i + 2) (PDouble :: acc))
                            | (PDouble :: _, _) => go (i + 2) acc
                            | _ => go (i + 2) (PDouble :: acc))
                     | _ => go (i + 1) (PStar :: acc))
              | SOME #"?" => go (i + 1) (PAny :: acc)
              | SOME #"/" => go (i + 1) (PSep :: acc)
              | SOME #"\\" => (case peek (i + 1) of
                                   SOME c => go (i + 2) (PLit c :: acc)
                                 | NONE => go (i + 1) (PLit #"\\" :: acc))
              | SOME #"[" =>
                  (case parseClass (s, i + 1) of
                       SOME (neg, items, next) => go next (PClass (neg, items) :: acc)
                     | NONE => go (i + 1) (PLit #"[" :: acc))
              | SOME c => go (i + 1) (PLit c :: acc)
      in go 0 [] end

  fun matchPathToks toks cs =
      case (toks, cs) of
          ([], []) => true
        | ([], _ :: _) => false
        | (PDirs :: ts, _) =>
            (* match the rest here, or drop one whole segment and retry *)
            let
              fun dropSeg [] = NONE
                | dropSeg (#"/" :: rest) = SOME rest
                | dropSeg (_ :: rest) = dropSeg rest
            in
              matchPathToks ts cs
              orelse (case dropSeg cs of
                          NONE => false
                        | SOME rest => matchPathToks toks rest)
            end
        | (PDouble :: ts, _) =>
            matchPathToks ts cs
            orelse (case cs of [] => false | _ :: rest => matchPathToks (PDouble :: ts) rest)
        | (PStar :: ts, _) =>
            matchPathToks ts cs
            orelse (case cs of
                        [] => false
                      | c :: rest => if c = #"/" then false
                                     else matchPathToks (PStar :: ts) rest)
        | (_ :: _, []) =>
            List.all (fn PDouble => true | PStar => true | _ => false) toks
        | (PLit x :: ts, c :: rest) => x = c andalso matchPathToks ts rest
        | (PSep :: ts, c :: rest) => c = #"/" andalso matchPathToks ts rest
        | (PAny :: ts, c :: rest) => c <> #"/" andalso matchPathToks ts rest
        | (PClass cl :: ts, c :: rest) =>
            c <> #"/" andalso classMatch false cl c andalso matchPathToks ts rest

  fun matchPath pat s = matchPathToks (parsePath pat) (String.explode s)

  (* ---- introspection ---- *)

  (* A letter in a case-insensitive pattern stands for two characters, so it is
     not a literal: only a caseless character is. *)
  fun isLit nocase (Lit c) =
        not nocase orelse Char.toLower c = Char.toUpper c
    | isLit _ _ = false

  fun isLiteral ({ toks, nocase, prog, ... } : pattern) =
      case prog of
          NONE => List.all (isLit nocase) toks
        | SOME pr => nIsLiteral pr

  fun literalPrefix ({ toks, nocase, prog, ... } : pattern) =
      let
        fun go (Lit c :: rest) acc =
              if isLit nocase (Lit c) then go rest (c :: acc)
              else String.implode (List.rev acc)
          | go _ acc = String.implode (List.rev acc)
      in
        case prog of
            NONE => go toks []
          | SOME pr => nLiteralPrefix pr
      end

  (* the literal prefix up to and including its last '/' *)
  fun literalDir p =
      let
        val pre = literalPrefix p
        fun last i = if i < 0 then ~1
                     else if String.sub (pre, i) = #"/" then i else last (i - 1)
      in
        String.substring (pre, 0, last (String.size pre - 1) + 1)
      end

  fun toRegexString ({ prog = SOME pr, ... } : pattern) = nToRegex pr
    | toRegexString { toks, nocase, ... } =
      let
        fun escRe c =
            if Char.contains ".^$*+?()[]{}|\\" c
            then "\\" ^ String.str c
            else String.str c
        fun classItemStr (One c) = escClassChar c
          | classItemStr (Range (lo, hi)) = escClassChar lo ^ "-" ^ escClassChar hi
        and escClassChar c =
            if Char.contains "]\\^-" c then "\\" ^ String.str c else String.str c
        (* In a case-insensitive pattern, add the other case of every letter
           that an item covers. *)
        fun otherCase (lo, hi) (a, z, flip) =
            let
              val l = if lo < a then a else lo
              val h = if hi > z then z else hi
            in
              if l > h then []
              else if l = h then [One (flip l)]
              else [Range (flip l, flip h)]
            end
        fun bothCases item =
            let
              val r = case item of One c => (c, c) | Range r => r
            in
              item :: otherCase r (#"a", #"z", Char.toUpper)
                    @ otherCase r (#"A", #"Z", Char.toLower)
            end
        fun foldItems items =
            if nocase then List.concat (List.map bothCases items) else items
        fun tokStr (Lit c) =
              if isLit nocase (Lit c) then escRe c
              else "[" ^ String.implode [Char.toLower c, Char.toUpper c] ^ "]"
          | tokStr AnyChar = "."
          | tokStr Star = ".*"
          | tokStr (Class (neg, items)) =
              "[" ^ (if neg then "^" else "")
              ^ String.concat (List.map classItemStr (foldItems items)) ^ "]"
      in
        "^" ^ String.concat (List.map tokStr toks) ^ "$"
      end

  (* ---- quoting ---- *)

  fun escape s =
      String.translate
        (fn c => if Char.contains "*?[\\{}" c then "\\" ^ String.str c
                 else String.str c) s

  (* ---- shell-style brace expansion (bash manual, "Brace Expansion") ----

     Pass 1 pairs the braces with a stack and decides, per '{', whether it
     opens a comma group, a sequence, or nothing; pass 2 builds the strings
     with an explicit stack of partly built groups. Neither pass recurses on
     the nesting depth, and partial strings are ropes, so the work is linear
     in the input plus the output. *)

  datatype rope = Leaf of string | Cat of rope * rope

  fun cat (Leaf "", b) = b
    | cat (a, Leaf "") = a
    | cat (a, b) = Cat (a, b)

  fun flatten r =
      let
        fun go ([], acc) = String.concat (List.rev acc)
          | go (Leaf x :: rest, acc) = go (rest, x :: acc)
          | go (Cat (a, b) :: rest, acc) = go (a :: b :: rest, acc)
      in go ([r], []) end

  (* every x followed by every item, x-major order *)
  fun product ([Leaf ""], items) = items
    | product (xs, [Leaf ""]) = xs
    | product (xs, items) =
      let
        fun inner (_, [], acc) = acc
          | inner (x, it :: rest, acc) = inner (x, rest, cat (x, it) :: acc)
        fun outer ([], acc) = List.rev acc
          | outer (x :: rest, acc) = outer (rest, inner (x, items, acc))
      in outer (xs, []) end

  datatype seq =
      IntSeq of { from : int, to : int, step : int, width : int }
    | ChrSeq of { from : int, to : int, step : int }

  (* The sequence written between the braces at [o] and [c], if it is one.
     Numbers are limited to nine significant digits so that the same input
     is a sequence on every compiler, whatever the size of int. *)
  fun parseSeq (s, ob, c) : seq option =
      let
        fun at i = String.sub (s, i)
        (* -?digits starting at i: (value, text length, padded?, next) *)
        fun number i =
            let
              val neg = i < c andalso at i = #"-"
              val d0 = if neg then i + 1 else i
              fun zeros j = if j < c andalso at j = #"0" then zeros (j + 1) else j
              val z = zeros d0
              fun digits (j, v) =
                  if j < c andalso Char.isDigit (at j) andalso j - z < 10
                  then digits (j + 1, if j - z < 9
                                      then v * 10 + (Char.ord (at j) - 48) else v)
                  else (j, v)
              val (e, v) = digits (z, 0)
            in
              if e = d0 orelse e - z > 9 then NONE
              else SOME (if neg then ~v else v, e - i, e - d0 > 1 andalso z > d0, e)
            end
        fun dots i = i + 1 < c andalso at i = #"." andalso at (i + 1) = #"."
        (* optional "..increment" up to the closing brace *)
        fun incr i =
            if i = c then SOME 1
            else if not (dots i) then NONE
            else case number (i + 2) of
                     SOME (v, _, _, e) =>
                       if e = c then SOME (if v = 0 then 1 else Int.abs v) else NONE
                   | NONE => NONE
        val i = ob + 1
      in
        if i + 3 < c andalso pAlpha (at i) andalso dots (i + 1)
           andalso pAlpha (at (i + 3))
        then
          (case incr (i + 4) of
               SOME st => SOME (ChrSeq { from = Char.ord (at i),
                                         to = Char.ord (at (i + 3)), step = st })
             | NONE => NONE)
        else
          case number i of
              NONE => NONE
            | SOME (x, lx, px, e1) =>
                if not (dots e1) then NONE
                else
                  case number (e1 + 2) of
                      NONE => NONE
                    | SOME (y, ly, py, e2) =>
                        (case incr e2 of
                             SOME st =>
                               SOME (IntSeq { from = x, to = y, step = st,
                                              width = if px orelse py
                                                      then Int.max (lx, ly) else 0 })
                           | NONE => NONE)
      end

  fun seqCount (IntSeq { from, to, step, ... }) = Int.abs (to - from) div step + 1
    | seqCount (ChrSeq { from, to, step }) = Int.abs (to - from) div step + 1

  fun seqTerms sq =
      let
        val (from, to, step) =
            case sq of
                IntSeq { from, to, step, ... } => (from, to, step)
              | ChrSeq { from, to, step } => (from, to, step)
        val count = seqCount sq
        val dir = if to >= from then step else ~step
        fun show v =
            case sq of
                ChrSeq _ => String.str (Char.chr v)
              | IntSeq { width, ... } =>
                  let
                    val digits = Int.toString (Int.abs v)
                    val sign = if v < 0 then "-" else ""
                    val pad = width - String.size sign - String.size digits
                  in
                    sign ^ (if pad > 0
                            then CharVector.tabulate (pad, fn _ => #"0") else "")
                    ^ digits
                  end
        (* last term first, so the list comes out in order *)
        fun go (k, acc) =
            if k < 0 then acc else go (k - 1, Leaf (show (from + k * dir)) :: acc)
      in go (count - 1, []) end

  (* Pass 1. kind: for '{' 1 = comma group, 2 = sequence; for ',' and '}'
     1 = belongs to a comma group; 0 = ordinary character. close: for a
     sequence '{', the index of its '}'. *)
  fun braceKinds s =
      let
        val n = String.size s
        val kind = Array.array (n, 0)
        val close = Array.array (n, ~1)
        fun at i = String.sub (s, i)
        (* skip "${ ... }" : to just after the next unquoted '}' *)
        fun skipParam i =
            if i >= n then n
            else if at i = #"\\" then skipParam (i + 2)
            else if at i = #"}" then i + 1
            else skipParam (i + 1)
        fun go (i, stack) =
            if i >= n then ()
            else
              case at i of
                  #"\\" => go (i + 2, stack)
                | #"$" =>
                    if i + 1 < n andalso at (i + 1) = #"{"
                    then go (skipParam (i + 2), stack)
                    else go (i + 1, stack)
                | #"{" => go (i + 1, (i, []) :: stack)
                | #"," =>
                    (case stack of
                         (ob, commas) :: rest => go (i + 1, (ob, i :: commas) :: rest)
                       | [] => go (i + 1, stack))
                | #"}" =>
                    (case stack of
                         (ob, commas) :: rest =>
                           ((case commas of
                                 [] =>
                                   if Option.isSome (parseSeq (s, ob, i))
                                   then (Array.update (kind, ob, 2);
                                         Array.update (close, ob, i))
                                   else ()
                               | _ =>
                                   (Array.update (kind, ob, 1);
                                    Array.update (kind, i, 1);
                                    List.app (fn k => Array.update (kind, k, 1))
                                             commas));
                            go (i + 1, rest))
                       | [] => go (i + 1, stack))
                | _ => go (i + 1, stack)
      in
        go (0, []); (kind, close)
      end

  fun revMap f xs =
      let fun go ([], acc) = acc | go (x :: r, acc) = go (r, f x :: acc)
      in go (xs, []) end

  fun expandRopes (s, kind, close) =
      let
        val n = String.size s
        fun flush (lit, i, cur) =
            if lit = i then cur
            else
              let val t = Leaf (String.substring (s, lit, i - lit))
              in List.rev (revMap (fn r => cat (r, t)) cur) end
        (* lit: start of the pending literal run; cur: the strings of the
           alternative being read; alts: finished alternatives of the open
           group, latest first; stack: the same for the enclosing groups *)
        fun go (i, lit, cur, alts, stack) =
            if i >= n then flush (lit, i, cur)
            else
              case (Array.sub (kind, i), String.sub (s, i)) of
                  (0, _) => go (i + 1, lit, cur, alts, stack)
                | (2, _) =>
                    let
                      val c = Array.sub (close, i)
                      val terms = case parseSeq (s, i, c) of
                                      SOME sq => seqTerms sq
                                    | NONE => [Leaf ""]
                    in
                      go (c + 1, c + 1, product (flush (lit, i, cur), terms),
                          alts, stack)
                    end
                | (_, #"{") =>
                    go (i + 1, i + 1, [Leaf ""], [],
                        (flush (lit, i, cur), alts) :: stack)
                | (_, #",") =>
                    go (i + 1, i + 1, [Leaf ""], flush (lit, i, cur) :: alts, stack)
                | _ =>
                    (case stack of
                         (outer, outerAlts) :: rest =>
                           go (i + 1, i + 1,
                               product (outer,
                                        List.concat
                                          (List.rev (flush (lit, i, cur) :: alts))),
                               outerAlts, rest)
                       | [] => go (i + 1, lit, cur, alts, stack))
      in
        go (0, 0, [Leaf ""], [], [])
      end

  fun expandBraces s =
      let val (kind, close) = braceKinds s
      in List.rev (revMap flatten (expandRopes (s, kind, close))) end

  (* The number of strings expandBraces would return, or NONE if it is more
     than [limit]. Same walk as expandRopes, on counts. *)
  fun countWithin (limit, s, kind, close) =
      let
        val n = String.size s
        exception Over
        fun mul (a, b) = if b > limit div a then raise Over else a * b
        fun add (a, b) = if b > limit - a then raise Over else a + b
        fun go (i, cur, alts, stack) =
            if i >= n then cur
            else
              case (Array.sub (kind, i), String.sub (s, i)) of
                  (0, _) => go (i + 1, cur, alts, stack)
                | (2, _) =>
                    let
                      val c = Array.sub (close, i)
                      val k = case parseSeq (s, i, c) of
                                  SOME sq => seqCount sq
                                | NONE => 1
                    in
                      go (c + 1, mul (cur, k), alts, stack)
                    end
                | (_, #"{") => go (i + 1, 1, 0, (cur, alts) :: stack)
                | (_, #",") => go (i + 1, 1, add (alts, cur), stack)
                | _ =>
                    (case stack of
                         (outer, outerAlts) :: rest =>
                           go (i + 1, mul (outer, add (alts, cur)), outerAlts, rest)
                       | [] => go (i + 1, cur, alts, stack))
      in
        if limit < 1 then NONE
        else SOME (go (0, 1, 0, [])) handle Over => NONE
      end

  fun expandBracesAtMost limit s =
      let val (kind, close) = braceKinds s
      in
        case countWithin (limit, s, kind, close) of
            NONE => NONE
          | SOME _ =>
              SOME (List.rev (revMap flatten (expandRopes (s, kind, close))))
      end
end
