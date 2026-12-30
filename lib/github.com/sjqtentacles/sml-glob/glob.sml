(* glob.sml

   Implementation of GLOB.

   A pattern compiles to a list of tokens. Matching walks the token list and
   the input characters together; `Star` is handled by backtracking (try to
   match the rest of the pattern at each suffix), which is simple and correct.
   To avoid exponential blow-up on patterns with many stars, consecutive stars
   collapse during compilation and `Star` matching advances greedily with
   backtracking only as needed.

   Matching is anchored: the whole string must be consumed. *)

structure Glob :> GLOB =
struct
  (* A class item is a single char or an inclusive range. *)
  datatype classItem = One of char | Range of char * char

  datatype token =
      Lit of char
    | AnyChar            (* ? *)
    | Star               (* * *)
    | Class of bool * classItem list   (* negated?, items *)

  (* [nocase] patterns match letters in either case *)
  type pattern = { toks : token list, nocase : bool }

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

  fun compileWith nocase s =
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
        { toks = go 0 [], nocase = nocase }
      end

  fun compile s = compileWith false s
  fun caseInsensitive s = compileWith true s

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

  fun matches ({ toks, nocase } : pattern) s =
      matchToks nocase toks (String.explode s)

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

  fun isLiteral ({ toks, nocase } : pattern) = List.all (isLit nocase) toks

  fun literalPrefix ({ toks, nocase } : pattern) =
      let
        fun go (Lit c :: rest) acc =
              if isLit nocase (Lit c) then go rest (c :: acc)
              else String.implode (List.rev acc)
          | go _ acc = String.implode (List.rev acc)
      in go toks [] end

  fun toRegexString ({ toks, nocase } : pattern) =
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
end
