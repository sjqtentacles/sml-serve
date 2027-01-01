(* negotiate.sml -- RFC 9110 proactive content negotiation. *)

structure Negotiate :> NEGOTIATE =
struct
  type entry = { value : string, q : real }

  fun lower s = String.map Char.toLower s

  fun trim s =
    Substring.string (Substring.dropr Char.isSpace
                        (Substring.dropl Char.isSpace (Substring.full s)))

  (* Split on `sep`, except inside a quoted-string (RFC 9110 5.6.4), where a
     backslash also escapes the next character. An unterminated quote runs to
     the end of the input. *)
  fun splitTop sep s =
    let
      val n = String.size s
      fun piece (start, i) = String.substring (s, start, i - start)
      fun loop (i, start, quoted, acc) =
        if i >= n then List.rev (piece (start, n) :: acc)
        else
          let val c = String.sub (s, i)
          in
            if quoted andalso c = #"\\"
            then loop (Int.min (i + 2, n), start, true, acc)
            else if c = #"\"" then loop (i + 1, start, not quoted, acc)
            else if c = sep andalso not quoted
            then loop (i + 1, i + 1, false, piece (start, i) :: acc)
            else loop (i + 1, start, quoted, acc)
          end
    in
      loop (0, 0, false, [])
    end

  (* parse a real in [0,1]; tolerate "1", "0.5", ".7" *)
  fun parseQ s =
    case Real.fromString s of
        SOME r => if r < 0.0 then 0.0 else if r > 1.0 then 1.0 else r
      | NONE => 1.0

  (* split "token;q=0.5;other=x" into (token, q) ignoring other params *)
  fun parseEntry raw =
    let
      val parts = List.map trim (splitTop #";" raw)
    in
      case parts of
          [] => NONE
        | (tok :: params) =>
            if tok = "" then NONE
            else
              let
                fun findQ [] = 1.0
                  | findQ (p :: ps) =
                      let
                        val p' = lower p
                      in
                        if String.isPrefix "q=" p'
                        then parseQ (String.extract (p', 2, NONE))
                        else findQ ps
                      end
              in
                SOME { value = lower tok, q = findQ params }
              end
    end

  fun parse header =
    List.mapPartial parseEntry
      (List.filter (fn s => trim s <> "")
        (splitTop #"," header))

  (* The q of the most specific entry that matches `offer`, or NONE if none
     match. `specificity (accepted, offer)` is NONE when the entry does not
     cover the offer, otherwise a rank (higher is more specific); entries of
     equal rank give the highest q. *)
  fun scoreFor specificity entries offer =
    let
      val offer = lower offer
      fun loop ([], best) = Option.map #2 best
        | loop ((e : entry) :: es, best) =
            loop (es,
                  case (specificity (#value e, offer), best) of
                      (NONE, _) => best
                    | (SOME k, NONE) => SOME (k, #q e)
                    | (SOME k, SOME (k', q')) =>
                        if k > k' then SOME (k, #q e)
                        else if k < k' then best
                        else SOME (k, Real.max (q', #q e)))
    in
      loop (entries, NONE)
    end

  fun bestBy specificity entries offers =
    let
      (* keep server offer order; pick the offer with the highest score *)
      fun loop ([], bestOffer, _) = bestOffer
        | loop (off :: offs, bestOffer, bestScore) =
            (case scoreFor specificity entries off of
                 NONE => loop (offs, bestOffer, bestScore)
               | SOME q =>
                   if q <= 0.0 then loop (offs, bestOffer, bestScore)
                   else if q > bestScore
                   then loop (offs, SOME off, q)
                   else loop (offs, bestOffer, bestScore))
    in
      loop (offers, NONE, ~1.0)
    end

  (* the caller's predicate carries no ranking, so every match ranks equally *)
  fun best { matches } =
    bestBy (fn p => if matches p then SOME 0 else NONE)

  (* No header, or one with no list elements: no preference. *)
  fun firstOffer [] = NONE
    | firstOffer (o0 :: _) = SOME o0

  (* media-type matching: accepted "*/*" matches anything; "type/*" matches
     same type; otherwise exact essence match. *)
  fun mediaSpecificity (accepted, offer) =
    if accepted = "*/*" then SOME 0
    else if accepted = offer then SOME 2
    else if String.isSuffix "/*" accepted
            andalso String.isPrefix
                      (String.substring (accepted, 0, String.size accepted - 1))
                      offer
    then SOME 1
    else NONE

  fun acceptMedia { header, offers } =
    case parse header of
        [] => firstOffer offers
      | entries => bestBy mediaSpecificity entries offers

  (* "*" covers only the codings that are not listed explicitly *)
  fun encodingSpecificity (accepted, offer) =
    if accepted = offer then SOME 1
    else if accepted = "*" then SOME 0
    else NONE

  (* A field value that lists no codings leaves only identity. *)
  fun presentEncoding { header, offers } =
    let
      val entries = parse header
    in
      case bestBy encodingSpecificity entries offers of
          SOME off => SOME off
        | NONE =>
            (* identity is acceptable unless an entry covers it; one that does
               and was not chosen above has q=0 *)
            (case scoreFor encodingSpecificity entries "identity" of
                 SOME _ => NONE
               | NONE => List.find (fn off => lower off = "identity") offers)
    end

  fun acceptEncodingOpt { header = NONE, offers } = firstOffer offers
    | acceptEncodingOpt { header = SOME h, offers } =
        presentEncoding { header = h, offers = offers }

  (* a plain string cannot say "absent", so a blank one means that *)
  fun acceptEncoding { header, offers } =
    acceptEncodingOpt { header = if trim header = "" then NONE else SOME header
                      , offers = offers }

  (* language: accepted prefix matches offer ("en" matches "en-us"); the
     longest matching range wins, and "*" ranks below every other range *)
  fun languageSpecificity (accepted, offer) =
    if accepted = "*" then SOME 0
    else if accepted = offer orelse String.isPrefix (accepted ^ "-") offer
    then SOME (String.size accepted)
    else NONE

  fun acceptLanguage { header, offers } =
    case parse header of
        [] => firstOffer offers
      | entries => bestBy languageSpecificity entries offers

  (* ================= Additions. Nothing above is changed. ================= *)

  fun acceptMediaOpt { header = NONE, offers } = firstOffer offers
    | acceptMediaOpt { header = SOME h, offers } =
        acceptMedia { header = h, offers = offers }

  fun acceptLanguageOpt { header = NONE, offers } = firstOffer offers
    | acceptLanguageOpt { header = SOME h, offers } =
        acceptLanguage { header = h, offers = offers }

  (* ---- q-values as integers (thousandths) ---- *)

  fun digitVal c = Char.ord c - 48

  (* qvalue = ( "0" [ "." 0*3DIGIT ] ) / ( "1" [ "." 0*3("0") ] )
     RFC 9110 12.4.2 *)
  fun strictQ s =
    let
      val n = String.size s
    in
      if n < 1 orelse n > 5 then NONE
      else
        let
          val c0 = String.sub (s, 0)
          fun frac (i, scale, acc) =
            if i >= n then SOME acc
            else
              let val c = String.sub (s, i)
              in
                if Char.isDigit c
                then frac (i + 1, scale div 10, acc + digitVal c * scale)
                else NONE
              end
        in
          if c0 <> #"0" andalso c0 <> #"1" then NONE
          else if n = 1 then SOME (digitVal c0 * 1000)
          else if String.sub (s, 1) <> #"." then NONE
          else
            case frac (2, 100, 0) of
                NONE => NONE
              | SOME f =>
                  if c0 = #"0" then SOME f
                  else if f = 0 then SOME 1000
                  else NONE
        end
    end

  (* Tolerant weight for parseMedia: DIGIT* [ "." DIGIT* ] with at least one
     digit. Decimals after the third are cut; 1 or more counts as 1. Only the
     digits are inspected, so no length of input can overflow. *)
  fun lenientQ s =
    let
      val n = String.size s
      (* integer part: is any digit nonzero? *)
      fun intPart (i, seen, nonzero) =
        if i < n andalso Char.isDigit (String.sub (s, i))
        then intPart (i + 1, true, nonzero orelse String.sub (s, i) <> #"0")
        else (i, seen, nonzero)
      fun fracPart (i, seen, scale, acc) =
        if i < n andalso Char.isDigit (String.sub (s, i))
        then fracPart (i + 1, true, scale div 10,
                       acc + digitVal (String.sub (s, i)) * scale)
        else (i, seen, acc)
      val (i, seenInt, big) = intPart (0, false, false)
    in
      if i >= n
      then if seenInt then SOME (if big then 1000 else 0) else NONE
      else if String.sub (s, i) <> #"." then NONE
      else
        let
          val (j, seenFrac, f) = fracPart (i + 1, false, 100, 0)
        in
          if j < n orelse not (seenInt orelse seenFrac) then NONE
          else SOME (if big then 1000 else f)
        end
    end

  fun fromMilli m = Real.fromInt m / 1000.0

  fun qMilli ({ q, ... } : entry) =
    if Real.isNan q orelse q <= 0.0 then 0
    else if q >= 1.0 then 1000
    else
      (* Nearest thousandth, a half going up. Not Real.round: MLton rounds a
         tie to even and Poly/ML away from zero. x - f is exact here. *)
      let
        val x = q * 1000.0
        val f = Real.floor x
      in
        if x - Real.fromInt f >= 0.5 then f + 1 else f
      end

  val parseQ = strictQ

  (* ---- strict parsing ---- *)

  fun isOws c = c = #" " orelse c = #"\t"

  fun trimOws s =
    Substring.string (Substring.dropr isOws
                        (Substring.dropl isOws (Substring.full s)))

  (* tchar, RFC 9110 5.6.2 *)
  fun isTchar c =
    (c >= #"a" andalso c <= #"z") orelse (c >= #"A" andalso c <= #"Z")
    orelse (c >= #"0" andalso c <= #"9")
    orelse Char.contains "!#$%&'*+-.^_`|~" c

  fun isToken s = s <> "" andalso CharVector.all isTchar s

  (* quoted-string = DQUOTE *( qdtext / quoted-pair ) DQUOTE, RFC 9110 5.6.4.
     Inside, a character is fine when it is a tab or is neither a control
     character nor DEL; a backslash must be followed by such a character. *)
  fun isQuotedString s =
    let
      val n = String.size s
      fun textChar c =
        c = #"\t" orelse (Char.ord c >= 32 andalso Char.ord c <> 127)
      fun loop i =
        if i >= n - 1 then i = n - 1
        else
          let val c = String.sub (s, i)
          in
            if c = #"\\"
            then i + 1 < n - 1 andalso textChar (String.sub (s, i + 1))
                 andalso loop (i + 2)
            else c <> #"\"" andalso textChar c andalso loop (i + 1)
          end
    in
      n >= 2 andalso String.sub (s, 0) = #"\""
      andalso String.sub (s, n - 1) = #"\"" andalso loop 1
    end

  (* token, or token "/" token *)
  fun isListValue v =
    let
      val (a, b) = Substring.splitl (fn c => c <> #"/") (Substring.full v)
    in
      isToken (Substring.string a)
      andalso (Substring.isEmpty b
               orelse isToken (Substring.string (Substring.triml 1 b)))
    end

  (* "name=value" at the first "=", or NONE without one *)
  fun splitParam p =
    let
      val (a, b) = Substring.splitl (fn c => c <> #"=") (Substring.full p)
    in
      if Substring.isEmpty b then NONE
      else SOME (Substring.string a, Substring.string (Substring.triml 1 b))
    end

  fun strictEntry raw =
    case List.map trimOws (splitTop #";" raw) of
        [] => NONE
      | v :: params =>
          if not (isListValue v) then NONE
          else
            let
              fun loop ([], q) =
                    SOME { value = lower v, q = fromMilli (Option.getOpt (q, 1000)) }
                | loop (p :: ps, q) =
                    (case splitParam p of
                         NONE => NONE
                       | SOME (name, value) =>
                           if not (isToken name) then NONE
                           else if lower name = "q"
                           then (case (q, strictQ value) of
                                     (NONE, SOME m) => loop (ps, SOME m)
                                   | _ => NONE)
                           else if isToken value orelse isQuotedString value
                           then loop (ps, q)
                           else NONE)
            in
              loop (params, NONE)
            end

  fun parseStrict header =
    let
      fun loop ([], acc) = SOME (List.rev acc)
        | loop (raw :: rest, acc) =
            if trimOws raw = "" then loop (rest, acc)
            else
              (case strictEntry raw of
                   NONE => NONE
                 | SOME e => loop (rest, e :: acc))
    in
      loop (splitTop #"," header, [])
    end

  (* ---- serialisation ---- *)

  fun milliToString m =
    if m >= 1000 then "1"
    else if m <= 0 then "0"
    else
      "0." ^ Substring.string
               (Substring.dropr (fn c => c = #"0")
                  (Substring.full (StringCvt.padLeft #"0" 3 (Int.toString m))))

  fun entryToString (e : entry) =
    let val m = qMilli e
    in if m = 1000 then #value e else #value e ^ ";q=" ^ milliToString m
    end

  fun toString es = String.concatWith ", " (List.map entryToString es)

  (* ---- stable sorting, ranking ---- *)

  (* Bottom-up merge sort. `precedes (y, x)` says y must come strictly before
     x; an element of the left run wins otherwise, which keeps it stable.
     Every loop is tail recursive. *)
  fun sortStable precedes xs =
    let
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (xs as x :: xt, ys as y :: yt, acc) =
            if precedes (y, x) then merge (xs, yt, y :: acc)
            else merge (xt, ys, x :: acc)
      fun pairs ([], acc) = List.rev acc
        | pairs ([r], acc) = List.rev (r :: acc)
        | pairs (a :: b :: rest, acc) = pairs (rest, merge (a, b, []) :: acc)
      fun loop [] = []
        | loop [r] = r
        | loop rs = loop (pairs (rs, []))
      fun singles ([], acc) = List.rev acc
        | singles (x :: rest, acc) = singles (rest, [x] :: acc)
    in
      loop (singles (xs, []))
    end

  fun sortByQ (es : entry list) =
    let
      fun key (e : entry) = if Real.isNan (#q e) then 0.0 else #q e
    in
      sortStable (fn (y, x) => key y > key x) es
    end

  fun sortPairs (ps : (string * real) list) =
    sortStable (fn ((_, qy), (_, qx)) => qy > qx) ps

  fun allOffers offers =
    let
      fun loop ([], acc) = List.rev acc
        | loop (off :: rest, acc) = loop (rest, (off, 1.0) :: acc)
    in
      loop (offers, [])
    end

  (* the offers bestBy could choose, with the score it gives them *)
  fun scored specificity entries offers =
    let
      fun loop ([], acc) = List.rev acc
        | loop (off :: rest, acc) =
            (case scoreFor specificity entries off of
                 NONE => loop (rest, acc)
               | SOME q =>
                   if q > 0.0 then loop (rest, (off, q) :: acc)
                   else loop (rest, acc))
    in
      loop (offers, [])
    end

  fun rankBy specificity entries offers =
    sortPairs (scored specificity entries offers)

  fun rankMedia { header = NONE, offers } = allOffers offers
    | rankMedia { header = SOME h, offers } =
        (case parse h of
             [] => allOffers offers
           | entries => rankBy mediaSpecificity entries offers)

  fun rankLanguage { header = NONE, offers } = allOffers offers
    | rankLanguage { header = SOME h, offers } =
        (case parse h of
             [] => allOffers offers
           | entries => rankBy languageSpecificity entries offers)

  (* the weight reported for an identity offer no entry covers: 0.001, or the
     lowest ranked q when that is smaller, so that the list stays in
     descending q *)
  val implicitIdentityQ = 0.001

  fun rankEncoding { header = NONE, offers } = allOffers offers
    | rankEncoding { header = SOME h, offers } =
        let
          val entries = parse h
          val ranked = rankBy encodingSpecificity entries offers
        in
          case scoreFor encodingSpecificity entries "identity" of
              SOME _ => ranked
            | NONE =>
                let
                  val nominal =
                    List.foldl (fn ((_, q), m) => Real.min (q, m))
                      implicitIdentityQ ranked
                  fun loop ([], acc) = List.rev acc
                    | loop (off :: rest, acc) =
                        if lower off = "identity"
                        then loop (rest, (off, nominal) :: acc)
                        else loop (rest, acc)
                in
                  ranked @ loop (offers, [])
                end
        end

  (* ---- media ranges with parameters ---- *)

  type media_range =
    { typ : string, subtype : string, params : (string * string) list, q : real }

  (* the value of a parameter: a quoted-string loses its quotes and the
     backslashes of its quoted-pairs (an unclosed one runs to the end);
     anything else is taken as written *)
  fun unquote v =
    let
      val n = String.size v
      fun loop (i, acc) =
        if i >= n then String.implode (List.rev acc)
        else
          let val c = String.sub (v, i)
          in
            if c = #"\"" then String.implode (List.rev acc)
            else if c = #"\\" andalso i + 1 < n
            then loop (i + 2, String.sub (v, i + 1) :: acc)
            else loop (i + 1, c :: acc)
          end
    in
      if n > 0 andalso String.sub (v, 0) = #"\"" then loop (1, []) else v
    end

  (* "a/b" into lowercased ("a", "b"); no "/" gives (all, "") *)
  fun splitEssence s =
    let
      val (a, b) = Substring.splitl (fn c => c <> #"/") (Substring.full s)
    in
      ( lower (Substring.string a)
      , if Substring.isEmpty b then ""
        else lower (Substring.string (Substring.triml 1 b)) )
    end

  (* One list element into (type, subtype, params before q, q in
     thousandths). `weighted` is false for an offer, where q is an ordinary
     parameter. NONE drops the element. *)
  fun mediaElement weighted raw =
    case List.map trim (splitTop #";" raw) of
        [] => NONE
      | essence :: rest =>
          let
            val (typ, subtype) =
              if weighted andalso essence = "*" then ("*", "*")
              else splitEssence essence
            fun loop ([], acc) = SOME (typ, subtype, List.rev acc, 1000)
              | loop (p :: ps, acc) =
                  (case splitParam p of
                       NONE => loop (ps, acc)
                     | SOME (name, value) =>
                         let
                           val name = lower (trim name)
                           val value = trim value
                         in
                           if weighted andalso name = "q"
                           then (case lenientQ value of
                                     NONE => NONE
                                   | SOME m =>
                                       SOME (typ, subtype, List.rev acc, m))
                           else if name = "" then loop (ps, acc)
                           else loop (ps, (name, unquote value) :: acc)
                         end)
          in
            if weighted
               andalso (not (isToken typ) orelse not (isToken subtype)
                        orelse (typ = "*" andalso subtype <> "*"))
            then NONE
            else loop (rest, [])
          end

  fun parseMediaMilli header =
    let
      fun loop ([], acc) = List.rev acc
        | loop (raw :: rest, acc) =
            (case mediaElement true raw of
                 NONE => loop (rest, acc)
               | SOME r => loop (rest, r :: acc))
    in
      loop (splitTop #"," header, [])
    end

  fun parseMedia header : media_range list =
    List.map (fn (typ, subtype, params, m) =>
                { typ = typ, subtype = subtype, params = params
                , q = fromMilli m })
      (parseMediaMilli header)

  (* an offer: type, subtype, parameters with lowercased values *)
  fun parseOffer offer =
    case mediaElement false offer of
        NONE => ("", "", [])
      | SOME (typ, subtype, params, _) =>
          (typ, subtype, List.map (fn (n, v) => (n, lower v)) params)

  fun rangeSpecificity (typ, subtype, params) (otyp, osub, oparams) =
    let
      fun onOffer (n, v) =
        let val v = lower v
        in List.exists (fn (n', v') => n = n' andalso v = v') oparams
        end
      val base =
        if typ = "*" then (if subtype = "*" then SOME 0 else NONE)
        else if typ <> otyp then NONE
        else if subtype = "*" then SOME 1
        else if subtype = osub then SOME 2
        else NONE
    in
      case base of
          NONE => NONE
        | SOME k =>
            if not (List.all onOffer params) then NONE
            else if k = 2 then SOME (2 + List.length params)
            else SOME k
    end

  (* exported under this name; the string-pair function above stays the one
     acceptMedia uses *)
  val mediaSpecificity =
    fn ({ typ, subtype, params, q = _ } : media_range, offer) =>
      rangeSpecificity (typ, subtype, params) (parseOffer offer)

  (* thousandths of the most specific range covering the offer *)
  fun mediaScore ranges offer =
    let
      val parsed = parseOffer offer
      fun loop ([], best) = Option.map #2 best
        | loop ((typ, subtype, params, m) :: rs, best) =
            loop (rs,
                  case (rangeSpecificity (typ, subtype, params) parsed, best) of
                      (NONE, _) => best
                    | (SOME k, NONE) => SOME (k, m)
                    | (SOME k, SOME (k', m')) =>
                        if k > k' then SOME (k, m)
                        else if k < k' then best
                        else SOME (k, Int.max (m, m')))
    in
      loop (ranges, NONE)
    end

  fun acceptMediaParams { header = NONE, offers } = firstOffer offers
    | acceptMediaParams { header = SOME h, offers } =
        (case parseMediaMilli h of
             [] => firstOffer offers
           | ranges =>
               let
                 fun loop ([], bestOffer, _) = bestOffer
                   | loop (off :: offs, bestOffer, bestM) =
                       (case mediaScore ranges off of
                            NONE => loop (offs, bestOffer, bestM)
                          | SOME m =>
                              if m > bestM then loop (offs, SOME off, m)
                              else loop (offs, bestOffer, bestM))
               in
                 loop (offers, NONE, 0)
               end)

  fun rankMediaParams { header = NONE, offers } = allOffers offers
    | rankMediaParams { header = SOME h, offers } =
        (case parseMediaMilli h of
             [] => allOffers offers
           | ranges =>
               let
                 fun loop ([], acc) = List.rev acc
                   | loop (off :: offs, acc) =
                       (case mediaScore ranges off of
                            NONE => loop (offs, acc)
                          | SOME m =>
                              if m > 0 then loop (offs, (off, m) :: acc)
                              else loop (offs, acc))
                 val sorted =
                   sortStable (fn ((_, my : int), (_, mx)) => my > mx)
                     (loop (offers, []))
               in
                 List.map (fn (off, m) => (off, fromMilli m)) sorted
               end)

  (* exported last so that the internal uses above keep the curried form *)
  val bestBy = fn { specificity } => bestBy specificity
end

(* RFC 4647 language-range matching. *)
structure LangRange :> LANG_RANGE =
struct
  fun lower s = String.map Char.toLower s

  fun subtags s = String.fields (fn c => c = #"-") s

  fun basicLower (range, tag) =
    range <> ""
    andalso (range = "*" orelse range = tag orelse String.isPrefix (range ^ "-") tag)

  fun matchesBasic (range, tag) = basicLower (lower range, lower tag)

  (* RFC 4647 3.3.2, on lowercased subtag lists *)
  fun extendedSubtags (r0 :: rs, t0 :: ts) =
        let
          fun go ([], _) = true
            | go ("*" :: rt, ts) = go (rt, ts)
            | go (_, []) = false
            | go (rs as r :: rt, t :: tt) =
                if r = t then go (rt, tt)
                else if String.size t = 1 then false
                else go (rs, tt)
        in
          r0 <> "" andalso (r0 = "*" orelse r0 = t0) andalso go (rs, ts)
        end
    | extendedSubtags _ = false

  fun matchesExtended (range, tag) =
    extendedSubtags (subtags (lower range), subtags (lower tag))

  (* `prepare` turns a lowercased tag into what `matches` wants, once per tag *)
  fun filterWith (prepareRange, prepareTag, matches) ranges tags =
    let
      val written = Vector.fromList tags
      val prepared = Vector.map (prepareTag o lower) written
      val n = Vector.length written
      val taken = Array.array (n, false)
      fun perRange (range, acc) =
        let
          val r = prepareRange (lower range)
          fun loop (i, acc) =
            if i >= n then acc
            else if not (Array.sub (taken, i))
                    andalso matches (r, Vector.sub (prepared, i))
            then ( Array.update (taken, i, true)
                 ; loop (i + 1, Vector.sub (written, i) :: acc) )
            else loop (i + 1, acc)
        in
          loop (0, acc)
        end
    in
      List.rev (List.foldl perRange [] ranges)
    end

  fun filterBasic ranges tags =
    filterWith (fn r => r, fn t => t, basicLower) ranges tags

  fun filterExtended ranges tags =
    filterWith (subtags, subtags, extendedSubtags) ranges tags

  (* The end of the next truncation of r[0..e): drop the last subtag, then any
     single-character subtags now at the end. 0 when nothing is left. *)
  fun truncateEnd (r, e) =
    let
      fun dash j = if j < 0 then 0 else if String.sub (r, j) = #"-" then j else dash (j - 1)
      fun singles e =
        if e = 1 then 0
        else if e >= 2 andalso String.sub (r, e - 2) = #"-" then singles (e - 2)
        else e
    in
      singles (dash (e - 1))
    end

  fun truncations range =
    let
      val r = lower range
      fun loop (e, acc) =
        if e <= 0 then List.rev acc
        else loop (truncateEnd (r, e), String.substring (r, 0, e) :: acc)
    in
      loop (String.size r, [])
    end

  (* stable bottom-up merge sort; see Negotiate *)
  fun sortStable precedes xs =
    let
      fun merge ([], ys, acc) = List.revAppend (acc, ys)
        | merge (xs, [], acc) = List.revAppend (acc, xs)
        | merge (xs as x :: xt, ys as y :: yt, acc) =
            if precedes (y, x) then merge (xs, yt, y :: acc)
            else merge (xt, ys, x :: acc)
      fun pairs ([], acc) = List.rev acc
        | pairs ([r], acc) = List.rev (r :: acc)
        | pairs (a :: b :: rest, acc) = pairs (rest, merge (a, b, []) :: acc)
      fun loop [] = []
        | loop [r] = r
        | loop rs = loop (pairs (rs, []))
      fun singles ([], acc) = List.rev acc
        | singles (x :: rest, acc) = singles (rest, [x] :: acc)
    in
      loop (singles (xs, []))
    end

  fun lookup { ranges, tags, default } =
    let
      val written = Vector.fromList tags
      val n = Vector.length written
      (* (lowercased tag, position), sorted by tag; stability keeps the
         earliest position first among equal tags *)
      val index =
        Vector.fromList
          (sortStable (fn ((a, _), (b, _)) => String.< (a, b))
             (Vector.foldri (fn (i, t, acc) => (lower t, i) :: acc) [] written))
      val longest = Vector.foldl (fn ((t, _), m) => Int.max (m, String.size t)) 0 index
      (* hasLen[e]: some tag is e characters long. A truncation of any other
         length cannot equal a tag, so it is never cut out or searched for;
         without this one long range against one long tag is quadratic. *)
      val hasLen = Array.array (longest + 1, false)
      val () = Vector.app (fn (t, _) => Array.update (hasLen, String.size t, true)) index
      (* leftmost index entry equal to key *)
      fun find key =
        let
          fun bs (lo, hi) =
            if lo >= hi then lo
            else
              let val mid = lo + (hi - lo) div 2
              in
                if String.< (#1 (Vector.sub (index, mid)), key)
                then bs (mid + 1, hi)
                else bs (lo, mid)
              end
          val i = bs (0, n)
        in
          if i < n andalso #1 (Vector.sub (index, i)) = key
          then SOME (Vector.sub (written, #2 (Vector.sub (index, i))))
          else NONE
        end
      fun tryRange r =
        let
          fun loop e =
            if e <= 0 then NONE
            else if e > longest orelse not (Array.sub (hasLen, e))
            then loop (truncateEnd (r, e))
            else
              (case find (String.substring (r, 0, e)) of
                   SOME t => SOME t
                 | NONE => loop (truncateEnd (r, e)))
        in
          if r = "*" then NONE else loop (String.size r)
        end
      fun perRange [] = default
        | perRange (range :: rest) =
            (case tryRange (lower range) of
                 SOME t => SOME t
               | NONE => perRange rest)
    in
      if n = 0 then default else perRange ranges
    end

  fun acceptLanguageLookup { header = NONE, offers = _, default } = default
    | acceptLanguageLookup { header = SOME h, offers, default } =
        let
          val wanted =
            List.filter (fn (e : Negotiate.entry) => #q e > 0.0) (Negotiate.parse h)
        in
          lookup { ranges = List.map #value (Negotiate.sortByQ wanted)
                 , tags = offers, default = default }
        end
end
