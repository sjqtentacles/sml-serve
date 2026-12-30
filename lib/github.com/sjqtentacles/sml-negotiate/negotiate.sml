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
end
