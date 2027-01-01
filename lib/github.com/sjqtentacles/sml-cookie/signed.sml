(* signed.sml -- HMAC-signed cookie values via sml-crypto. *)

structure SignedCookie :> SIGNED_COOKIE =
struct
  (* The MAC covers the name as well, so a token cannot be moved to another
     cookie. Both parts are Base64 before they are joined, so no two
     (name, value) pairs give the same MAC input. *)
  fun token { key, name, value } =
    let
      val payload = Base64.encodeUrl value
      val mac = Hmac.hmacSha256 key (Base64.encodeUrl name ^ "." ^ payload)
    in
      payload ^ "." ^ Base64.encodeUrl mac
    end

  fun sign (c as { key = _, name, value = _ }) = Cookie.cookie name (token c)

  (* Comparing whole tokens, not decoded bytes, accepts only the exact string
     that `sign` issued: the Base64 decoder is lenient about padding, alphabet
     and unused bits. *)
  fun verify { key, name } received =
    case String.fields (fn c => c = #".") received of
        [payload, _] =>
          (case Base64.decode payload of
               SOME value =>
                 if Hmac.constantEq received
                      (token { key = key, name = name, value = value })
                 then SOME value else NONE
             | NONE => NONE)
      | _ => NONE

  fun read { key, name } pairs =
    case List.find (fn (k, _) => k = name) pairs of
        NONE => NONE
      | SOME (_, received) => verify { key = key, name = name } received

  (* ===================================================================
     Additions. `read` and `sign` above are unchanged.
     =================================================================== *)

  (* The first `SOME` that `f` gives over the values of the pairs named
     `name`, in order. *)
  fun firstNamed name f pairs =
    case pairs of
        [] => NONE
      | (k, v) :: rest =>
          if k = name
          then (case f v of
                    NONE => firstNamed name f rest
                  | some => some)
          else firstNamed name f rest

  fun firstKey keys f =
    case keys of
        [] => NONE
      | key :: rest =>
          (case f key of
               NONE => firstKey rest f
             | some => some)

  fun readAny { keys, name } pairs =
    firstNamed name
      (fn received =>
         firstKey keys (fn key => verify { key = key, name = name } received))
      pairs

  (* ----- tokens with an expiry time ----- *)
  val expLimit : LargeInt.int = 1000000000000000000

  fun expStr (n : LargeInt.int) =
    String.map (fn #"~" => #"-" | c => c) (LargeInt.toString n)

  (* Three fields where `token` has two, and Base64url has no `.`, so the
     MAC input of one kind is never the MAC input of the other. *)
  fun tokenExp { key, name, value, expiresAt } =
    let
      val payload = Base64.encodeUrl value
      val e = expStr expiresAt
      val mac =
        Hmac.hmacSha256 key (Base64.encodeUrl name ^ "." ^ payload ^ "." ^ e)
    in
      payload ^ "." ^ e ^ "." ^ Base64.encodeUrl mac
    end

  fun signWithExpiry (c as { key = _, name, value = _, expiresAt }) =
    if expiresAt <= ~expLimit orelse expiresAt >= expLimit
    then raise Cookie.Invalid "expiresAt is outside the supported range"
    else Cookie.cookie name (tokenExp c)

  (* An optional `-` and 1 to 18 digits. Anything else is NONE; a
     non-canonical spelling (leading zeros, "-0") parses but then fails the
     whole-token comparison in `verifyExp`. *)
  fun parseExp s =
    let
      val neg = String.isPrefix "-" s
      val digits = if neg then String.extract (s, 1, NONE) else s
      val n = String.size digits
    in
      if n < 1 orelse n > 18 orelse not (CharVector.all Char.isDigit digits)
      then NONE
      else
        let
          val mag =
            CharVector.foldl
              (fn (c, a) => a * 10 + LargeInt.fromInt (Char.ord c - 48))
              (0 : LargeInt.int) digits
        in
          SOME (if neg then ~mag else mag)
        end
    end

  fun verifyExp { key, name } received =
    case String.fields (fn c => c = #".") received of
        [payload, e, _] =>
          (case (Base64.decode payload, parseExp e) of
               (SOME value, SOME expiresAt) =>
                 if Hmac.constantEq received
                      (tokenExp { key = key, name = name, value = value
                                , expiresAt = expiresAt })
                 then SOME (value, expiresAt) else NONE
             | _ => NONE)
      | _ => NONE

  fun readWithExpiry { key, name } pairs =
    firstNamed name (verifyExp { key = key, name = name }) pairs

  fun freshValue now r =
    case r of
        SOME (value, expiresAt : LargeInt.int) =>
          if now < expiresAt then SOME value else NONE
      | NONE => NONE

  fun readFreshAny { keys, name, now } pairs =
    firstNamed name
      (fn received =>
         firstKey keys
           (fn key => freshValue now (verifyExp { key = key, name = name } received)))
      pairs

  fun readFresh { key, name, now } pairs =
    readFreshAny { keys = [key], name = name, now = now } pairs
end
