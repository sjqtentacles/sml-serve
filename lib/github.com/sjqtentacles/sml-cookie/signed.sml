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
end
