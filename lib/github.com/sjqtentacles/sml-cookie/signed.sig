(* signed.sig

   Signed cookies: cookie values that carry an HMAC so the server can detect
   tampering. The value stored in the cookie is "b64url(value).b64url(mac)",
   where the MAC is HMAC-SHA256 over "b64url(name).b64url(value)"; reading it
   back verifies the MAC and returns the original value only if the token is
   exactly the one issued for that cookie name.

   Use a key that signs nothing else. In particular `Token.sign` with the same
   key over a user-chosen value yields a MAC that is valid for a cookie.

   Built on sml-crypto (HMAC-SHA256) and sml-codec (Base64). *)

signature SIGNED_COOKIE =
sig
  (* Build a Set-Cookie whose value is signed with `key`. *)
  val sign : { key : string, name : string, value : string } -> Cookie.set_cookie

  (* Given the request cookie pairs, read a signed cookie by name, verifying
     the signature. NONE if absent, tampered or signed for another name. *)
  val read : { key : string, name : string }
             -> (string * string) list -> string option
end
