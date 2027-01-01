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

  (* ===================================================================
     Additions: key rotation and signed cookies that expire. Time is always
     an argument (seconds since 1970-01-01T00:00:00Z); nothing here reads a
     clock.

     `read` above looks only at the first cookie with the requested name.
     A request can carry several cookies of one name, and whoever can plant
     a cookie for a parent domain or another path can put a worthless one
     in front of the genuine one. The readers below therefore try every
     pair with the requested name, in order, and return the first that
     verifies. The cost is one HMAC per candidate and key.
     =================================================================== *)

  (* Like `read`, but tries every pair with the name and every key in
     `keys`, and returns the first value that verifies (pairs in order, and
     for each pair the keys in order). For key rotation, sign with the
     newest key and list the retired keys after it. `readAny {keys = [k],
     name = n}` is `read` without the first-pair limitation. *)
  val readAny : { keys : string list, name : string }
                -> (string * string) list -> string option

  (* A signed cookie that carries its own expiry time. The cookie value is
     "b64url(value).E.b64url(mac)", where E is `expiresAt` in decimal (with
     a leading `-` when negative) and the MAC is HMAC-SHA256 over
     "b64url(name).b64url(value).E". The expiry is therefore covered by the
     MAC and cannot be extended by the client; it is not the cookie's
     Expires attribute, which the client controls (add that with
     `Cookie.withExpires` or `Cookie.withMaxAge` if the browser should drop
     the cookie too). A token of this kind is never accepted by `read` or
     `readAny`, and a token from `sign` is never accepted by the readers
     below. Raises Cookie.Invalid unless ~10^18 < expiresAt < 10^18. *)
  val signWithExpiry : { key : string, name : string, value : string
                       , expiresAt : LargeInt.int } -> Cookie.set_cookie

  (* The value and expiry time of the first pair with the name that
     verifies, whether or not it has expired. *)
  val readWithExpiry : { key : string, name : string }
                       -> (string * string) list
                       -> (string * LargeInt.int) option

  (* The value of the first pair with the name that verifies and has not
     expired, that is with `now < expiresAt`. *)
  val readFresh : { key : string, name : string, now : LargeInt.int }
                  -> (string * string) list -> string option

  (* `readFresh` over several keys, in the order `readAny` uses. *)
  val readFreshAny : { keys : string list, name : string, now : LargeInt.int }
                     -> (string * string) list -> string option
end
