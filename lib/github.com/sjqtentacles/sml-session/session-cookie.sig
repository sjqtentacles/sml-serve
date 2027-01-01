(* session-cookie.sig

   The HTTP edge of a session: the `Set-Cookie` header that carries a session
   value (an id from `Session.Memory`, or a signed cookie from
   `Session.SignedCookie`) to the browser, and the `Cookie` request header
   that brings it back. Built on sml-cookie, so it is not in sources.mlb:
   include session-cookie.mlb. Pure, like the rest.

   The checks follow RFC 6265 (cookie-name and cookie-value syntax in section
   4.1.1, the 4096-byte minimum every user agent supports in section 6.1) and
   the cookie name prefixes and the Secure requirement of SameSite=None in
   draft-ietf-httpbis-rfc6265bis (sections 4.1.3 and 5.7 there). *)

signature SESSION_COOKIE =
sig
  (* How the session cookie is set. `maxAge` is in seconds; NONE makes a
     cookie that lasts until the browser closes. *)
  type config =
    { name : string
    , path : string
    , domain : string option
    , secure : bool
    , httpOnly : bool
    , sameSite : Cookie.same_site option
    , maxAge : int option }

  (* 4096: the most that `name=value` may take. *)
  val maxBytes : int

  (* `default name`: Path=/, no Domain, Secure, HttpOnly, SameSite=Lax, no
     Max-Age. This passes `check` for any name that is a token, the
     "__Host-" and "__Secure-" names included. *)
  val default : string -> config

  (* `Ok ()` if the configuration can be sent, else `Error` with a sentence
     saying what is wrong. Refused:
       - a name that is empty or not an RFC 7230 token (so no spaces, "=",
         ";", "," or control characters);
       - a path that does not start with "/", or a path or domain longer
         than 1024 bytes or holding ";" or a control character; a domain
         that is empty or holds anything but letters, digits, "." and "-";
       - a name starting "__Host-" without Secure, Path=/ and no Domain;
       - a name starting "__Secure-" without Secure;
       - SameSite=None without Secure.
     The two prefixes are matched without regard to case, as browsers do. *)
  val check : config -> (unit, string) Session.result

  (* `setCookie config value`: the cookie to send. `Error` if `check` fails,
     if `value` holds a character outside RFC 6265's cookie-octet (space,
     double quote, comma, semicolon, backslash, control and non-ASCII bytes:
     ids and signed cookies from `Session` never do), or if `name=value` is
     longer than `maxBytes`, since browsers then drop the cookie silently. *)
  val setCookie : config -> string -> (Cookie.set_cookie, string) Session.result

  (* The same as text: the value of a `Set-Cookie` header. Never raises. *)
  val setCookieHeader : config -> string -> (string, string) Session.result

  (* The cookie that makes a browser forget the session: empty value,
     Max-Age=0 and an Expires date in 1970, with the same name, path, domain
     and flags (a browser only replaces a cookie whose name, path and domain
     match, and prefixed names need their flags). Does not run `check`. *)
  val clearCookie : config -> Cookie.set_cookie

  (* `clearCookie` as header text; `Error` if `check` fails. *)
  val clearCookieHeader : config -> (string, string) Session.result

  (* `fromHeader config header`: the value of the first cookie in a `Cookie`
     request header whose name is exactly the configured one. Names are
     compared byte for byte. *)
  val fromHeader : config -> string -> string option

  (* Every value sent under the configured name, in header order. A browser
     sends more than one when cookies of the same name exist for different
     paths or domains, and a sibling subdomain can plant one on purpose; try
     each value and keep the first that verifies. *)
  val allFromHeader : config -> string -> string list
end
