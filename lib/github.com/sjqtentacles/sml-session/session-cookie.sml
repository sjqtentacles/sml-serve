(* session-cookie.sml -- Set-Cookie / Cookie headers for a session value. *)

structure SessionCookie :> SESSION_COOKIE =
struct
  datatype result = datatype Session.result

  type config =
    { name : string
    , path : string
    , domain : string option
    , secure : bool
    , httpOnly : bool
    , sameSite : Cookie.same_site option
    , maxAge : int option }

  val maxBytes = 4096
  val maxAttribute = 1024

  fun default name : config =
    { name = name, path = "/", domain = NONE, secure = true, httpOnly = true
    , sameSite = SOME Cookie.Lax, maxAge = NONE }

  (* RFC 7230 3.2.6 tchar *)
  fun isTokenChar c =
    Char.isAlphaNum c andalso Char.ord c < 128
    orelse Char.contains "!#$%&'*+-.^_`|~" c

  (* RFC 6265 4.1.1 cookie-octet:
     %x21 / %x23-2B / %x2D-3A / %x3C-5B / %x5D-7E *)
  fun isCookieOctet c =
    let val n = Char.ord c
    in
      n = 0x21 orelse (n >= 0x23 andalso n <= 0x2B)
      orelse (n >= 0x2D andalso n <= 0x3A)
      orelse (n >= 0x3C andalso n <= 0x5B)
      orelse (n >= 0x5D andalso n <= 0x7E)
    end

  fun isAttributeChar c = c <> #";" andalso c >= #" " andalso c <> #"\127"

  fun isDomainChar c =
    Char.isAlphaNum c andalso Char.ord c < 128 orelse c = #"." orelse c = #"-"

  fun hasPrefixNoCase prefix s =
    String.size s >= String.size prefix
    andalso String.map Char.toLower (String.substring (s, 0, String.size prefix))
            = String.map Char.toLower prefix

  fun check ({name, path, domain, secure, sameSite, ...} : config) =
    if name = "" then Error "cookie name is empty"
    else if not (CharVector.all isTokenChar name)
    then Error "cookie name is not a token"
    else if String.size path = 0 orelse String.sub (path, 0) <> #"/"
    then Error "cookie path does not start with '/'"
    else if String.size path > maxAttribute
    then Error "cookie path is longer than 1024 bytes"
    else if not (CharVector.all isAttributeChar path)
    then Error "cookie path contains ';' or a control character"
    else if (case domain of
                 SOME d => d = "" orelse not (CharVector.all isDomainChar d)
               | NONE => false)
    then Error "cookie domain is empty or not a host name"
    else if (case domain of SOME d => String.size d > maxAttribute | NONE => false)
    then Error "cookie domain is longer than 1024 bytes"
    else if hasPrefixNoCase "__Host-" name
            andalso not (secure andalso path = "/" andalso not (isSome domain))
    then Error "a __Host- cookie needs Secure, Path=/ and no Domain"
    else if hasPrefixNoCase "__Secure-" name andalso not secure
    then Error "a __Secure- cookie needs Secure"
    else if sameSite = SOME Cookie.None andalso not secure
    then Error "SameSite=None needs Secure"
    else Ok ()

  fun record ({name, path, domain, secure, httpOnly, sameSite, maxAge} : config)
             value : Cookie.set_cookie =
    { name = name, value = value, path = SOME path, domain = domain
    , maxAge = maxAge, expires = NONE, secure = secure, httpOnly = httpOnly
    , sameSite = sameSite }

  fun setCookie (config : config) value =
    case check config of
        Error e => Error e
      | Ok () =>
          if not (CharVector.all isCookieOctet value)
          then Error "cookie value contains a character a cookie cannot hold"
          else if String.size (#name config) + 1 + String.size value > maxBytes
          then Error "cookie name=value is longer than 4096 bytes"
          else Ok (record config value)

  (* `check` and the value test leave nothing for Cookie.build to refuse; the
     handler keeps the promise of never raising all the same. *)
  fun buildText c =
    Ok (Cookie.build c) handle Cookie.Invalid msg => Error msg

  fun setCookieHeader config value =
    case setCookie config value of
        Error e => Error e
      | Ok c => buildText c

  (* IMF-fixdate of time 0, for user agents that ignore Max-Age. *)
  val epochDate = "Thu, 01 Jan 1970 00:00:00 GMT"

  fun clearCookie ({name, path, domain, secure, httpOnly, sameSite, ...} : config)
      : Cookie.set_cookie =
    { name = name, value = "", path = SOME path, domain = domain
    , maxAge = SOME 0, expires = SOME epochDate, secure = secure
    , httpOnly = httpOnly, sameSite = sameSite }

  fun clearCookieHeader config =
    case check config of
        Error e => Error e
      | Ok () => buildText (clearCookie config)

  fun allFromHeader ({name, ...} : config) header =
    List.mapPartial (fn (k, v) => if k = name then SOME v else NONE)
                    (Cookie.parseCookie header)

  fun fromHeader ({name, ...} : config) header =
    Option.map #2 (List.find (fn (k, _) => k = name) (Cookie.parseCookie header))
end
