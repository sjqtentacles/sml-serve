(* middleware.sig

   Composable middleware for the pure HTTP core. A `handler` turns a request
   into a response; a `middleware` wraps a handler to produce a new handler, so
   they stack with ordinary function composition.

   Everything here is pure: the request/response model is sml-http's, and even
   "logging" and "static files" are pure -- logs are accumulated in a mutable
   sink the caller owns, and static files are served from an in-memory map
   rather than the OS, keeping the core deterministic and testable. *)

signature MIDDLEWARE =
sig
  type request = Http.request
  type response = Http.response
  type handler = request -> response
  type middleware = handler -> handler

  (* Apply middlewares left-to-right so the first listed wraps outermost:
     `compose [a, b] h` = `a (b h)`. *)
  val compose : middleware list -> middleware

  (* Catch any exception raised by the inner handler and return `onError`
     applied to it (typically a 500). *)
  val catchErrors : (exn -> response) -> middleware

  (* Reject requests whose body exceeds `max` bytes with a 413 response. *)
  val limitBody : int -> middleware

  (* Append a log line per request to `sink` using `fmt (req, res)`. The sink
     is the caller's ref so tests can inspect it deterministically. A line needs
     a response, so a request whose inner handler raises is not logged: place
     `logTo` outside `catchErrors`, or use `logToWith`. *)
  val logTo : string list ref -> (request * response -> string) -> middleware

  (* Like `logTo`, but when the inner handler raises, append `raised (req, e)`
     and re-raise `e`, so every request leaves a line. *)
  val logToWith : string list ref
                  -> { ok : request * response -> string
                     , raised : request * exn -> string } -> middleware

  (* Put a fixed response header on every response, replacing all fields of that
     name already there. For Set-Cookie or Vary use `appendHeader`. *)
  val addHeader : string -> string -> middleware

  (* Like `addHeader`, but keep any fields of that name already there (as
     Set-Cookie and Vary need). *)
  val appendHeader : string -> string -> middleware

  (* Serve files from an in-memory map of (path, (contentType, body)). If the
     request method is GET/HEAD and its path matches an entry (exact match, or
     a glob pattern key), respond with it; otherwise fall through to the inner
     handler. The path is percent-decoded and its dot segments are removed before
     matching, so keys are written decoded ("/my file.txt"); an encoded slash
     stays "%2F". Keys written percent-encoded, patterns included, match the path
     as sent. *)
  val static : (string * (string * string)) list -> middleware

  (* ================================================================
     Everything below was added after the values above and leaves them
     unchanged. Where a value below does the job of an older one in a
     different way, its comment says how they differ.
     ================================================================ *)

  (* ---- Response headers ---- *)

  (* Replace every field of that name with one value. The same as `addHeader`,
     under the name that says what it does. *)
  val setHeader : string -> string -> middleware
  (* Add the field only when the response has none of that name. *)
  val defaultHeader : string -> string -> middleware
  (* Remove every field of that name. *)
  val removeHeader : string -> middleware
  (* Add a member to `Vary` unless the response already lists it (names are
     compared case-insensitively) or lists "*". Existing Vary fields stay. *)
  val vary : string -> middleware

  (* ---- General combinators ---- *)

  (* The middleware that changes nothing: `identity h = h`. *)
  val identity : middleware
  (* `when p mw` applies `mw` to the requests for which `p` holds and sends
     the others straight to the inner handler. `mw` is applied to the inner
     handler once, when the stack is built, not once per request. *)
  val when : (request -> bool) -> middleware -> middleware
  (* `unless p mw` = `when (not o p) mw`. *)
  val unless : (request -> bool) -> middleware -> middleware
  (* Rewrite the request before the inner handler sees it. *)
  val mapRequest : (request -> request) -> middleware
  (* Rewrite the response of the inner handler. *)
  val mapResponse : (response -> response) -> middleware
  (* The same, with the request at hand. *)
  val mapResponseWith : (request * response -> response) -> middleware
  (* Answer at once when the function gives a response; otherwise call the
     inner handler. *)
  val shortCircuit : (request -> response option) -> middleware
  (* `catchErrors` whose `onError` also gets the request. As there, an
     exception raised by `onError` itself is not caught. *)
  val catchErrorsWith : (request * exn -> response) -> middleware

  (* ---- Paths and predicates ---- *)

  (* What `static` does to a path before matching, as a function: percent-decode
     once (an encoded slash comes out as "%2F", a "%" that starts no escape is
     literal), then remove dot segments (RFC 3986 5.2.4). Linear in the length
     of the path. The result is decoded text, not a valid path to send on. *)
  val normalizePath : string -> string
  (* `normalizePath` of the path of the request-target (query dropped). A
     target that begins with "/" is a path from its first byte, so the result
     for "//x/y" is "//x/y" (`static` takes x for a host there and sees "/y").
     This is one reading of the path, the one `staticWith` uses. Do not guard
     other handlers with it: use the four predicates below. *)
  val requestPath : request -> string

  (* Path guards. Handlers disagree about unusual targets: "//admin/x",
     "/admin/../x", "/x/%2e%2e/admin", "/x%2F..%2Fadmin" and "/x\..\admin" are
     under "/admin" for some and not for others (sml-router's `dispatch` keeps
     "..", its `dispatchStd` and `mount` remove it, `static` reads the first
     one as "/x"). A guard that disagrees with the handler behind it can be
     walked around, so there are two pairs, and which one is safe depends on
     what happens when the predicate is true:

       true means MORE checks:   when   (pathPrefix "/admin")     auth
       true means FEWER checks:  unless (pathOnlyUnder "/public") auth

     `unless (pathPrefix "/public") auth` is a hole: "/public/../admin" has a
     reading under "/public", so it skips `auth`, and another reading that is
     "/admin". `when (pathOnlyUnder "/admin") auth` is the same hole the other
     way round. The same goes for `not o pathPrefix`, and for a predicate used
     in `shortCircuit` or `mapRequest`.

     All four compare whole segments. The argument is written as a pattern of
     sml-router is, percent-encoded where needed: "/my%20dir" and "/my dir" are
     the same. A trailing slash on a prefix is ignored. *)

  (* True if the path could be read as the prefix or something below it.
     Ignored are ASCII case (a router may be told to), empty and "." segments,
     and a host after a leading "//"; an encoded slash, a backslash and a
     doubly encoded character count as what they stand for. If the path has a
     ".." segment, it is enough that the segments of the prefix occur in it in
     order, since a `mount` or a router may resolve ".." against a root of its
     own. "/api" holds for "/api", "/api/x", "/API/x", "//api", "/api/../x" and
     "/x/../api", and not for "/apix" or "/x/api". "/" and "" hold for every
     request, "*" included. *)
  val pathPrefix : string -> request -> bool
  (* The same for the path itself, without what is below it. A trailing slash
     makes no difference ("/login" holds for "/login/"). *)
  val pathIs : string -> request -> bool
  (* True only if the target has one reading, which is what `plainTarget`
     checks, and its path is the prefix or below it, case compared exactly.
     False whenever there is doubt. *)
  val pathOnlyUnder : string -> request -> bool
  (* The same for the path itself; here a trailing slash counts ("/login" does
     not hold for "/login/", nor the reverse). *)
  val pathOnlyIs : string -> request -> bool

  (* True if the target can be read in one way only. It is one of
       - a path beginning with "/", or "http://" or "https://" with a host and
         such a path or none, whose path has no empty segment ("//"; one
         trailing slash is fine), no "." or ".." segment, no backslash, no
         slash or control character, each plain or percent-encoded (so no
         "%2F" and no "%00"), no "%" that starts no escape, and no escape
         left after decoding once (so no "%252F");
       - "*" with OPTIONS;
       - "host:port" with CONNECT, which allows nothing else.
     A control character, a space or a "#" anywhere in the target makes it
     false. The query is otherwise free. *)
  val plainTarget : request -> bool
  (* 400 unless `plainTarget`. Put it early in a stack: everything inside it
     then agrees on the path (letter case aside, which a router may ignore). It
     refuses names that hold a slash or a literal escape such as "%20", so
     leave it out if the application has such paths; the guards above do not
     need it. A handler that hands paths to code that stops at a NUL does. *)
  val strictTarget : middleware
  (* The method equals the string exactly (methods are case-sensitive). *)
  val methodIs : string -> request -> bool
  (* The host the request is for, lower-cased and without its port: the
     authority of an absolute-form target (RFC 9112 3.2.2), the target itself
     for CONNECT ("host:port"), else the Host field. NONE if that field is
     missing or repeated, if the authority has userinfo, an empty host or a
     port that is not a number, or if the target has a scheme but no
     authority. An IP literal keeps its brackets. *)
  val requestHost : request -> string option
  (* `requestHost` is the given name, compared case-insensitively. *)
  val hostIs : string -> request -> bool

  (* ---- Limits ---- *)

  (* 414 when the request-target is longer than the given number of bytes.
     Put it before `static`, `staticWith` and `mount`, which read the whole
     path (see the note on patterns at `staticWith`). *)
  val limitTarget : int -> middleware
  (* 431 when the request has more than `count` field lines, or when the field
     lines take more than `bytes` bytes, counting for each line its name, its
     value and four more (": " and CRLF). *)
  val limitHeaders : { count : int, bytes : int } -> middleware

  (* ---- Logging to a function ---- *)

  (* `logTo` with a function for a sink (the type sml-log uses), so a line
     costs what the sink costs. `logTo` copies its whole list for every line
     and is meant for tests that read the list back. *)
  val logWith : (string -> unit) -> (request * response -> string) -> middleware
  (* `logToWith` with a function for a sink: a request whose inner handler
     raises is logged with `raised`, and the exception is raised again. *)
  val logWithRaised : (string -> unit)
                      -> { ok : request * response -> string
                         , raised : request * exn -> string } -> middleware

  (* ---- Static files, typed and framed ---- *)

  (* `Exact` keys are compared with the path and are never read as patterns,
     so a file named "/a[1].txt" answers only to that path. `Pattern` keys are
     sml-glob patterns, where `*` also matches "/". *)
  datatype key = Exact of string | Pattern of string

  (* Serve GET and HEAD from (key, body) pairs. Keys are tried in list order
     against `requestPath`, and the first match wins. If nothing matches, the
     path ends in "/" and `index` is SOME name, the keys are tried again with
     the name appended. The response is 200 with `Content-Type` set to `typeOf`
     of the path that matched (index name included; callers can pass sml-mime's
     `MimeTable.byFilename` composed with their default) and `Content-Length`
     set to the size of the body; HEAD gets the same fields and an empty body.
     Other methods and misses go to the inner handler.

     It differs from `static` in these ways: `Content-Length` is set; the media
     type is computed; exact keys are not patterns; keys are compared with the
     decoded path only (a key written percent-encoded matches nothing, except
     that an encoded slash in the path stays "%2F"); a target that begins with
     "//" is a path, not a host and a path; and a decoded path that holds a
     control character is a miss, so `typeOf`, whose result goes into a header
     field, never sees one.

     Patterns are compiled once, when the record is given. A lookup is linear
     in the number of keys. sml-glob's matching time grows as a power of the
     path length that rises with the number of stars (measured with four
     stars and a path of 80 to 160 letters that almost matches: about 30 times
     longer for each doubling), so keep patterns to one star where possible and
     bound the target with `limitTarget`. *)
  val staticWith : { files : (key * string) list
                   , typeOf : string -> string
                   , index : string option } -> middleware

  (* ---- CORS ---- *)

  (* What a server tells browsers about cross-origin use (WHATWG Fetch
     standard, sections "CORS protocol" and "CORS-preflight fetch").
       allowOrigin       is the value of the Origin field allowed? (it may be
                         "null"; an origin is `scheme://host[:port]` as the
                         browser wrote it, compared exactly by `originIn`)
       allowMethods      methods a preflight may ask for, compared exactly
       allowHeaders      request header names a preflight may ask for,
                         compared case-insensitively; "*" allows any name
       exposeHeaders     response headers scripts may read
       allowCredentials  send Access-Control-Allow-Credentials: true. Never
                         combine it with an `allowOrigin` that accepts every
                         origin: the origin is echoed, so any web site could
                         then read answers made with the user's cookies (a
                         browser refuses that for "*", but not for an echo)
       maxAge            seconds a preflight answer may be cached (a negative
                         number is sent as 0) *)
  type cors =
    { allowOrigin : string -> bool
    , allowMethods : string list
    , allowHeaders : string list
    , exposeHeaders : string list
    , allowCredentials : bool
    , maxAge : int option }

  (* A preflight (OPTIONS with one Origin field and an
     Access-Control-Request-Method field) is answered 204 without calling the
     inner handler. If the origin, the method and every requested header are
     allowed, the answer carries Access-Control-Allow-Origin (the origin itself,
     never "*"), -Allow-Methods, -Allow-Headers, and -Allow-Credentials and
     -Max-Age when configured; otherwise it carries none of them, which makes
     the browser refuse the request. With "*" in `allowHeaders` the answer says
     "*", or, with credentials (where "*" is not a wildcard), repeats the
     names that were asked for.

     Any other request goes to the inner handler; CORS does not stop a request,
     it only tells the browser whether a script may read the answer. If the
     request has one Origin field and it is allowed, the response gets
     Access-Control-Allow-Origin, and -Allow-Credentials and -Expose-Headers
     when configured (replacing fields of those names). Every response gets
     `Vary: Origin` added to the Vary fields it has. *)
  val cors : cors -> middleware
  (* `originIn list` is an `allowOrigin` that accepts exactly those strings. *)
  val originIn : string list -> string -> bool

  (* ---- Security and caching headers ---- *)

  (*   hsts            Strict-Transport-Security: max-age=<seconds>
       frameOptions    X-Frame-Options
       referrerPolicy  Referrer-Policy
       noSniff         X-Content-Type-Options: nosniff
       csp             Content-Security-Policy *)
  type secure =
    { hsts : int option
    , frameOptions : string option
    , referrerPolicy : string option
    , noSniff : bool
    , csp : string option }
  (* Add each configured field to responses that do not have it already, so a
     handler can still send its own policy. *)
  val secureHeaders : secure -> middleware
  (* frameOptions "DENY", referrerPolicy "no-referrer", noSniff, no CSP, and no
     HSTS: RFC 6797 7.2 forbids that field on plain HTTP, and this library
     cannot see the transport. *)
  val defaultSecure : secure
  (* Join (directive, sources) pairs into a policy:
     [("default-src", ["'self'"]), ("upgrade-insecure-requests", [])] gives
     "default-src 'self'; upgrade-insecure-requests". Nothing is checked. *)
  val cspBuild : (string * string list) list -> string
  (* True if every directive name is letters, digits and "-", and every source
     is non-empty visible ASCII without ";" or ",": then `cspBuild` gives a
     policy with exactly those directives. *)
  val cspValid : (string * string list) list -> bool
  (* `defaultHeader "Cache-Control"`: a default for responses that set none. *)
  val cacheControl : string -> middleware
  (* 400 unless the request has exactly one Host field whose host (port
     removed, case ignored) is in the list and, for an absolute-form target,
     the host of the target is in the list too. The same holds for the
     "host:port" of CONNECT; a target with a scheme and no host gets 400. List
     entries are host names
     without a port; an IPv6 literal is written with its brackets. *)
  val allowHosts : string list -> middleware

  (* ---- HTTP dates (RFC 9110 5.6.7) ---- *)

  (* A UTC date and time. Month and day count from 1. *)
  type httpDate =
    { year : int, month : int, day : int, hour : int, minute : int, second : int }
  (* Parse any of the three formats a recipient must accept:
       Sun, 06 Nov 1994 08:49:37 GMT      IMF-fixdate
       Sunday, 06-Nov-94 08:49:37 GMT     obsolete RFC 850 format
       Sun Nov  6 08:49:37 1994           asctime
     exactly as written there (case-sensitive, single spaces, "GMT"). The date
     must exist (no 30 Feb, 29 Feb only in leap years) and the time must be
     within 00:00:00 to 23:59:60. The day name must be a day name but is not
     checked against the date. A two-digit year is read as 1970 to 2069; use
     `parseHttpDateIn` for the rule of the RFC. Never raises. *)
  val parseHttpDate : string -> httpDate option
  (* The same, given the current year: a two-digit year that would lie more
     than 50 years after it is taken from the century before (the rule of
     RFC 9110 5.6.7, applied to whole years). A year outside 0 to 9999 gives
     `parseHttpDate`. *)
  val parseHttpDateIn : int -> string -> httpDate option
  (* Order in time (field by field; 23:59:60 sorts before the next midnight). *)
  val compareHttpDate : httpDate * httpDate -> order
  (* IMF-fixdate with the day of the week computed. NONE unless the fields name
     an existing date in years 0 to 9999 and a time within 00:00:00 to
     23:59:60. *)
  val formatHttpDate : httpDate -> string option

  (* ---- Conditional requests (RFC 9110 13) ---- *)

  (* Add `ETag: "<digest body>"` (a strong validator) to the 200 responses to
     GET that have no ETag. `digest` is the caller's, for instance the hex
     form of a hash from sml-crypto; if its result has a character an entity
     tag cannot hold (a double quote, a space, a control character), no field
     is added. A response to HEAD is left alone, because its body is not the
     one GET would send: put `autoHead` outside this, so that HEAD gets the
     fields of GET, the tag included. *)
  val etag : (string -> string) -> middleware

  datatype precondition = Proceed | NotModified | PreconditionFailed

  (* Evaluate If-Match, If-Unmodified-Since, If-None-Match and
     If-Modified-Since in the order of RFC 9110 13.2.2 against the current
     validators of the resource: its entity tag as it would be sent (with
     quotes), its Last-Modified date, and whether it exists at all.
       If-Match           strong comparison; "*" holds if it exists
       If-Unmodified-Since  only without If-Match
       If-None-Match      weak comparison; "*" fails if it exists
       If-Modified-Since  only for GET and HEAD without If-None-Match
     A failed If-None-Match or If-Modified-Since is NotModified for GET and
     HEAD and PreconditionFailed for other methods.
     A tag field that is present but is not a tag list (an unquoted tag, an
     empty value, "*" given twice) still counts as present, so the date field
     it overrides is not looked at, and it fails closed: If-Match then matches
     nothing (PreconditionFailed), and If-None-Match is PreconditionFailed for
     an existing resource, except for GET and HEAD, which Proceed.
     A date field that cannot be parsed (none of the three formats, or
     repeated) is ignored, as RFC 9110 13.1.3 and 13.1.4 ask, as is a date
     condition when the resource has no usable Last-Modified. If-Range is not handled. Handlers for PUT,
     PATCH and DELETE call this before they change anything. *)
  val evalPreconditions :
    { method : string, headers : Headers.headers }
    -> { exists : bool, etag : string option, lastModified : string option }
    -> precondition

  (* For GET and HEAD: run the inner handler and, if it answers 200, evaluate
     the request's preconditions against the ETag and Last-Modified of that
     response. NotModified gives 304 with an empty body and the response's
     fields minus Content-Length, Content-Type, Content-Encoding,
     Content-Language, Content-Range and Transfer-Encoding;
     PreconditionFailed gives a plain 412. Other methods pass through
     untouched, because by the time a response exists the change has been
     made: use `evalPreconditions` inside those handlers. Place it outside
     `etag` (earlier in a `compose` list) so that it sees the tag. *)
  val conditional : middleware

  (* ---- Authentication ---- *)

  (* The credentials of an Authorization value with the Basic scheme
     (RFC 7617): scheme name in any case, one or more spaces, then Base64
     (RFC 4648 section 4, canonical and padded) of `user:password`, split at
     the first colon. NONE for another scheme, bad Base64, no colon, or a
     control character in the decoded text. The bytes are returned as sent
     (normally UTF-8). *)
  val parseBasic : string -> { user : string, password : string } option
  (* The token of an Authorization value with the Bearer scheme (RFC 6750 2.1):
     NONE unless it is a b64token. *)
  val parseBearer : string -> string option

  (* Call the inner handler only if the request has exactly one Authorization
     field that `parseBasic` accepts and `check` approves. Anything else gets
     401 with `WWW-Authenticate: Basic realm="...", charset="UTF-8"`; the
     inner handler is not called. Control characters are dropped from the
     realm. `check` should compare secrets in constant time (sml-crypto's
     `Hmac.constantEq`); an exception it raises is not caught. *)
  val basicAuth : { realm : string
                  , check : { user : string, password : string } -> bool }
                  -> middleware
  (* The same for a Bearer token. No Authorization field, or one with another
     scheme, gets 401 with `WWW-Authenticate: Bearer realm="..."`; a token that
     is malformed or that `check` refuses, and a repeated Authorization field,
     get the same with `error="invalid_token"` (RFC 6750 section 3). *)
  val bearerAuth : { realm : string, check : string -> bool } -> middleware

  (* ---- Request shaping ---- *)

  (* `mount "/api" sub` sends requests whose path is "/api" or below it to
     `sub`, with the prefix taken off the target ("/api/users?x=1" arrives as
     "/users?x=1", "/api" as "/"); other requests go to the inner handler. The
     path is first normalized as RFC 3986 6.2.2 describes (escapes of
     unreserved characters decoded, dot segments removed) and otherwise stays
     encoded, so "/api/../admin" and "/api/%2e%2e/admin" are not under "/api",
     and `sub` never sees a dot segment. Write the prefix in that form, without
     a trailing slash. A remainder that begins with "//" is passed on as
     "/.//...", which cannot be read as naming a host. *)
  val mount : string -> handler -> middleware
  (* Answer HEAD by running the inner handler with the method GET and dropping
     the body. Content-Length is kept, or set from the dropped body when the
     response has neither Content-Length nor Transfer-Encoding and its status
     allows content. *)
  val autoHead : middleware
  (* A POST with one `X-HTTP-Method-Override` field naming PUT, PATCH or
     DELETE (any case) reaches the inner handler with that method and without
     the field. Every other request is unchanged. *)
  val methodOverride : middleware
  (* `{ add = true }` redirects a path without a trailing slash to the same
     path with one; `{ add = false }` redirects a path with trailing slashes
     (other than "/") to the path without them. The redirect is 308 with the
     query kept and a Location that starts with exactly one "/". Requests are
     passed through unchanged if the target is not origin-form or holds a
     backslash or a character outside visible ASCII. Use `when` to keep it away
     from paths that name files. *)
  val trailingSlash : { add : bool } -> middleware
  (* When the first member of `X-Forwarded-Proto` is "http" (any case), answer
     308 to `https://<Host><target>` (a ":80" port removed) and do not call the
     inner handler; 400 if the Host field is missing, repeated or malformed or
     the target is not a plain origin-form target. Requests without that field
     or with another value pass through, so this is only for servers behind a
     proxy that sets the field. The host comes from the request: put
     `allowHosts` before it. *)
  val httpsRedirect : middleware

  (* ---- Access log and request ids ---- *)

  (*   Common    remote - - [time] "METHOD target VERSION" status bytes
       Combined  Common, then "referer" "user-agent"
       JsonLine  {"time":..,"remote":..,"method":..,"target":..,"version":..,
                  "status":N,"bytes":N,"referer":..,"userAgent":..}
     In the first two, `bytes` is "-" for an empty body and a missing field is
     "-"; a double quote or backslash from the request is written with a
     backslash before it and a byte outside visible ASCII as \xhh. `remote` and
     `time` stand outside quotes: they are escaped in the same way, and so are
     a space in `remote` and a square bracket in `time`; an empty one is
     written "-". In JsonLine
     a missing field is null and strings are escaped as JSON; a string that is
     not UTF-8 has its bytes above 127 written as \u00hh. So a request can
     never add a line or a field. *)
  datatype logFormat = Common | Combined | JsonLine
  (* One line per request to `sink`, after the inner handler returns. `time`
     and `remote` are the caller's (the library has no clock and no socket);
     both are called once per request. `bytes` is the size of the response
     body. If the inner handler raises, a line with status 500 and no bytes is
     written and the exception is raised again. *)
  val accessLog : { sink : string -> unit
                  , format : logFormat
                  , time : request -> string
                  , remote : request -> string } -> middleware
  (* Give every request an id in the named field. An incoming value is kept if
     the field occurs once and holds 1 to 128 characters from letters, digits
     and "-_.:+/="; otherwise `next ()` supplies one. The inner handler sees
     the request with that field set, and the response has it set too. *)
  val requestId : { header : string, next : unit -> string } -> middleware
end
