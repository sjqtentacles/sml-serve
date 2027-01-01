(* router.sig

   A pure HTTP router: match a request's method + path against a list of route
   patterns, capturing path parameters, and dispatch to a handler. Handlers are
   pure `request -> response` functions (with captured params), so the whole
   router is deterministic and testable without a network.

   Patterns are "/"-separated segments:
     - a literal segment matches itself ("/users")
     - ":name" captures one segment as a parameter ("/users/:id")
     - "*name" (only as the last segment) captures the rest of the path,
       including slashes, as a parameter ("/static/*path")

   Matching is exact otherwise; trailing slashes are normalized away (except
   the root "/").

   Paths are given still percent-encoded. They are split on "/" first and each
   segment is then decoded, so "/%7Eme" matches "/~me", captured parameters are
   decoded text, and "%2F" stays inside its segment (a capture can therefore
   contain "/"). Literal pattern segments are decoded the same way. ".."
   segments are not resolved: check a capture before using it as a file name. It
   can also contain CR, LF or NUL: encode it before putting it in a header. *)

signature ROUTER =
sig
  type params = (string * string) list
  type handler = Http.request -> params -> Http.response

  type route
  type router

  (* Raised, with the pattern, by `route` and the helpers below when a
     "*wildcard" is not the last segment: such a route could never match. *)
  exception Pattern of string

  (* Build a route for a method (uppercased) + pattern. *)
  val route : string -> string -> handler -> route

  (* Method-specific helpers. *)
  val get  : string -> handler -> route
  val post : string -> handler -> route
  val put  : string -> handler -> route
  val del  : string -> handler -> route

  (* A router from an ordered route list (first match wins). *)
  val make : route list -> router

  (* Match a method + path against the routes; NONE if nothing matches. *)
  val match : router -> { method : string, path : string }
              -> (handler * params) option

  (* Dispatch a request: run the matched handler, or `onMiss` if none matches. *)
  val dispatch : router -> (Http.request -> Http.response)
                 -> Http.request -> Http.response

  (* Low-level: does a single pattern match a path? Returns captured params,
     decoded. `path` is percent-encoded, without a query. *)
  val matchPattern : string -> string -> params option

  (* ------------------------------------------------------------------ *)
  (* More method helpers.                                                *)

  val patch   : string -> handler -> route
  val head    : string -> handler -> route
  val options : string -> handler -> route

  (* A route that answers every request method. It is left out of method
     lists (`MethodNotAllowed`, `allowedMethods`, the `Allow` header).
     `routes` gives it the method "*" and `toString` prints it as "any".
     It is not the same as `route "*" p h`, which is a route for a method
     spelled "*": that one answers no ordinary request and does appear in
     method lists (`Allow: *, OPTIONS`). *)
  val any : string -> handler -> route

  (* One route per method, in the order given: `methods ["GET","POST"] p h`. *)
  val methods : string list -> string -> handler -> route list

  (* ------------------------------------------------------------------ *)
  (* Pattern checks.                                                     *)

  (* SOME reason when a pattern is one of: a "*wildcard" that is not the last
     segment (which `route` refuses), a ":" or "*" with no name after it, or a
     capture name used twice (`route` accepts the last two; a lookup by name
     then sees only the first value). NONE for a pattern with none of these.
     Never raises. *)
  val checkPattern : string -> string option

  (* ------------------------------------------------------------------ *)
  (* Parameter accessors. With a repeated name the first pair wins.      *)

  val param   : params -> string -> string option
  (* paramOr ps name default *)
  val paramOr : params -> string -> string -> string
  (* The value as an integer: an optional "-" or "~", then one or more
     decimal digits and nothing else. NONE when the name is absent, the text
     is not of that form, or the number lies outside -2147483648 ..
     2147483647 (the same limits under every compiler). Never raises. *)
  val paramInt : params -> string -> int option

  (* ------------------------------------------------------------------ *)
  (* Path clean-up.                                                      *)

  (* RFC 3986 section 5.2.4 remove_dot_segments, applied to a path that is
     still percent-encoded and has no query. A segment counts as "." or ".."
     when it decodes to one ("%2e", ".%2E", ...; RFC 3986 6.2.2.2). Other
     segments are returned as written; empty segments are kept. ".." at the
     root stays at the root, so the result of an absolute path never climbs
     above "/". Idempotent.
       "/a/b/../c" -> "/a/c"     "/a/./b" -> "/a/b"     "/../x" -> "/x"
       "/a/.."     -> "/"        "/a/%2e%2e/b" -> "/b"  "/a/."  -> "/a/"
     `match`, `matchPattern`, `resolve` and `dispatch` do not call it;
     `dispatchStd` does.

     Two limits to know when a capture is used as a file name or when a
     proxy in front applies its own path rules:
       - Only a whole segment counts. Dots joined to something else by an
         escaped slash, a backslash or any other byte are an ordinary
         segment: "/s/..%2f..%2fx" keeps its segment "..%2f..%2fx" (decoded
         by the matcher to "../../x"), and so do "/s/..\x" and "/s/..%00".
       - Empty segments are real segments here, as the RFC has it, so ".."
         removes one: "/admin//../x" -> "/admin/x". A front end that merges
         repeated slashes first (as many do) reads the same path as "/x",
         and reads "/public//../admin/x" as "/admin/x" where this function
         gives "/public/admin/x". Do not rely on a path-prefix rule enforced
         only in front of the application. *)
  val normalizePath : string -> string

  (* ------------------------------------------------------------------ *)
  (* Matching options.                                                   *)

  (* How a trailing slash is treated.
       Ignore    "/a" and "/a/" are the same path (what `make` does).
       Strict    they differ: a path matches a pattern only when both end in
                 a slash or neither does. The root is always just "/". A
                 final "*wildcard" matches either way and its capture keeps
                 the trailing slash ("/s/*p" on "/s/a/b/" captures "a/b/").
                 Repeated slashes still collapse.
       Redirect  matches as Strict; in addition `dispatchStd` answers a
                 request whose path matches only with its trailing slash
                 added or removed with a 308 to that form. *)
  datatype slashPolicy = Ignore | Strict | Redirect

  (* A router with options. `caseSensitive = false` compares literal pattern
     segments with ASCII case folded (after decoding); captures keep the case
     of the request. `makeWith {trailingSlash = Ignore, caseSensitive = true}`
     is `make`. `match` and `dispatch` honour the options too. *)
  val makeWith : { trailingSlash : slashPolicy, caseSensitive : bool }
                 -> route list -> router

  (* ------------------------------------------------------------------ *)
  (* Telling "no such path" from "wrong method".                         *)

  datatype outcome =
      Found of handler * params
    | MethodNotAllowed of string list
    | NotFound

  (* Like `match` (same routes, same order, same captures), but a miss is
     split in two: `MethodNotAllowed ms` when the path matches at least one
     route under another method, where `ms` is those methods, sorted, each
     once, without `any` routes; `NotFound` otherwise. The path is
     percent-encoded, without a query, and is used as given (no dot-segment
     removal). The patterns are split and decoded once per router and the
     path once per call. *)
  val resolve : router -> { method : string, path : string } -> outcome

  (* The methods `dispatchStd` would put in an `Allow` header for a path: the
     methods of every route (other than `any` routes) whose pattern matches,
     plus "HEAD" when "GET" is among them, plus "OPTIONS"; sorted, each once.
     [] when no such route matches. *)
  val allowedMethods : router -> string -> string list

  (* Dispatch with the standard answers of RFC 9110.

     The method is compared exactly as sent (section 9.1: methods are
     case-sensitive). `route` upper-cases the method it is given, so "get"
     matches no route other than an `any` route and gets 405 on a path that
     has routes. (`match`, `resolve` and `dispatch` fold the case.)

     Targets that are not paths are answered first and never matched against
     a pattern: the asterisk-form "*" gets 204 with the methods of the whole
     router (`any` routes left out) when the method is OPTIONS and the
     router has such a method (section 9.3.7), and goes to the miss handler
     otherwise; CONNECT with a target that does not begin with "/" (the
     authority-form "host:port") goes to the miss handler.

     Otherwise the request path has its dot segments removed
     (`normalizePath`) before matching. Then:
       - a matching route runs its handler;
       - HEAD runs a route built for HEAD if one matches (wherever it is in
         the list), else the route a GET would run, `any` routes included.
         The response to HEAD always has its body emptied and its headers
         kept, whichever route produced it (section 9.3.2);
       - under `Redirect`, a path that matches only with its trailing slash
         added or removed gets 308 with `Location` (the query is kept). The
         `Location` path is rebuilt from the non-empty segments, so it
         always begins with a single "/" and names this site: "//host/x/"
         redirects to "/host/x". Bytes outside "!".."~" and the backslash
         are percent-encoded in it;
       - OPTIONS with no OPTIONS route gets 204 with `Allow` when the path
         matches some route (section 9.3.7);
       - a path that matches only under other methods gets 405 with `Allow`
         and an empty body (section 15.5.6). There is no 501: an unknown
         method on a known path is 405;
       - anything else goes to the miss handler, whose response is returned
         as it is (for HEAD too). *)
  val dispatchStd : router -> (Http.request -> Http.response)
                    -> Http.request -> Http.response

  (* ------------------------------------------------------------------ *)
  (* Composing route lists.                                              *)

  (* Put a prefix in front of every pattern: `prefix "/api" [get "/users" h]`
     is `[get "/api/users" h]`. A route for "/" becomes the prefix itself,
     without a trailing slash. Names given with `named` are kept. Raises
     `Pattern` if the prefix ends in a "*wildcard" segment that a route's
     pattern would follow. *)
  val prefix : string -> route list -> route list

  (* Wrap every handler in a `(request -> response) -> request -> response`
     layer. The layer sees the request before the handler and its response
     after; the captured params are already bound. *)
  val wrap : ((Http.request -> Http.response) -> Http.request -> Http.response)
             -> route list -> route list

  (* All routes of the first router, then all routes of the second. The
     options are those of the first. *)
  val append : router -> router -> router

  (* ------------------------------------------------------------------ *)
  (* Looking inside a router.                                            *)

  (* Method and pattern of each route, in match order. An `any` route has
     the method "*" (as has a route built with `route "*"`). *)
  val routes : router -> { method : string, pattern : string } list
  (* One "METHOD pattern" line per route, each ended by a newline. An `any`
     route is printed as "any pattern"; no other route can print that way,
     since `route` upper-cases its method. *)
  val toString : router -> string
  (* "/users/:id/files/*path" -> "/users/{id}/files/{path}". A capture with
     no name gives "{}". *)
  val toOpenApiPath : string -> string

  (* ------------------------------------------------------------------ *)
  (* Building a URL from a pattern.                                      *)

  (* Fill a pattern's captures from `params` (first pair per name; extra
     pairs are ignored) and return a percent-encoded path beginning with "/".
     Each value is escaped with `Percent.encode`; a wildcard value is escaped
     segment by segment, keeping its slashes, and an empty one adds nothing.
     Literal segments are copied as written. A trailing slash in the pattern
     is kept unless it ends in a wildcard.
     NONE when a capture has no value, when a ":name" value is empty, when a
     value (or one segment of a wildcard value) is "." or "..", when a
     wildcard value has an empty segment ("a//b", "/a", "a/"), or when a
     wildcard is not the last segment: in each case the result would not
     match the pattern again with the same values. Whenever it returns
     SOME u, `matchPattern pattern u` gives back the values used. The values
     can never add a dot segment, but a literal "." or ".." segment written
     in the pattern is copied ("/f/../:a" -> "/f/../x"), and `dispatchStd`
     would remove it before matching. *)
  val build : string -> params -> string option

  (* Give a route a name for `urlFor`. *)
  val named : string -> route -> route
  val routeName : route -> string option
  (* `build` on the pattern of the first route with that name. *)
  val urlFor : router -> string -> params -> string option
end
