(* middleware.sml -- composable handler -> handler combinators. *)

structure Middleware :> MIDDLEWARE =
struct
  type request = Http.request
  type response = Http.response
  type handler = request -> response
  type middleware = handler -> handler

  fun compose mws h =
    List.foldr (fn (mw, acc) => mw acc) h mws

  fun catchErrors onError inner req =
    inner req handle e => onError e

  fun limitBody max inner (req : request) =
    if String.size (#body req) > max
    then Http.text 413 "Payload Too Large"
    else inner req

  fun logTo sink fmt inner req =
    let
      val res = inner req
      val () = sink := !sink @ [fmt (req, res)]
    in
      res
    end

  fun logToWith sink {ok, raised} inner req =
    let
      fun log line = sink := !sink @ [line]
      val res = inner req handle e => (log (raised (req, e)); raise e)
      val () = log (ok (req, res))
    in
      res
    end

  fun mapHeaders f inner req =
    let
      val res = inner req : response
    in
      { version = #version res, status = #status res, reason = #reason res
      , headers = f (#headers res)
      , body = #body res }
    end

  fun addHeader name value = mapHeaders (fn hs => Headers.set hs name value)
  fun appendHeader name value = mapHeaders (fn hs => Headers.add hs name value)

  fun reqPath (req : request) = #path (Http.targetUri req)

  (* Percent-decode a path once, except that an encoded slash stays "%2F": it is
     data inside a segment, not a separator. *)
  fun decodePath s =
    let
      fun protect (#"%" :: #"2" :: c :: rest) =
            if c = #"F" orelse c = #"f"
            then #"%" :: #"2" :: #"5" :: #"2" :: #"F" :: protect rest
            else #"%" :: protect (#"2" :: c :: rest)
        | protect (c :: rest) = c :: protect rest
        | protect [] = []
    in
      Percent.decode (String.implode (protect (String.explode s)))
    end

  (* RFC 3986 5.2.4 remove_dot_segments, reached through Uri.resolve: with an
     authority present the reference's path is normalised on its own. *)
  fun removeDots path =
    let
      val u = { scheme = NONE, authority = SOME "", path = path
              , query = NONE, fragment = NONE }
    in
      #path (Uri.resolve u u)
    end

  fun static files inner (req : request) =
    let
      val m = #method req
    in
      if m <> "GET" andalso m <> "HEAD"
      then inner req
      else
        let
          val raw = reqPath req
          val path = removeDots (decodePath raw)
          (* a key written percent-encoded is compared with the path as sent *)
          fun matches key =
            key = path orelse key = raw orelse Glob.matchString key path
            orelse (Char.contains key #"%"
                    andalso Glob.matchString key (removeDots raw))
          fun find [] = NONE
            | find ((key, payload) :: rest) =
                if matches key
                then SOME payload
                else find rest
        in
          case find files of
              NONE => inner req
            | SOME (ctype, body) =>
                Http.response 200
                  (Headers.fromList [("Content-Type", ctype)])
                  (if m = "HEAD" then "" else body)
        end
    end

  (* ================================================================
     Everything below was added in the third feature round. Nothing above
     this line changed, and no function above is routed through the code
     below.
     ================================================================ *)

  (* ---- record helpers (SML has no functional record update) ---- *)

  fun withHeaders (res : response) hs : response =
    { version = #version res, status = #status res, reason = #reason res
    , headers = hs, body = #body res }

  fun withReqHeaders (req : request) hs : request =
    { method = #method req, target = #target req, version = #version req
    , headers = hs, body = #body req }

  fun withMethod (req : request) m : request =
    { method = m, target = #target req, version = #version req
    , headers = #headers req, body = #body req }

  fun withTarget (req : request) t : request =
    { method = #method req, target = t, version = #version req
    , headers = #headers req, body = #body req }

  fun lower s = String.map Char.toLower s

  fun isCtl c = Char.ord c < 32 orelse Char.ord c = 127

  (* ---- response header combinators ---- *)

  fun setHeader name value = mapHeaders (fn hs => Headers.set hs name value)

  fun defaultHeader name value =
    mapHeaders (fn hs => if Headers.has hs name then hs else Headers.add hs name value)

  fun removeHeader name = mapHeaders (fn hs => Headers.remove hs name)

  (* Add one member to Vary unless it, or "*", is already listed. *)
  fun varyAdd field hs =
    let
      val f = lower field
    in
      if List.exists (fn v => v = "*" orelse lower v = f) (Headers.getList hs "Vary")
      then hs
      else Headers.add hs "Vary" field
    end

  fun vary field = mapHeaders (varyAdd field)

  (* ---- general combinators ---- *)

  fun identity (h : handler) = h

  fun when p (mw : middleware) (inner : handler) : handler =
    let
      val wrapped = mw inner
    in
      fn req => if p req then wrapped req else inner req
    end

  fun unless p mw = when (fn req => not (p req)) mw

  fun mapRequest f (inner : handler) (req : request) = inner (f req)
  fun mapResponse f (inner : handler) (req : request) : response = f (inner req)
  fun mapResponseWith f (inner : handler) (req : request) : response = f (req, inner req)

  fun shortCircuit f (inner : handler) (req : request) =
    case f req of
        SOME res => res
      | NONE => inner req

  fun catchErrorsWith onError (inner : handler) (req : request) =
    inner req handle e => onError (req, e)

  (* ---- paths ---- *)

  fun hexv c =
    if c >= #"0" andalso c <= #"9" then Char.ord c - 48
    else if c >= #"a" andalso c <= #"f" then Char.ord c - 87
    else if c >= #"A" andalso c <= #"F" then Char.ord c - 55
    else ~1

  (* One pass of percent-decoding in which an encoded slash comes out as
     "%2F". A "%" that does not start an escape is literal. Gives the same
     string as decodePath above, without recursion on the length of the path. *)
  fun decodeKeepSlash s =
    if not (Char.contains s #"%") then s
    else
      let
        val n = String.size s
        fun go (i, acc) =
          if i >= n then String.implode (List.rev acc)
          else
            let
              val c = String.sub (s, i)
            in
              if c = #"%" andalso i + 2 < n
              then
                let
                  val hi = hexv (String.sub (s, i + 1))
                  val lo = hexv (String.sub (s, i + 2))
                in
                  if hi < 0 orelse lo < 0 then go (i + 1, c :: acc)
                  else if hi = 2 andalso lo = 15
                  then go (i + 3, #"F" :: #"2" :: #"%" :: acc)
                  else go (i + 3, Char.chr (hi * 16 + lo) :: acc)
                end
              else go (i + 1, c :: acc)
            end
      in
        go (0, [])
      end

  (* RFC 3986 5.2.4 remove_dot_segments in one pass over the string. The
     steps are those of the RFC, in its order; the input buffer is an index
     and the output buffer a stack of segments, so the time is linear
     (Uri.removeDotSegments copies the rest of the path at every segment). *)
  fun removeDotsLinear s =
    let
      val n = String.size s
      fun at (i, c) = i < n andalso String.sub (s, i) = c
      fun pop [] = []
        | pop (_ :: rest) = rest
      fun fin out = String.concat (List.rev out)
      fun segEnd j = if j >= n orelse String.sub (s, j) = #"/" then j else segEnd (j + 1)
      fun go (i, out) =
        if i >= n then fin out
        else if at (i, #".") andalso at (i + 1, #".") andalso at (i + 2, #"/")
        then go (i + 3, out)                                   (* A: "../" *)
        else if at (i, #".") andalso at (i + 1, #"/")
        then go (i + 2, out)                                   (* A: "./" *)
        else if at (i, #"/") andalso at (i + 1, #".") andalso at (i + 2, #"/")
        then go (i + 2, out)                                   (* B: "/./" *)
        else if at (i, #"/") andalso at (i + 1, #".") andalso i + 2 = n
        then fin ("/" :: out)                                  (* B: "/." *)
        else if at (i, #"/") andalso at (i + 1, #".") andalso at (i + 2, #".")
                andalso at (i + 3, #"/")
        then go (i + 3, pop out)                               (* C: "/../" *)
        else if at (i, #"/") andalso at (i + 1, #".") andalso at (i + 2, #".")
                andalso i + 3 = n
        then fin ("/" :: pop out)                              (* C: "/.." *)
        else if at (i, #".") andalso i + 1 = n
        then fin out                                           (* D: "." *)
        else if at (i, #".") andalso at (i + 1, #".") andalso i + 2 = n
        then fin out                                           (* D: ".." *)
        else
          let
            val cut = segEnd (if at (i, #"/") then i + 1 else i)
          in
            go (cut, String.substring (s, i, cut - i) :: out)  (* E *)
          end
    in
      go (0, [])
    end

  fun normalizePath s = removeDotsLinear (decodeKeepSlash s)

  (* The target split into its parts. One that begins with "/" is in
     origin-form (RFC 9112 3.2.1), so it is a path even when it begins with
     "//"; Http.targetUri would take "x" of "//x/y" for a host. Parsed behind a
     made-up host, every such target keeps its whole path. *)
  fun targetParts (req : request) : Uri.uri =
    if String.isPrefix "/" (#target req)
    then
      let
        val u = Uri.parse ("//h" ^ #target req)
      in
        { scheme = NONE, authority = NONE, path = #path u
        , query = #query u, fragment = #fragment u }
      end
    else Http.targetUri req

  fun requestPath (req : request) = normalizePath (#path (targetParts req))

  fun stripTrailingSlashes s =
    let
      fun go i = if i > 0 andalso String.sub (s, i - 1) = #"/" then go (i - 1) else i
    in
      String.substring (s, 0, go (String.size s))
    end

  (* `path` is `prefix` itself or lies below it; `prefix` has no trailing slash. *)
  fun isUnder prefix path =
    if prefix = "" then String.isPrefix "/" path
    else
      let
        val k = String.size prefix
      in
        String.isPrefix prefix path
        andalso (String.size path = k orelse String.sub (path, k) = #"/")
      end

  (* ---- path guards ----

     Handlers do not agree on what a path means: sml-router drops empty
     segments and, in `dispatch`, keeps ".."; `mount` removes dot segments,
     keeps empty ones and hands the rest to a handler with rules of its own;
     `static` takes "x" of "//x/y" for a host. So a guard does not choose one
     reading. `pathIs` and `pathPrefix` hold if the target COULD be read that
     way; `pathOnlyIs` and `pathOnlyUnder` hold only if the target is so plain
     that it can be read in one way, and that way fits. *)

  fun endsInSlash s = s <> "" andalso String.sub (s, String.size s - 1) = #"/"

  (* The finest split of a path: escapes decoded twice, then cut at every slash
     and backslash, lower-cased, without empty and "." parts. Whatever a
     handler takes for segments is, cut in the same way, a run of these parts
     with some left out, and nothing but ".." (or a host) leaves one out. *)
  fun finestParts p =
    List.filter (fn s => s <> "" andalso s <> ".")
      (String.fields (fn c => c = #"/" orelse c = #"\\")
         (lower (Percent.decode (Percent.decode p))))

  (* `whole`: the path itself, else the path or anything below it. Without ".."
     the parts must start with those of `p`. With ".." it depends on the
     handler, and on any `mount` before it, which parts are left, so it is
     enough that the parts of `p` occur in order. *)
  fun looseMatch whole p =
    let
      val want = finestParts p
      fun starts ([], rest) = not whole orelse List.null rest
        | starts (_ :: _, []) = false
        | starts (w :: ws, s :: ss) = (w : string) = s andalso starts (ws, ss)
      fun occurs ([], _) = true
        | occurs (_ :: _, []) = false
        | occurs (ws as w :: ws', s :: ss) =
            occurs (if (w : string) = s then ws' else ws, ss)
      fun fits path =
        let
          val parts = finestParts path
        in
          if List.exists (fn s => s = "..") parts
          then occurs (want, parts) else starts (want, parts)
        end
    in
      fn (req : request) =>
        fits (#path (targetParts req))
        orelse (String.isPrefix "//" (#target req) andalso fits (reqPath req))
    end

  fun pathIs p = looseMatch true p
  fun pathPrefix p = looseMatch false p

  (* The decoded segments of a path, empty ones dropped. *)
  fun segmentsOf p =
    List.map Percent.decode
      (List.filter (fn s => s <> "") (String.fields (fn c => c = #"/") p))

  (* A path that every consumer splits and decodes alike. *)
  fun plainPath p =
    let
      val n = String.size p
      fun go i =
        if i >= n then true
        else
          case String.sub (p, i) of
              #"/" => not (i + 1 < n andalso String.sub (p, i + 1) = #"/")
                      andalso go (i + 1)
            | #"\\" => false
            | #"%" =>
                i + 2 < n
                andalso
                  let
                    val hi = hexv (String.sub (p, i + 1))
                    val lo = hexv (String.sub (p, i + 2))
                    val b = hi * 16 + lo
                  in
                    hi >= 0 andalso lo >= 0
                    andalso b <> 47 andalso b <> 92 andalso not (isCtl (Char.chr b))
                  end
                andalso go (i + 3)
            | _ => go (i + 1)
    in
      String.isPrefix "/" p andalso go 0
      andalso List.all
                (fn s => s <> "." andalso s <> ".." andalso Percent.decode s = s)
                (segmentsOf p)
    end

  (* SOME path if the target names one and has a single reading. *)
  fun plainPathOf (req : request) =
    let
      val t = #target req
      fun check p = if plainPath p then SOME p else NONE
    in
      if #method req = "CONNECT"
         orelse CharVector.exists (fn c => isCtl c orelse c = #" " orelse c = #"#") t
      then NONE
      else if String.isPrefix "/" t then check (#path (targetParts req))
      else
        let
          val u = Uri.parse t
        in
          case (Option.map lower (#scheme u), #authority u) of
              (SOME s, SOME a) =>
                if (s = "http" orelse s = "https")
                   andalso a <> "" andalso not (Char.contains a #"\\")
                then check (if #path u = "" then "/" else #path u)
                else NONE
            | _ => NONE
        end
    end

  fun strictMatch whole p =
    let
      val want = segmentsOf p
      val slash = endsInSlash p
      fun go ([], rest) = not whole orelse List.null rest
        | go (_ :: _, []) = false
        | go (w :: ws, s :: ss) = (w : string) = s andalso go (ws, ss)
    in
      fn req =>
        case plainPathOf req of
            NONE => false
          | SOME path =>
              go (want, segmentsOf path)
              andalso (not whole orelse List.null want orelse endsInSlash path = slash)
    end

  fun pathOnlyIs p = strictMatch true p
  fun pathOnlyUnder p = strictMatch false p

  fun methodIs m (req : request) = #method req = m

  (* ---- host ---- *)

  (* The host of `host[:port]`, lower-cased. NONE if there is userinfo, the
     host is empty, or the port is not a run of digits. *)
  fun hostOfAuthority a =
    let
      val { userinfo, host, port } = Uri.splitAuthority a
      val portOk =
        case port of
            NONE => true
          | SOME p => CharVector.all Char.isDigit p
    in
      case userinfo of
          SOME _ => NONE
        | NONE => if host = "" orelse not portOk then NONE else SOME (lower host)
    end

  fun hostHeader (req : request) =
    case Headers.getAll (#headers req) "Host" of
        [h] => hostOfAuthority h
      | _ => NONE

  (* SOME (SOME h): a target that names host h, in absolute-form or, for
     CONNECT, in authority-form (RFC 9112 3.2.3); SOME NONE: one whose host is
     missing or unusable; NONE: the target names no host. *)
  fun targetHost (req : request) =
    if #method req = "CONNECT" then SOME (hostOfAuthority (#target req))
    else
      let
        val u = Http.targetUri req
      in
        case (#scheme u, #authority u) of
            (SOME _, SOME a) => SOME (hostOfAuthority a)
          | (SOME _, NONE) => SOME NONE
          | _ => NONE
      end

  fun requestHost req =
    case targetHost req of
        SOME h => h
      | NONE => hostHeader req

  fun hostIs name =
    let
      val want = SOME (lower name)
    in
      fn req => requestHost req = want
    end

  fun allowHosts hosts =
    let
      val allowed = List.map lower hosts
      fun listed h = List.exists (fn a => a = h) allowed
      val bad = Http.text 400 "Bad Request"
    in
      fn (inner : handler) => fn (req : request) =>
        let
          val headerOk =
            case hostHeader req of
                SOME h => listed h
              | NONE => false
          val targetOk =
            case targetHost req of
                NONE => true
              | SOME (SOME h) => listed h
              | SOME NONE => false
        in
          if headerOk andalso targetOk then inner req else bad
        end
    end

  (* ---- request targets with one reading ---- *)

  fun plainTarget (req : request) =
    case #method req of
        "CONNECT" =>
          CharVector.all
            (fn c => Char.isAlphaNum c orelse Char.contains ".-_:[]" c) (#target req)
          andalso isSome (hostOfAuthority (#target req))
          andalso isSome (#port (Uri.splitAuthority (#target req)))
      | m => (m = "OPTIONS" andalso #target req = "*")
             orelse isSome (plainPathOf req)

  fun strictTarget (inner : handler) (req : request) =
    if plainTarget req then inner req else Http.text 400 "Bad Request"

  (* ---- request limits ---- *)

  fun limitTarget max (inner : handler) (req : request) =
    if String.size (#target req) > max
    then Http.text 414 "URI Too Long"
    else inner req

  (* Sizes are added with a ceiling so that the sum cannot overflow a 32-bit
     int however many fields there are. *)
  val sizeCeiling = 1073741823
  fun addCapped (a, b) =
    if a >= sizeCeiling orelse b >= sizeCeiling - a then sizeCeiling else a + b

  fun headerBytes hs =
    Headers.fold
      (fn (k, v, acc) =>
         addCapped (acc, addCapped (addCapped (String.size k, String.size v), 4)))
      0 hs

  fun limitHeaders { count, bytes } (inner : handler) (req : request) =
    let
      val hs = #headers req
    in
      if Headers.size hs > count orelse headerBytes hs > bytes
      then Http.text 431 "Request Header Fields Too Large"
      else inner req
    end

  (* ---- logging to a function sink ---- *)

  fun logWith (sink : string -> unit) fmt (inner : handler) (req : request) =
    let
      val res = inner req
      val () = sink (fmt (req, res))
    in
      res
    end

  fun logWithRaised (sink : string -> unit) { ok, raised } (inner : handler) (req : request) =
    let
      val res = inner req handle e => (sink (raised (req, e)); raise e)
      val () = sink (ok (req, res))
    in
      res
    end

  (* ---- static files, typed and framed ---- *)

  datatype key = Exact of string | Pattern of string

  fun staticWith { files : (key * string) list, typeOf : string -> string
                 , index : string option } =
    let
      datatype matcher = E of string | P of Glob.pattern
      val compiled =
        List.map (fn (Exact s, body) => (E s, body)
                   | (Pattern p, body) => (P (Glob.compile p), body))
                 files
      fun find path =
        let
          fun go [] = NONE
            | go ((E s, body) :: rest) = if s = path then SOME body else go rest
            | go ((P p, body) :: rest) =
                if Glob.matches p path then SOME body else go rest
        in
          go compiled
        end
      (* `typeOf` is the caller's and its result goes into a header field, so
         a path with a control character is never looked up. *)
      fun lookup path =
        if CharVector.exists isCtl path then NONE
        else
        case find path of
            SOME body => SOME (path, body)
          | NONE =>
              (case index of
                   NONE => NONE
                 | SOME name =>
                     if endsInSlash path
                     then (case find (path ^ name) of
                               SOME body => SOME (path ^ name, body)
                             | NONE => NONE)
                     else NONE)
    in
      fn (inner : handler) => fn (req : request) =>
        let
          val m = #method req
        in
          if m <> "GET" andalso m <> "HEAD" then inner req
          else
            case lookup (requestPath req) of
                NONE => inner req
              | SOME (path, body) =>
                  Http.response 200
                    (Headers.fromList
                       [ ("Content-Type", typeOf path)
                       , ("Content-Length", Int.toString (String.size body)) ])
                    (if m = "HEAD" then "" else body)
        end
    end

  (* ---- CORS (WHATWG Fetch, "CORS protocol" and "CORS-preflight fetch") ---- *)

  type cors =
    { allowOrigin : string -> bool
    , allowMethods : string list
    , allowHeaders : string list
    , exposeHeaders : string list
    , allowCredentials : bool
    , maxAge : int option }

  fun originIn origins (origin : string) = List.exists (fn x => x = origin) origins

  fun addAll fields hs =
    List.foldl (fn ((k, v), h) => Headers.set h k v) hs fields

  fun cors (cfg : cors) =
    let
      val allowedLower = List.map lower (#allowHeaders cfg)
      val wildcard = List.exists (fn h => h = "*") (#allowHeaders cfg)
      val credentials =
        if #allowCredentials cfg
        then [("Access-Control-Allow-Credentials", "true")]
        else []
      val expose =
        case #exposeHeaders cfg of
            [] => []
          | hs => [("Access-Control-Expose-Headers", String.concatWith ", " hs)]
      val maxAge =
        case #maxAge cfg of
            NONE => []
          | SOME n => [("Access-Control-Max-Age", Int.toString (Int.max (n, 0)))]
      val preflightVary =
        [ "Origin", "Access-Control-Request-Method"
        , "Access-Control-Request-Headers" ]
      fun varied names hs = List.foldl (fn (n, h) => varyAdd n h) hs names

      fun preflight (origin, allowed, reqHs) =
        let
          val wantMethod =
            case Headers.getAll reqHs "Access-Control-Request-Method" of
                [m] => SOME m
              | _ => NONE
          val wantHeaders = Headers.getList reqHs "Access-Control-Request-Headers"
          val methodOk =
            case wantMethod of
                SOME m => List.exists (fn a => a = m) (#allowMethods cfg)
              | NONE => false
          val headersOk =
            List.all
              (fn h => Headers.isToken h
                       andalso (wildcard
                                orelse List.exists (fn a => a = lower h) allowedLower))
              wantHeaders
          val allowHeaders =
            if wildcard
            then if #allowCredentials cfg
                 then (case wantHeaders of
                           [] => []
                         | hs => [("Access-Control-Allow-Headers",
                                   String.concatWith ", " hs)])
                 else [("Access-Control-Allow-Headers", "*")]
            else case #allowHeaders cfg of
                     [] => []
                   | hs => [("Access-Control-Allow-Headers", String.concatWith ", " hs)]
          val granted =
            if allowed andalso methodOk andalso headersOk
            then [("Access-Control-Allow-Origin", origin)]
                 @ credentials
                 @ [("Access-Control-Allow-Methods",
                     String.concatWith ", " (#allowMethods cfg))]
                 @ allowHeaders @ maxAge
            else []
        in
          Http.response 204
            (varied preflightVary (Headers.fromList granted)) ""
        end
    in
      fn (inner : handler) => fn (req : request) =>
        let
          val reqHs = #headers req
        in
          case Headers.getAll reqHs "Origin" of
              [origin] =>
                let
                  val allowed =
                    origin <> "" andalso Headers.isValidValue origin
                    andalso #allowOrigin cfg origin
                in
                  if #method req = "OPTIONS"
                     andalso Headers.has reqHs "Access-Control-Request-Method"
                  then preflight (origin, allowed, reqHs)
                  else
                    let
                      val res = inner req
                      val hs =
                        if allowed
                        then addAll ([("Access-Control-Allow-Origin", origin)]
                                     @ credentials @ expose)
                                    (#headers res)
                        else #headers res
                    in
                      withHeaders res (varyAdd "Origin" hs)
                    end
                end
            | _ =>
                let
                  val res = inner req
                in
                  withHeaders res (varyAdd "Origin" (#headers res))
                end
        end
    end

  (* ---- security and caching headers ---- *)

  type secure =
    { hsts : int option
    , frameOptions : string option
    , referrerPolicy : string option
    , noSniff : bool
    , csp : string option }

  val defaultSecure : secure =
    { hsts = NONE
    , frameOptions = SOME "DENY"
    , referrerPolicy = SOME "no-referrer"
    , noSniff = true
    , csp = NONE }

  fun secureHeaders ({ hsts, frameOptions, referrerPolicy, noSniff, csp } : secure) =
    let
      fun opt name v = Option.map (fn x => (name, x)) v
      val fields =
        List.mapPartial (fn x => x)
          [ Option.map
              (fn n => ("Strict-Transport-Security",
                        "max-age=" ^ Int.toString (Int.max (n, 0))))
              hsts
          , opt "X-Frame-Options" frameOptions
          , opt "Referrer-Policy" referrerPolicy
          , if noSniff then SOME ("X-Content-Type-Options", "nosniff") else NONE
          , opt "Content-Security-Policy" csp ]
    in
      mapHeaders
        (fn hs =>
           List.foldl
             (fn ((k, v), h) => if Headers.has h k then h else Headers.add h k v)
             hs fields)
    end

  fun cspBuild directives =
    String.concatWith "; "
      (List.map (fn (name, []) => name
                  | (name, sources) => name ^ " " ^ String.concatWith " " sources)
                directives)

  fun cspValid directives =
    let
      fun nameOk s =
        s <> "" andalso CharVector.all (fn c => Char.isAlphaNum c orelse c = #"-") s
      fun sourceOk s =
        s <> ""
        andalso CharVector.all
                  (fn c => Char.ord c > 32 andalso Char.ord c < 127
                           andalso c <> #";" andalso c <> #",")
                  s
    in
      List.all (fn (name, sources) => nameOk name andalso List.all sourceOk sources)
               directives
    end

  fun cacheControl value = defaultHeader "Cache-Control" value

  (* ---- HTTP-date (RFC 9110 5.6.7) ---- *)

  type httpDate =
    { year : int, month : int, day : int, hour : int, minute : int, second : int }

  val monthNames =
    Vector.fromList [ "Jan", "Feb", "Mar", "Apr", "May", "Jun"
                    , "Jul", "Aug", "Sep", "Oct", "Nov", "Dec" ]
  val shortDays = Vector.fromList ["Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"]
  val longDays =
    [ "Sunday", "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday" ]

  fun monthOf name =
    let
      fun go i =
        if i >= 12 then NONE
        else if Vector.sub (monthNames, i) = name then SOME (i + 1)
        else go (i + 1)
    in
      go 0
    end

  fun isShortDay name = Vector.exists (fn d => d = name) shortDays

  fun isLeap y = y mod 4 = 0 andalso (y mod 100 <> 0 orelse y mod 400 = 0)

  fun daysIn (y, m) =
    case m of
        2 => if isLeap y then 29 else 28
      | 4 => 30 | 6 => 30 | 9 => 30 | 11 => 30
      | _ => 31

  fun validDate ({ year, month, day, hour, minute, second } : httpDate) =
    year >= 0 andalso year <= 9999
    andalso month >= 1 andalso month <= 12
    andalso day >= 1 andalso day <= daysIn (year, month)
    andalso hour >= 0 andalso hour <= 23
    andalso minute >= 0 andalso minute <= 59
    andalso second >= 0 andalso second <= 60

  (* `len` decimal digits of s starting at i; len is at most 4. *)
  fun digits (s, i, len) =
    let
      fun go (k, acc) =
        if k >= len then SOME acc
        else
          let
            val c = String.sub (s, i + k)
          in
            if Char.isDigit c then go (k + 1, acc * 10 + (Char.ord c - 48)) else NONE
          end
    in
      if i + len > String.size s then NONE else go (0, 0)
    end

  (* "HH:MM:SS" at offset i. *)
  fun timeAt (s, i) =
    if i + 8 > String.size s
       orelse String.sub (s, i + 2) <> #":" orelse String.sub (s, i + 5) <> #":"
    then NONE
    else
      case (digits (s, i, 2), digits (s, i + 3, 2), digits (s, i + 6, 2)) of
          (SOME h, SOME m, SOME sec) => SOME (h, m, sec)
        | _ => NONE

  fun mkDate (SOME y, SOME mo, SOME d, SOME (h, mi, sec)) =
        let
          val date = { year = y, month = mo, day = d, hour = h, minute = mi, second = sec }
        in
          if validDate date then SOME date else NONE
        end
    | mkDate _ = NONE

  (* "Sun, 06 Nov 1994 08:49:37 GMT": 29 characters. *)
  fun parseImf s =
    if String.size s <> 29
       orelse not (isShortDay (String.substring (s, 0, 3)))
       orelse String.substring (s, 3, 2) <> ", "
       orelse String.sub (s, 7) <> #" " orelse String.sub (s, 11) <> #" "
       orelse String.sub (s, 16) <> #" "
       orelse String.substring (s, 25, 4) <> " GMT"
    then NONE
    else mkDate ( digits (s, 12, 4), monthOf (String.substring (s, 8, 3))
                , digits (s, 5, 2), timeAt (s, 17) )

  (* "Sunday, 06-Nov-94 08:49:37 GMT": the day name, ", ", then 22 characters.
     `century yy` turns the two-digit year into a full one. *)
  fun parseRfc850 century s =
    let
      val n = String.size s
      fun comma i =
        if i >= n orelse i > 9 then NONE
        else if String.sub (s, i) = #"," then SOME i
        else comma (i + 1)
    in
      case comma 0 of
          NONE => NONE
        | SOME c =>
            if n <> c + 24
               orelse not (List.exists (fn d => d = String.substring (s, 0, c)) longDays)
               orelse String.sub (s, c + 1) <> #" "
               orelse String.sub (s, c + 4) <> #"-" orelse String.sub (s, c + 8) <> #"-"
               orelse String.sub (s, c + 11) <> #" "
               orelse String.substring (s, c + 20, 4) <> " GMT"
            then NONE
            else mkDate ( Option.map century (digits (s, c + 9, 2))
                        , monthOf (String.substring (s, c + 5, 3))
                        , digits (s, c + 2, 2), timeAt (s, c + 12) )
      end

  (* "Sun Nov  6 08:49:37 1994": 24 characters, the day padded with a space. *)
  fun parseAsctime s =
    if String.size s <> 24
       orelse not (isShortDay (String.substring (s, 0, 3)))
       orelse String.sub (s, 3) <> #" " orelse String.sub (s, 7) <> #" "
       orelse String.sub (s, 10) <> #" " orelse String.sub (s, 19) <> #" "
    then NONE
    else
      let
        val day =
          if String.sub (s, 8) = #" " then digits (s, 9, 1) else digits (s, 8, 2)
      in
        mkDate ( digits (s, 20, 4), monthOf (String.substring (s, 4, 3))
               , day, timeAt (s, 11) )
      end

  fun parseDateWith century s =
    case parseImf s of
        SOME d => SOME d
      | NONE =>
          (case parseRfc850 century s of
               SOME d => SOME d
             | NONE => parseAsctime s)

  fun fixedCentury yy = if yy >= 70 then 1900 + yy else 2000 + yy

  fun parseHttpDate s = parseDateWith fixedCentury s

  fun parseHttpDateIn now s =
    let
      (* RFC 9110 5.6.7: a two-digit year more than 50 years ahead is the most
         recent past year with those digits. *)
      fun century yy =
        let
          val y = (now div 100) * 100 + yy
        in
          if y > now + 50 then y - 100 else y
        end
    in
      if now < 0 orelse now > 9999 then parseHttpDate s else parseDateWith century s
    end

  fun compareHttpDate (a : httpDate, b : httpDate) =
    let
      fun go [] = EQUAL
        | go ((x, y) :: rest) =
            (case Int.compare (x, y) of
                 EQUAL => go rest
               | other => other)
    in
      go [ (#year a, #year b), (#month a, #month b), (#day a, #day b)
         , (#hour a, #hour b), (#minute a, #minute b), (#second a, #second b) ]
    end

  (* Day of the week, 0 = Sunday, in the proleptic Gregorian calendar
     (Sakamoto's method: a table of month offsets and the leap-year terms). *)
  val monthOffsets = Vector.fromList [0, 3, 2, 5, 0, 3, 5, 1, 4, 6, 2, 4]
  fun weekday (y, m, d) =
    let
      val y' = if m < 3 then y - 1 else y
    in
      (y' + y' div 4 - y' div 100 + y' div 400 + Vector.sub (monthOffsets, m - 1) + d)
      mod 7
    end

  fun pad (width, n) = StringCvt.padLeft #"0" width (Int.toString n)

  fun formatHttpDate (date as { year, month, day, hour, minute, second } : httpDate) =
    if not (validDate date) then NONE
    else
      SOME (String.concat
              [ Vector.sub (shortDays, weekday (year, month, day)), ", "
              , pad (2, day), " ", Vector.sub (monthNames, month - 1), " "
              , pad (4, year), " ", pad (2, hour), ":", pad (2, minute), ":"
              , pad (2, second), " GMT" ])

  (* ---- entity tags and preconditions (RFC 9110 8.8.3, 13) ---- *)

  datatype tagList = AnyTag | Tags of (bool * string) list   (* (weak, opaque) *)

  fun isEtagChar c =
    let
      val b = Char.ord c
    in
      b = 33 orelse (b >= 35 andalso b <= 126) orelse b >= 128
    end

  (* `"*"` or `1#entity-tag`, with the empty list members RFC 9110 5.6.1 lets a
     recipient skip. NONE if anything else is there. *)
  fun parseTags s =
    let
      val n = String.size s
      fun ows i =
        if i < n andalso (String.sub (s, i) = #" " orelse String.sub (s, i) = #"\t")
        then ows (i + 1) else i
      fun opaqueEnd j =
        if j >= n then NONE
        else if String.sub (s, j) = #"\"" then SOME j
        else if isEtagChar (String.sub (s, j)) then opaqueEnd (j + 1)
        else NONE
      (* at the start of a member, or at separators before one *)
      fun member (i, acc) =
        let
          val i = ows i
        in
          if i >= n then finish acc
          else if String.sub (s, i) = #"," then member (i + 1, acc)
          else
            let
              val weak = i + 1 < n andalso String.sub (s, i) = #"W"
                         andalso String.sub (s, i + 1) = #"/"
              val q = if weak then i + 2 else i
            in
              if q < n andalso String.sub (s, q) = #"\""
              then (case opaqueEnd (q + 1) of
                        NONE => NONE
                      | SOME e =>
                          after (e + 1, (weak, String.substring (s, q + 1, e - q - 1)) :: acc))
              else NONE
            end
        end
      (* after a member: the end, or a comma *)
      and after (i, acc) =
        let
          val i = ows i
        in
          if i >= n then finish acc
          else if String.sub (s, i) = #"," then member (i + 1, acc)
          else NONE
        end
      and finish [] = NONE
        | finish acc = SOME (Tags (List.rev acc))
      val start = ows 0
      fun endOws i = if i > 0 andalso (String.sub (s, i - 1) = #" "
                                       orelse String.sub (s, i - 1) = #"\t")
                     then endOws (i - 1) else i
    in
      if start < n andalso String.sub (s, start) = #"*" andalso endOws n = start + 1
      then SOME AnyTag
      else member (0, [])
    end

  datatype precondition = Proceed | NotModified | PreconditionFailed

  fun evalPreconditions { method : string, headers : Headers.headers }
                        { exists : bool, etag : string option
                        , lastModified : string option } =
    let
      val isGetHead = method = "GET" orelse method = "HEAD"
      val current =
        case etag of
            NONE => NONE
          | SOME e => (case parseTags e of
                           SOME (Tags [t]) => SOME t
                         | _ => NONE)
      val modified = Option.mapPartial parseHttpDate lastModified
      (* NONE: no such field. SOME NONE: it is there but is not a tag list. *)
      fun tagField name = Option.map parseTags (Headers.getCombined headers name)
      fun dateField name =
        case Headers.getAll headers name of
            [v] => parseHttpDate v
          | _ => NONE
      (* steps 1 and 2 of RFC 9110 13.2.2 *)
      val matchOk =
        case tagField "If-Match" of
            SOME NONE => false
          | SOME (SOME AnyTag) => exists
          | SOME (SOME (Tags ts)) =>
              exists
              andalso (case current of
                           SOME (false, c) =>
                             List.exists (fn (w, opaque) => not w andalso opaque = c) ts
                         | _ => false)
          | NONE =>
              (case (dateField "If-Unmodified-Since", modified) of
                   (SOME d, SOME m) => exists andalso compareHttpDate (m, d) <> GREATER
                 | _ => true)
      val noneMatchFailed = if isGetHead then NotModified else PreconditionFailed
    in
      if not matchOk then PreconditionFailed
      else
        (* steps 3 and 4 *)
        case tagField "If-None-Match" of
            (* A list that cannot be read might name the current tag. GET and
               HEAD send the whole response; other methods change nothing. *)
            SOME NONE =>
              if exists andalso not isGetHead then PreconditionFailed else Proceed
          | SOME (SOME AnyTag) => if exists then noneMatchFailed else Proceed
          | SOME (SOME (Tags ts)) =>
              (case (exists, current) of
                   (true, SOME (_, c)) =>
                     if List.exists (fn (_, opaque) => opaque = c) ts
                     then noneMatchFailed
                     else Proceed
                 | _ => Proceed)
          | NONE =>
              if not isGetHead then Proceed
              else
                (case (dateField "If-Modified-Since", modified) of
                     (SOME d, SOME m) =>
                       if exists andalso compareHttpDate (m, d) <> GREATER
                       then NotModified
                       else Proceed
                   | _ => Proceed)
    end

  fun etag digest (inner : handler) (req : request) =
    let
      val res = inner req
    in
      if #method req <> "GET" orelse #status res <> 200
         orelse Headers.has (#headers res) "ETag"
      then res
      else
        let
          val d = digest (#body res)
        in
          if CharVector.all isEtagChar d
          then withHeaders res (Headers.add (#headers res) "ETag" ("\"" ^ d ^ "\""))
          else res
        end
    end

  (* Fields that describe the content a 304 does not carry. *)
  val contentFields =
    [ "content-length", "content-type", "content-encoding", "content-language"
    , "content-range", "transfer-encoding" ]

  fun conditional (inner : handler) (req : request) =
    let
      val m = #method req
    in
      if m <> "GET" andalso m <> "HEAD" then inner req
      else
        let
          val res = inner req
          val hs = #headers res
        in
          if #status res <> 200 then res
          else
            case evalPreconditions { method = m, headers = #headers req }
                   { exists = true, etag = Headers.get hs "ETag"
                   , lastModified = Headers.get hs "Last-Modified" } of
                Proceed => res
              | PreconditionFailed => Http.text 412 "Precondition Failed"
              | NotModified =>
                  Http.response 304
                    (Headers.filter
                       (fn (k, _) =>
                          let val l = lower k
                          in not (List.exists (fn c => c = l) contentFields) end)
                       hs)
                    ""
        end
    end

  (* ---- authentication (RFC 7617 Basic, RFC 6750 Bearer) ---- *)

  fun b64val c =
    if c >= #"A" andalso c <= #"Z" then Char.ord c - 65
    else if c >= #"a" andalso c <= #"z" then Char.ord c - 71
    else if c >= #"0" andalso c <= #"9" then Char.ord c + 4
    else if c = #"+" then 62
    else if c = #"/" then 63
    else ~1

  (* RFC 4648 section 4, canonical form only: padded to a multiple of four,
     no characters outside the alphabet, unused bits zero. *)
  fun base64Decode s =
    let
      val n = String.size s
      fun v i = b64val (String.sub (s, i))
      fun go (i, stop, acc) =
        if i >= stop then SOME acc
        else
          let
            val a = v i and b = v (i + 1) and c = v (i + 2) and d = v (i + 3)
          in
            if a < 0 orelse b < 0 orelse c < 0 orelse d < 0 then NONE
            else go (i + 4, stop,
                     Char.chr ((c mod 4) * 64 + d)
                     :: Char.chr ((b mod 16) * 16 + c div 4)
                     :: Char.chr (a * 4 + b div 16) :: acc)
          end
      fun done acc = SOME (String.implode (List.rev acc))
    in
      if n mod 4 <> 0 then NONE
      else if n = 0 then SOME ""
      else if String.sub (s, n - 1) <> #"=" then
        Option.mapPartial done (go (0, n, []))
      else
        case go (0, n - 4, []) of
            NONE => NONE
          | SOME acc =>
              let
                val a = v (n - 4) and b = v (n - 3)
              in
                if a < 0 orelse b < 0 then NONE
                else if String.sub (s, n - 2) = #"=" then
                  if b mod 16 <> 0 then NONE
                  else done (Char.chr (a * 4 + b div 16) :: acc)
                else
                  let
                    val c = v (n - 2)
                  in
                    if c < 0 orelse c mod 4 <> 0 then NONE
                    else done (Char.chr ((b mod 16) * 16 + c div 4)
                               :: Char.chr (a * 4 + b div 16) :: acc)
                  end
              end
    end

  (* `scheme 1*SP rest`: SOME rest if the scheme matches case-insensitively. *)
  fun credentialsOf scheme value =
    let
      val n = String.size value
      val k = String.size scheme
      fun spaces i = if i < n andalso String.sub (value, i) = #" " then spaces (i + 1) else i
    in
      if n <= k orelse lower (String.substring (value, 0, k)) <> scheme
         orelse String.sub (value, k) <> #" "
      then NONE
      else SOME (String.extract (value, spaces k, NONE))
    end

  fun parseBasic value =
    case credentialsOf "basic" value of
        NONE => NONE
      | SOME token =>
          (case base64Decode token of
               NONE => NONE
             | SOME pair =>
                 if token = "" orelse CharVector.exists isCtl pair then NONE
                 else
                   let
                     val n = String.size pair
                     fun colon i =
                       if i >= n then NONE
                       else if String.sub (pair, i) = #":" then SOME i
                       else colon (i + 1)
                   in
                     case colon 0 of
                         NONE => NONE
                       | SOME i =>
                           SOME { user = String.substring (pair, 0, i)
                                , password = String.extract (pair, i + 1, NONE) }
                   end)

  (* b64token = 1*( ALPHA / DIGIT / "-" / "." / "_" / "~" / "+" / "/" ) *"=" *)
  fun parseBearer value =
    case credentialsOf "bearer" value of
        NONE => NONE
      | SOME token =>
          let
            val n = String.size token
            fun isTokenChar c = Char.isAlphaNum c orelse Char.contains "-._~+/" c
            fun body i = if i < n andalso isTokenChar (String.sub (token, i))
                         then body (i + 1) else i
            fun pads i = if i < n andalso String.sub (token, i) = #"=" then pads (i + 1) else i
            val b = body 0
          in
            if b > 0 andalso pads b = n then SOME token else NONE
          end

  (* A quoted-string (RFC 9110 5.6.4) holding the text without its control
     characters. *)
  fun quoted s =
    "\""
    ^ String.translate
        (fn c => if isCtl c then ""
                 else if c = #"\"" orelse c = #"\\" then "\\" ^ String.str c
                 else String.str c)
        s
    ^ "\""

  fun unauthorized challenge =
    let
      val res = Http.text 401 "Unauthorized"
    in
      withHeaders res (Headers.add (#headers res) "WWW-Authenticate" challenge)
    end

  fun basicAuth { realm, check } =
    let
      val deny = unauthorized ("Basic realm=" ^ quoted realm ^ ", charset=\"UTF-8\"")
    in
      fn (inner : handler) => fn (req : request) =>
        case Headers.getAll (#headers req) "Authorization" of
            [value] =>
              (case parseBasic value of
                   SOME creds => if check creds then inner req else deny
                 | NONE => deny)
          | _ => deny
    end

  fun bearerAuth { realm, check } =
    let
      val challenge = "Bearer realm=" ^ quoted realm
      val missing = unauthorized challenge
      val invalid = unauthorized (challenge ^ ", error=\"invalid_token\"")
    in
      fn (inner : handler) => fn (req : request) =>
        case Headers.getAll (#headers req) "Authorization" of
            [] => missing
          | [value] =>
              (case credentialsOf "bearer" value of
                   NONE => missing
                 | SOME _ =>
                     (case parseBearer value of
                          SOME token => if check token then inner req else invalid
                        | NONE => invalid))
          | _ => invalid
    end

  (* ---- request shaping ---- *)

  fun mount prefix (sub : handler) =
    let
      val p = stripTrailingSlashes prefix
      val k = String.size p
    in
      fn (inner : handler) => fn (req : request) =>
        let
          val u = targetParts req
          (* RFC 3986 6.2.2: escapes of unreserved characters decoded, then dot
             segments removed; the result is still an encoded path. *)
          val path = removeDotsLinear (Percent.normalize (#path u))
        in
          if not (isUnder p path) then inner req
          else
            let
              val rest = String.extract (path, k, NONE)
              val u' = { scheme = #scheme u, authority = #authority u
                       , path = if rest = "" then "/" else rest
                       , query = #query u, fragment = #fragment u }
            in
              sub (withTarget req (Uri.toString u'))
            end
        end
    end

  fun autoHead (inner : handler) (req : request) =
    if #method req <> "HEAD" then inner req
    else
      let
        val res = inner (withMethod req "GET")
        val hs = #headers res
        val hs' =
          if Headers.has hs "Content-Length" orelse Headers.has hs "Transfer-Encoding"
             orelse not (Status.allowsBody (#status res))
          then hs
          else Headers.add hs "Content-Length" (Int.toString (String.size (#body res)))
      in
        { version = #version res, status = #status res, reason = #reason res
        , headers = hs', body = "" }
      end

  val overrideHeader = "X-HTTP-Method-Override"

  fun methodOverride (inner : handler) (req : request) =
    if #method req <> "POST" then inner req
    else
      case Headers.getAll (#headers req) overrideHeader of
          [value] =>
            let
              val m = String.map Char.toUpper value
            in
              if m = "PUT" orelse m = "PATCH" orelse m = "DELETE"
              then inner (withMethod
                            (withReqHeaders req (Headers.remove (#headers req) overrideHeader))
                            m)
              else inner req
            end
        | _ => inner req

  (* Visible ASCII without the backslash, which browsers read as a slash. *)
  fun plainVisible s =
    CharVector.all (fn c => Char.ord c > 32 andalso Char.ord c < 127 andalso c <> #"\\") s

  fun trailingSlash { add } (inner : handler) (req : request) =
    let
      val u = Http.targetUri req
      val path = #path u
      val n = String.size path
      val simple =
        not (isSome (#scheme u)) andalso not (isSome (#authority u))
        andalso not (isSome (#fragment u))
        andalso n > 0 andalso String.sub (path, 0) = #"/"
        andalso plainVisible path
        andalso (case #query u of NONE => true | SOME q => plainVisible q)
      val endsInSlash = n > 0 andalso String.sub (path, n - 1) = #"/"
    in
      if not simple orelse (if add then endsInSlash else not endsInSlash orelse n = 1)
      then inner req
      else
        let
          (* The path starts with exactly one slash: with two, Uri.parse would
             have read an authority. So the Location cannot name another site. *)
          val body = String.extract (path, 1, NONE)
          val body' = if add then body ^ "/" else stripTrailingSlashes body
          val query = case #query u of NONE => "" | SOME q => "?" ^ q
        in
          Http.redirectWith 308 ("/" ^ body' ^ query)
        end
    end

  fun httpsRedirect (inner : handler) (req : request) =
    case Headers.getList (#headers req) "X-Forwarded-Proto" of
        [] => inner req
      | proto :: _ =>
          if lower proto <> "http" then inner req
          else
            let
              val target = #target req
              val host =
                case Headers.getAll (#headers req) "Host" of
                    [h] => h
                  | _ => ""
              val hostOk =
                host <> "" andalso Http.hostOk req
                andalso CharVector.all
                          (fn c => Char.isAlphaNum c orelse Char.contains ".-_:[]" c)
                          host
              val host' =
                if String.isSuffix ":80" host
                then String.substring (host, 0, String.size host - 3)
                else host
            in
              if hostOk andalso host' <> "" andalso String.isPrefix "/" target
                 andalso plainVisible target
              then Http.redirectWith 308 ("https://" ^ host' ^ target)
              else Http.text 400 "Bad Request"
            end

  (* ---- access log and request ids ---- *)

  datatype logFormat = Common | Combined | JsonLine

  val hexDigits = "0123456789abcdef"
  fun hex2 b =
    String.implode [String.sub (hexDigits, b div 16), String.sub (hexDigits, b mod 16)]

  (* For the quoted fields of a Common/Combined line: the quote and the
     backslash get a backslash, and bytes outside visible ASCII become \xhh,
     so that one request is always one line with the same number of fields. *)
  fun logEscape s =
    String.translate
      (fn c =>
         let
           val b = Char.ord c
         in
           if c = #"\"" orelse c = #"\\" then "\\" ^ String.str c
           else if b < 32 orelse b >= 127 then "\\x" ^ hex2 b
           else String.str c
         end)
      s

  (* The two fields that are not in quotes. The client address is one word, so
     a space in it is escaped; the time stands in brackets, so those are. An
     empty field is written "-" to keep its place. *)
  fun logBare isDelimiter s =
    if s = "" then "-"
    else
      String.translate
        (fn c => if isDelimiter c then "\\x" ^ hex2 (Char.ord c)
                 else logEscape (String.str c))
        s
  val logRemote = logBare (fn c => c = #" ")
  val logTime = logBare (fn c => c = #"[" orelse c = #"]")

  (* Well-formed UTF-8 (RFC 3629 section 4), checked in one pass. *)
  fun utf8Ok s =
    let
      val n = String.size s
      fun b i = Char.ord (String.sub (s, i))
      fun cont (i, lo, hi) = i < n andalso b i >= lo andalso b i <= hi
      fun go i =
        if i >= n then true
        else
          let
            val c = b i
          in
            if c < 128 then go (i + 1)
            else if c >= 194 andalso c <= 223
            then cont (i + 1, 128, 191) andalso go (i + 2)
            else if c >= 224 andalso c <= 239
            then cont (i + 1, if c = 224 then 160 else 128, if c = 237 then 159 else 191)
                 andalso cont (i + 2, 128, 191) andalso go (i + 3)
            else if c >= 240 andalso c <= 244
            then cont (i + 1, if c = 240 then 144 else 128, if c = 244 then 143 else 191)
                 andalso cont (i + 2, 128, 191) andalso cont (i + 3, 128, 191)
                 andalso go (i + 4)
            else false
          end
    in
      go 0
    end

  (* A JSON string (RFC 8259 section 7). Text that is not UTF-8 has each byte
     above 127 written as \u00hh, so the line is always valid JSON. *)
  fun jsonString s =
    let
      val keepHigh = utf8Ok s
    in
      "\""
      ^ String.translate
          (fn c =>
             let
               val b = Char.ord c
             in
               if c = #"\"" orelse c = #"\\" then "\\" ^ String.str c
               else if b < 32 orelse b = 127 orelse (b >= 128 andalso not keepHigh)
               then "\\u00" ^ hex2 b
               else String.str c
             end)
          s
      ^ "\""
    end

  fun accessLine (format, time, remote, req : request, status, bytes) =
    let
      val hs = #headers req
      val requestLine = #method req ^ " " ^ #target req ^ " " ^ #version req
      fun quotedField name =
        case Headers.get hs name of
            NONE => "\"-\""
          | SOME v => "\"" ^ logEscape v ^ "\""
      fun common () =
        String.concat
          [ logRemote remote, " - - [", logTime time, "] \""
          , logEscape requestLine, "\" ", Int.toString status, " "
          , if bytes = 0 then "-" else Int.toString bytes ]
      fun jsonField name =
        case Headers.get hs name of
            NONE => "null"
          | SOME v => jsonString v
    in
      case format of
          Common => common ()
        | Combined =>
            String.concat
              [ common (), " ", quotedField "Referer", " ", quotedField "User-Agent" ]
        | JsonLine =>
            String.concat
              [ "{\"time\":", jsonString time, ",\"remote\":", jsonString remote
              , ",\"method\":", jsonString (#method req)
              , ",\"target\":", jsonString (#target req)
              , ",\"version\":", jsonString (#version req)
              , ",\"status\":", Int.toString status
              , ",\"bytes\":", Int.toString bytes
              , ",\"referer\":", jsonField "Referer"
              , ",\"userAgent\":", jsonField "User-Agent", "}" ]
    end

  fun accessLog { sink : string -> unit, format, time : request -> string
                , remote : request -> string } (inner : handler) (req : request) =
    let
      fun line (status, bytes) =
        accessLine (format, time req, remote req, req, status, bytes)
      val res = inner req handle e => (sink (line (500, 0)); raise e)
      val () = sink (line (#status res, String.size (#body res)))
    in
      res
    end

  fun requestIdOk s =
    let
      val n = String.size s
    in
      n >= 1 andalso n <= 128
      andalso CharVector.all
                (fn c => Char.isAlphaNum c orelse Char.contains "-_.:+/=" c) s
    end

  fun requestId { header, next : unit -> string } (inner : handler) (req : request) =
    let
      val id =
        case Headers.getAll (#headers req) header of
            [v] => if requestIdOk v then v else next ()
          | _ => next ()
      val res = inner (withReqHeaders req (Headers.set (#headers req) header id))
    in
      withHeaders res (Headers.set (#headers res) header id)
    end
end
