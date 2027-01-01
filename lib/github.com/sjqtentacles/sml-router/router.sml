(* router.sml -- pure method+path routing with parameter capture. *)

structure Router :> ROUTER =
struct
  type params = (string * string) list
  type handler = Http.request -> params -> Http.response

  (* `anyMethod` marks a route built by `any`; `name` is set by `named`. *)
  type route =
    { method : string, pattern : string, handler : handler
    , anyMethod : bool, name : string option }

  datatype slashPolicy = Ignore | Strict | Redirect

  datatype outcome =
      Found of handler * params
    | MethodNotAllowed of string list
    | NotFound

  (* A pattern split and decoded once. `Lit (d, l)`: the decoded segment and
     the same with ASCII letters lowered. *)
  datatype seg = Lit of string * string | Param of string | Wild of string

  type croute =
    { method : string, anyMethod : bool, segs : seg list, trail : bool
    , handler : handler }

  (* `legacy` is true for the options of `make`; `match` then runs the
     original string matcher. `compiled` is filled on the first `resolve`. *)
  type router =
    { routes : route list, slash : slashPolicy, caseSensitive : bool
    , legacy : bool, compiled : croute list option ref }

  exception Pattern of string

  fun upper s = String.map Char.toUpper s

  (* split a path into non-empty segments; "/" -> [] *)
  fun segments path =
    List.filter (fn s => s <> "") (String.fields (fn c => c = #"/") path)

  fun isWildcard p = String.isPrefix "*" p

  (* a wildcard takes the rest of the path, so nothing can follow it *)
  fun misplacedWildcard (p :: (ps as _ :: _)) =
        isWildcard p orelse misplacedWildcard ps
    | misplacedWildcard _ = false

  fun route m p h =
    if misplacedWildcard (segments p) then raise Pattern p
    else { method = upper m, pattern = p, handler = h
         , anyMethod = false, name = NONE }
  fun get p h = route "GET" p h
  fun post p h = route "POST" p h
  fun put p h = route "PUT" p h
  fun del p h = route "DELETE" p h

  fun make routes : router =
    { routes = routes, slash = Ignore, caseSensitive = true
    , legacy = true, compiled = ref NONE }

  fun matchPattern pattern path =
    let
      val pats = segments pattern
      (* decode after splitting, so an escaped slash stays in its segment *)
      val segs = List.map Percent.decode (segments path)

      fun go ([], []) acc = SOME (List.rev acc)
        | go (p :: ps, ss) acc =
            if isWildcard p
            then
              (* wildcard: capture the rest of the path (with slashes) *)
              let
                val name = String.extract (p, 1, NONE)
                val rest = String.concatWith "/" ss
              in
                case ps of
                    [] => SOME (List.rev ((name, rest) :: acc))
                  | _ => NONE   (* wildcard must be the last pattern segment *)
              end
            else
              (case ss of
                   [] => NONE
                 | (s :: ss') =>
                     if String.size p > 0 andalso String.sub (p, 0) = #":"
                     then go (ps, ss') ((String.extract (p, 1, NONE), s) :: acc)
                     else if Percent.decode p = s then go (ps, ss') acc
                     else NONE)
        | go ([], _ :: _) _ = NONE
    in
      go (pats, segs) []
    end

  (* ---- compiled matcher (used by `resolve` and everything built on it) ---- *)

  fun lower s = String.map Char.toLower s

  fun isParam p = String.size p > 0 andalso String.sub (p, 0) = #":"

  fun captureName p = String.extract (p, 1, NONE)

  fun compileSeg p =
    if isWildcard p then Wild (captureName p)
    else if isParam p then Param (captureName p)
    else let val d = Percent.decode p in Lit (d, lower d) end

  (* ends in "/" and is not the root *)
  fun hasTrail s =
    let val n = String.size s
    in
      n > 0 andalso String.sub (s, n - 1) = #"/"
      andalso CharVector.exists (fn c => c <> #"/") s
    end

  fun compile (r : route) : croute =
    { method = #method r, anyMethod = #anyMethod r
    , segs = List.map compileSeg (segments (#pattern r))
    , trail = hasTrail (#pattern r), handler = #handler r }

  fun compiledOf (router : router) =
    case !(#compiled router) of
        SOME cs => cs
      | NONE =>
          let val cs = List.map compile (#routes router)
          in #compiled router := SOME cs; cs end

  (* Same answers as `matchPattern` when `caseSens` and not `strict`. *)
  fun matchCompiled caseSens strict (segs, pathTrail) (pats, patTrail) =
    let
      fun go ([], []) acc =
            if strict andalso patTrail <> pathTrail then NONE
            else SOME (List.rev acc)
        | go (Wild name :: _, ss) acc =
            let
              val rest = String.concatWith "/" ss
              val rest =
                if strict andalso pathTrail andalso not (List.null ss)
                then rest ^ "/" else rest
            in
              SOME (List.rev ((name, rest) :: acc))
            end
        | go (_, []) _ = NONE
        | go ([], _ :: _) _ = NONE
        | go (Param name :: ps, s :: ss) acc = go (ps, ss) ((name, s) :: acc)
        | go (Lit (d, l) :: ps, s :: ss) acc =
            if (if caseSens then d = s else l = lower s)
            then go (ps, ss) acc
            else NONE
    in
      go (pats, segs) []
    end

  (* Stable merge sort by key that keeps the first of equal keys; linear
     stack, O(n log n). *)
  fun sortDistinctBy (key : 'a -> string) (xs : 'a list) : 'a list =
    let
      fun merge ([], ys) acc = List.revAppend (acc, ys)
        | merge (xs, []) acc = List.revAppend (acc, xs)
        | merge (x :: xs, y :: ys) acc =
            (case String.compare (key x, key y) of
                 LESS => merge (xs, y :: ys) (x :: acc)
               | GREATER => merge (x :: xs, ys) (y :: acc)
               | EQUAL => merge (x :: xs, ys) acc)
      fun pairs (a :: b :: rest) acc = pairs rest (merge (a, b) [] :: acc)
        | pairs [a] acc = List.rev (a :: acc)
        | pairs [] acc = List.rev acc
      fun loop [] = []
        | loop [run] = run
        | loop runs = loop (pairs runs [])
    in
      loop (List.map (fn x => [x]) xs)
    end

  fun sortDistinct xs = sortDistinctBy (fn s => s) xs

  fun splitPath path = (List.map Percent.decode (segments path), hasTrail path)

  fun matcherFor (router : router) path =
    matchCompiled (#caseSensitive router) (#slash router <> Ignore)
      (splitPath path)

  fun resolve (router : router) { method, path } =
    let
      val m = upper method
      val cs = compiledOf router
      val try = matcherFor router path
      fun first [] = NONE
        | first ((c : croute) :: rest) =
            if #anyMethod c orelse #method c = m
            then
              (case try (#segs c, #trail c) of
                   SOME ps => SOME (#handler c, ps)
                 | NONE => first rest)
            else first rest
      fun others [] acc = acc
        | others ((c : croute) :: rest) acc =
            if #anyMethod c orelse #method c = m then others rest acc
            else
              (case try (#segs c, #trail c) of
                   SOME _ => others rest (#method c :: acc)
                 | NONE => others rest acc)
    in
      case first cs of
          SOME x => Found x
        | NONE =>
            (case sortDistinct (others cs []) of
                 [] => NotFound
               | ms => MethodNotAllowed ms)
    end

  fun match (router : router) { method, path } =
    if #legacy router
    then
      let
        val m = upper method
        fun loop [] = NONE
          | loop ((r : route) :: rs) =
              if #method r = m orelse #anyMethod r
              then
                (case matchPattern (#pattern r) path of
                     SOME ps => SOME (#handler r, ps)
                   | NONE => loop rs)
              else loop rs
      in
        loop (#routes router)
      end
    else
      (case resolve router { method = method, path = path } of
           Found x => SOME x
         | _ => NONE)

  (* An origin-form target ("/path?query") is a path, never a URI reference:
     a generic URI parser would take the "x" of "//x/y" for an authority. *)
  fun requestPath (req : Http.request) =
    let val target = #target req
    in
      if String.isPrefix "/" target
      then Substring.string
             (Substring.takel (fn c => c <> #"?" andalso c <> #"#")
                (Substring.full target))
      else #path (Http.targetUri req)
    end

  fun dispatch router onMiss (req : Http.request) =
    let
      val path = requestPath req
    in
      case match router { method = #method req, path = path } of
          SOME (h, ps) => h req ps
        | NONE => onMiss req
    end

  (* ---- method helpers ---- *)

  fun patch p h = route "PATCH" p h
  fun head p h = route "HEAD" p h
  fun options p h = route "OPTIONS" p h

  fun any p h : route =
    if misplacedWildcard (segments p) then raise Pattern p
    else { method = "*", pattern = p, handler = h
         , anyMethod = true, name = NONE }

  fun methods ms p h = List.map (fn m => route m p h) ms

  (* ---- pattern checks ---- *)

  fun checkPattern p =
    let
      val segs = segments p
      fun isCapture s = isWildcard s orelse isParam s
      val names = List.map captureName (List.filter isCapture segs)
      (* sorted with duplicates kept, to find a repeated name in one pass *)
      val tagged =
        let
          fun number ([], _) acc = List.rev acc
            | number (n :: ns, i) acc =
                number (ns, i + 1) ((n ^ "/" ^ Int.toString i, n) :: acc)
        in
          List.map (fn (_, n) => n)
            (sortDistinctBy (fn (k, _) => k) (number (names, 0) []))
        end
      fun repeated (a :: (rest as b :: _)) =
            if a = b then SOME a else repeated rest
        | repeated _ = NONE
    in
      if misplacedWildcard segs
      then SOME "a *wildcard is not the last segment"
      else if List.exists (fn n => n = "") names
      then SOME "a capture has no name"
      else
        case repeated tagged of
            SOME n => SOME ("capture name used twice: " ^ n)
          | NONE => NONE
    end

  (* ---- parameter accessors ---- *)

  fun param (ps : params) k =
    case List.find (fn (a, _) => a = k) ps of
        SOME (_, v) => SOME v
      | NONE => NONE

  fun paramOr ps k default =
    case param ps k of SOME v => v | NONE => default

  (* Decimal text to int within the 32-bit range, with no arithmetic that can
     overflow a 32-bit int: the value is built as a negative number. *)
  fun intOfText s =
    let
      val n = String.size s
      val neg = n > 0 andalso (String.sub (s, 0) = #"-" orelse String.sub (s, 0) = #"~")
      val digits = if neg then String.extract (s, 1, NONE) else s
      fun stripZeros i =
        if i + 1 < String.size digits andalso String.sub (digits, i) = #"0"
        then stripZeros (i + 1) else i
    in
      if digits = "" orelse not (CharVector.all Char.isDigit digits) then NONE
      else
        let
          val sig' = String.extract (digits, stripZeros 0, NONE)
          val len = String.size sig'
          val limit = if neg then "2147483648" else "2147483647"
        in
          if len > 10 orelse (len = 10 andalso sig' > limit) then NONE
          else
            let
              val negative =
                CharVector.foldl
                  (fn (c, acc) => acc * 10 - (Char.ord c - Char.ord #"0")) 0 sig'
            in
              SOME (if neg then negative else ~negative)
            end
        end
    end

  fun paramInt ps k =
    case param ps k of SOME v => intOfText v | NONE => NONE

  (* ---- dot-segment removal (RFC 3986 5.2.4) ---- *)

  (* 0: ordinary segment, 1: ".", 2: "..", counting escaped dots *)
  fun dotKind f =
    if String.size f > 6 then 0
    else
      case Percent.decode f of
          "." => 1
        | ".." => 2
        | _ => 0

  (* The RFC works on an input buffer and an output buffer of characters.
     Here the input is the list of "/"-separated fields and the output a
     reversed list of pieces, each "/segment" (or a bare first segment of a
     relative path), so "remove the last output segment" is dropping one
     piece and the whole thing is linear. Rule letters are the RFC's. *)
  fun normalizePath path =
    let
      fun pop [] = []
        | pop (_ :: t) = t
      (* the input begins with "/" followed by field f *)
      fun slash ([], out) = out
        | slash (f :: rest, out) =
            (case dotKind f of
                 0 => slash (rest, ("/" ^ f) :: out)               (* E *)
               | k =>
                   let val out' = if k = 2 then pop out else out   (* B, C *)
                   in
                     case rest of
                         [] => "/" :: out'
                       | _ => slash (rest, out')
                   end)
      (* the input begins with field f, no slash before it *)
      fun start ([], out) = out
        | start ([f], out) =
            if f = "" orelse dotKind f <> 0 then out               (* D *)
            else f :: out
        | start (f :: rest, out) =
            if dotKind f <> 0 then start (rest, out)               (* A *)
            else if f = "" then slash (rest, out)
            else slash (rest, f :: out)                            (* E *)
    in
      String.concat
        (List.rev (start (String.fields (fn c => c = #"/") path, [])))
    end

  (* ---- options ---- *)

  fun makeWith { trailingSlash, caseSensitive } routes : router =
    { routes = routes, slash = trailingSlash, caseSensitive = caseSensitive
    , legacy = (trailingSlash = Ignore andalso caseSensitive)
    , compiled = ref NONE }

  (* ---- standard dispatch ---- *)

  fun withAutomatic [] = []
    | withAutomatic ms =
        sortDistinct
          ("OPTIONS" ::
           (if List.exists (fn m => m = "GET") ms then "HEAD" :: ms else ms))

  fun allowedMethods (router : router) path =
    let
      val try = matcherFor router path
      fun collect [] acc = acc
        | collect ((c : croute) :: rest) acc =
            if #anyMethod c then collect rest acc
            else
              (case try (#segs c, #trail c) of
                   SOME _ => collect rest (#method c :: acc)
                 | NONE => collect rest acc)
    in
      withAutomatic (collect (compiledOf router) [])
    end

  fun allMethods (router : router) =
    withAutomatic
      (List.map #method
         (List.filter (fn (r : route) => not (#anyMethod r)) (#routes router)))

  (* The path with its trailing slash added or removed, for a `Location`
     header; NONE for the root. It is rebuilt from the non-empty segments, so
     it begins with exactly one "/": a value beginning "//" would be read as
     a network-path reference (RFC 3986 4.2), that is, as another host. *)
  fun otherSlashForm path =
    case segments path of
        [] => NONE
      | segs =>
          let val joined = "/" ^ String.concatWith "/" segs
          in SOME (if hasTrail path then joined else joined ^ "/") end

  (* the query of a request-target, without "?" and without a fragment *)
  fun targetQuery target =
    let
      val (_, q) = Substring.splitl (fn c => c <> #"?") (Substring.full target)
    in
      if Substring.isEmpty q then NONE
      else SOME (Substring.string
                   (Substring.takel (fn c => c <> #"#") (Substring.triml 1 q)))
    end

  (* A header value must not carry controls, spaces or non-ASCII bytes. *)
  fun headerSafe s =
    Percent.encodeWith (fn c => Char.ord c > 32 andalso Char.ord c < 127) s

  (* The path of a `Location`: as above, and "\" is escaped too, because
     browsers read it as "/" (WHATWG URL, special schemes). *)
  fun locationPathSafe s =
    Percent.encodeWith
      (fn c => Char.ord c > 32 andalso Char.ord c < 127 andalso c <> #"\\") s

  fun emptied ({ version, status, reason, headers, ... } : Http.response)
      : Http.response =
    { version = version, status = status, reason = reason
    , headers = headers, body = "" }

  fun allowResponse code ms extra =
    Http.response code
      (Headers.fromList (("Allow", String.concatWith ", " ms) :: extra)) ""

  (* The first route, in order, that `want` accepts and whose pattern
     matches the path. *)
  fun firstRoute (router : router) path want =
    let
      val try = matcherFor router path
      fun first [] = NONE
        | first ((c : croute) :: rest) =
            if want c
            then
              (case try (#segs c, #trail c) of
                   SOME ps => SOME (#handler c, ps)
                 | NONE => first rest)
            else first rest
    in
      first (compiledOf router)
    end

  (* What `dispatchStd` runs for a method, compared exactly (RFC 9110 9.1:
     methods are case-sensitive). HEAD: a route built for HEAD if one
     matches, else whatever GET would run, so HEAD and GET describe the same
     resource. *)
  fun findStd router m path =
    let
      fun forMethod name (c : croute) = #anyMethod c orelse #method c = name
    in
      if m = "HEAD"
      then
        (case firstRoute router path
                (fn c => not (#anyMethod c) andalso #method c = "HEAD") of
             NONE => firstRoute router path (forMethod "GET")
           | found => found)
      else firstRoute router path (forMethod m)
    end

  fun dispatchStd (router : router) onMiss (req : Http.request) =
    let
      val m = #method req
      val target = #target req
      fun routed () =
        let
          val path = normalizePath (requestPath req)
          fun redirect () =
            if #slash router <> Redirect then NONE
            else
              case otherSlashForm path of
                  NONE => NONE
                | SOME other =>
                    if Option.isSome (findStd router m other)
                    then
                      SOME (Http.redirectWith 308
                              (locationPathSafe other
                               ^ (case targetQuery target of
                                      NONE => ""
                                    | SOME q => "?" ^ headerSafe q)))
                    else NONE
        in
          case findStd router m path of
              SOME (h, ps) =>
                (* RFC 9110 9.3.2: no content in any answer to HEAD *)
                if m = "HEAD" then emptied (h req ps) else h req ps
            | NONE =>
                (case redirect () of
                     SOME res => res
                   | NONE =>
                       (* no route ran, so every method listed is another one *)
                       (case allowedMethods router path of
                            [] => onMiss req
                          | ms =>
                              if m = "OPTIONS" then allowResponse 204 ms []
                              else allowResponse 405 ms
                                     [("Content-Length", "0")]))
        end
    in
      if target = "*"
      then
        (* asterisk-form (RFC 9112 3.2.4): the server as a whole, not a path *)
        if m = "OPTIONS"
        then
          (case allMethods router of
               [] => onMiss req
             | ms => allowResponse 204 ms [])
        else onMiss req
      else if m = "CONNECT" andalso not (String.isPrefix "/" target)
      then onMiss req   (* authority-form (RFC 9112 3.2.3): "host:port" *)
      else routed ()
    end

  (* ---- composition ---- *)

  fun joinPattern pre pat =
    let
      fun isSlash c = c = #"/"
      val pre' = Substring.string (Substring.dropr isSlash (Substring.full pre))
      val pat' = Substring.string (Substring.dropl isSlash (Substring.full pat))
    in
      if pat' = "" then (if pre' = "" then "/" else pre')
      else pre' ^ "/" ^ pat'
    end

  fun prefix pre (rs : route list) : route list =
    List.map
      (fn { method, pattern, handler, anyMethod, name } =>
         let val p = joinPattern pre pattern
         in
           if misplacedWildcard (segments p) then raise Pattern p
           else { method = method, pattern = p, handler = handler
                , anyMethod = anyMethod, name = name }
         end)
      rs

  fun wrap layer (rs : route list) : route list =
    List.map
      (fn { method, pattern, handler, anyMethod, name } =>
         { method = method, pattern = pattern
         , handler = (fn req => fn ps => layer (fn r => handler r ps) req)
         , anyMethod = anyMethod, name = name })
      rs

  fun append (a : router) (b : router) : router =
    { routes = #routes a @ #routes b, slash = #slash a
    , caseSensitive = #caseSensitive a, legacy = #legacy a
    , compiled = ref NONE }

  (* ---- introspection ---- *)

  fun routes (router : router) =
    List.map (fn (r : route) => { method = #method r, pattern = #pattern r })
      (#routes router)

  fun toString (router : router) =
    String.concat
      (List.foldl
         (fn (r : route, acc) =>
            (if #anyMethod r then "any" else #method r)
            :: " " :: #pattern r :: "\n" :: acc)
         [] (List.rev (#routes router)))

  fun toOpenApiPath pattern =
    String.concatWith "/"
      (List.map
         (fn s => if isWildcard s orelse isParam s
                  then "{" ^ captureName s ^ "}" else s)
         (String.fields (fn c => c = #"/") pattern))

  (* ---- reverse routing ---- *)

  fun build pattern (ps : params) =
    let
      (* first pair per name, sorted, for a binary search: a pattern with n
         captures and n params costs O(n log n), not n * n *)
      val table = Vector.fromList (sortDistinctBy (fn (k, _) => k) ps)
      fun look k =
        let
          fun go (lo, hi) =
            if lo >= hi then NONE
            else
              let
                val mid = lo + (hi - lo) div 2
                val (a, v) = Vector.sub (table, mid)
              in
                case String.compare (k, a) of
                    EQUAL => SOME v
                  | LESS => go (lo, mid)
                  | GREATER => go (mid + 1, hi)
              end
        in
          go (0, Vector.length table)
        end
      fun usable v = v <> "" andalso v <> "." andalso v <> ".."
      (* acc: pieces of the result, reversed *)
      fun wild v acc =
        if v = "" then SOME acc
        else
          let
            fun each [] acc = SOME acc
              | each (f :: fs) acc =
                  if usable f then each fs (Percent.encode f :: "/" :: acc)
                  else NONE
          in
            each (String.fields (fn c => c = #"/") v) acc
          end
      fun go [] acc = SOME (acc, false)
        | go (p :: rest) acc =
            if isWildcard p
            then
              (case (rest, look (captureName p)) of
                   ([], SOME v) =>
                     (case wild v acc of
                          SOME acc' => SOME (acc', true)
                        | NONE => NONE)
                 | _ => NONE)
            else if isParam p
            then
              (case look (captureName p) of
                   SOME v =>
                     if usable v then go rest (Percent.encode v :: "/" :: acc)
                     else NONE
                 | NONE => NONE)
            else go rest (p :: "/" :: acc)
    in
      case go (segments pattern) [] of
          NONE => NONE
        | SOME ([], _) => SOME "/"
        | SOME (acc, endsInWildcard) =>
            SOME (String.concat
                    (List.rev (if hasTrail pattern andalso not endsInWildcard
                               then "/" :: acc else acc)))
    end

  fun named n ({ method, pattern, handler, anyMethod, ... } : route) : route =
    { method = method, pattern = pattern, handler = handler
    , anyMethod = anyMethod, name = SOME n }

  fun routeName (r : route) = #name r

  fun urlFor (router : router) n ps =
    case List.find (fn (r : route) => #name r = SOME n) (#routes router) of
        SOME r => build (#pattern r) ps
      | NONE => NONE
end
