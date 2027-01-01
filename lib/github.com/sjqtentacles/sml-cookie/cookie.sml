(* cookie.sml -- RFC 6265 Cookie / Set-Cookie. *)

structure Cookie :> COOKIE =
struct
  exception Invalid of string

  datatype same_site = Strict | Lax | None

  type set_cookie =
    { name : string, value : string
    , path : string option, domain : string option
    , maxAge : int option, expires : string option
    , secure : bool, httpOnly : bool
    , sameSite : same_site option }

  fun cookie name value =
    { name = name, value = value
    , path = NONE, domain = NONE, maxAge = NONE, expires = NONE
    , secure = false, httpOnly = false, sameSite = NONE }

  fun trim s =
    Substring.string (Substring.dropr Char.isSpace
                        (Substring.dropl Char.isSpace (Substring.full s)))

  fun splitFirst c s =
    case CharVector.findi (fn (_, ch) => ch = c) s of
        NONE => (s, NONE)
      | SOME (i, _) =>
          (String.substring (s, 0, i), SOME (String.extract (s, i + 1, NONE)))

  fun parsePair s =
    case splitFirst #"=" s of
        (k, NONE) => (trim k, "")
      | (k, SOME v) => (trim k, trim v)

  fun parseCookie header =
    List.map parsePair
      (List.filter (fn s => trim s <> "")
        (String.fields (fn c => c = #";") header))

  (* ----- HTTP-date formatting (IMF-fixdate, RFC 7231 7.1.1.1) ----- *)
  val dayNames = Vector.fromList ["Sun","Mon","Tue","Wed","Thu","Fri","Sat"]
  val monNames = Vector.fromList ["Jan","Feb","Mar","Apr","May","Jun",
                   "Jul","Aug","Sep","Oct","Nov","Dec"]
  fun pad2 n = StringCvt.padLeft #"0" 2 (Int.toString n)
  fun pad4 n = StringCvt.padLeft #"0" 4 (Int.toString n)

  fun httpDate (d : DateTime.date) (h, m, s) =
    let
      val () =
        if #year d >= 0 andalso #year d <= 9999 then ()
        else raise DateTime.Invalid "httpDate: year outside 0-9999"
      val () =
        if DateTime.isValidTime { hour = h, minute = m, second = s, nano = 0 }
        then ()
        else raise DateTime.Invalid "httpDate: time of day out of range"
      val dow = DateTime.dayOfWeek d
    in
      Vector.sub (dayNames, dow) ^ ", " ^
      pad2 (#day d) ^ " " ^
      Vector.sub (monNames, #month d - 1) ^ " " ^
      pad4 (#year d) ^ " " ^
      pad2 h ^ ":" ^ pad2 m ^ ":" ^ pad2 s ^ " GMT"
    end

  fun sameSiteStr Strict = "Strict"
    | sameSiteStr Lax = "Lax"
    | sameSiteStr None = "None"

  (* Int.toString writes a negative with SML's `~`, which user agents ignore. *)
  fun secondsStr n =
    String.map (fn #"~" => #"-" | c => c) (Int.toString n)

  (* No field may hold a character that would end it early: `;` starts the
     next attribute and a control character (CR LF above all) could start a
     new header line. RFC 6265 4.1.1 excludes both from every field. *)
  fun checkField what s =
    if CharVector.exists
         (fn c => c = #";" orelse c < #" " orelse c = #"\127") s
    then raise Invalid (what ^ " contains ';' or a control character")
    else s

  fun checkName s =
    if s = "" then raise Invalid "name is empty"
    else if CharVector.exists (fn c => c = #"=") s
    then raise Invalid "name contains '='"
    else checkField "name" s

  fun build (c : set_cookie) =
    let
      val parts = ref [checkName (#name c) ^ "=" ^ checkField "value" (#value c)]
      fun add s = parts := s :: !parts
      val () = case #path c of SOME p => add ("Path=" ^ checkField "path" p) | NONE => ()
      val () = case #domain c of SOME d => add ("Domain=" ^ checkField "domain" d) | NONE => ()
      val () = case #maxAge c of SOME a => add ("Max-Age=" ^ secondsStr a) | NONE => ()
      val () = case #expires c of SOME e => add ("Expires=" ^ checkField "expires" e) | NONE => ()
      val () = if #secure c then add "Secure" else ()
      val () = if #httpOnly c then add "HttpOnly" else ()
      val () = case #sameSite c of SOME ss => add ("SameSite=" ^ sameSiteStr ss) | NONE => ()
    in
      String.concatWith "; " (List.rev (!parts))
    end

  fun lower s = String.map Char.toLower s

  (* RFC 6265 5.2.2: an optional `-` and then digits only. *)
  fun isMaxAge v =
    let
      val digits = if String.isPrefix "-" v then String.extract (v, 1, NONE) else v
    in
      digits <> "" andalso CharVector.all Char.isDigit digits
    end

  (* Parse a Max-Age value to the default `int`, returning NONE when it is out
     of the signed 32-bit range. `Int.fromString` RAISES Overflow past 2^31 on
     a 32-bit `int` (MLton) yet accepts far larger values on a 63-bit `int`
     (Poly/ML): an untrusted oversized Max-Age would crash one compiler and
     diverge on the other. Going through IntInf and bounds-checking keeps the
     parse total; an out-of-range Max-Age is NONE. *)
  fun parseMaxAge v =
      (case IntInf.fromString v of
           SOME n =>
             if n >= ~2147483648 andalso n <= 2147483647
             then SOME (IntInf.toInt n) else NONE
         | NONE => NONE)

  fun parseSetCookie header =
      (* RFC 6265 5.2: the pair is whatever precedes the first `;`, and the
         whole header is ignored when that has no `=` or its name is empty. *)
      case String.fields (fn c => c = #";") header of
          [] => NONE
        | (first :: attrs) =>
            (case splitFirst #"=" first of
                 (_, NONE) => NONE
               | (name, SOME value) =>
                   if trim name = "" then NONE else
                   let
                     val base = cookie (trim name) (trim value)
                     fun applyAttr (acc : set_cookie) attr =
                       let
                         val (k, vOpt) = splitFirst #"=" attr
                         val key = lower (trim k)
                         val v = case vOpt of SOME x => trim x | NONE => ""
                       in
                         case key of
                             "path" => { name = #name acc, value = #value acc
                                       , path = SOME v, domain = #domain acc
                                       , maxAge = #maxAge acc, expires = #expires acc
                                       , secure = #secure acc, httpOnly = #httpOnly acc
                                       , sameSite = #sameSite acc }
                           | "domain" => { name = #name acc, value = #value acc
                                         , path = #path acc, domain = SOME v
                                         , maxAge = #maxAge acc, expires = #expires acc
                                         , secure = #secure acc, httpOnly = #httpOnly acc
                                         , sameSite = #sameSite acc }
                           | "max-age" => { name = #name acc, value = #value acc
                                          , path = #path acc, domain = #domain acc
                                          , maxAge = if isMaxAge v then parseMaxAge v
                                                     else #maxAge acc
                                          , expires = #expires acc
                                          , secure = #secure acc, httpOnly = #httpOnly acc
                                          , sameSite = #sameSite acc }
                           | "expires" => { name = #name acc, value = #value acc
                                          , path = #path acc, domain = #domain acc
                                          , maxAge = #maxAge acc, expires = SOME v
                                          , secure = #secure acc, httpOnly = #httpOnly acc
                                          , sameSite = #sameSite acc }
                           | "secure" => { name = #name acc, value = #value acc
                                         , path = #path acc, domain = #domain acc
                                         , maxAge = #maxAge acc, expires = #expires acc
                                         , secure = true, httpOnly = #httpOnly acc
                                         , sameSite = #sameSite acc }
                           | "httponly" => { name = #name acc, value = #value acc
                                           , path = #path acc, domain = #domain acc
                                           , maxAge = #maxAge acc, expires = #expires acc
                                           , secure = #secure acc, httpOnly = true
                                           , sameSite = #sameSite acc }
                           | "samesite" =>
                               let
                                 val ss = case lower v of
                                              "strict" => SOME Strict
                                            | "lax" => SOME Lax
                                            | "none" => SOME None
                                            | _ => NONE
                               in
                                 { name = #name acc, value = #value acc
                                 , path = #path acc, domain = #domain acc
                                 , maxAge = #maxAge acc, expires = #expires acc
                                 , secure = #secure acc, httpOnly = #httpOnly acc
                                 , sameSite = ss }
                               end
                           | _ => acc
                       end
                   in
                     SOME (List.foldl (fn (a, acc) => applyAttr acc a) base attrs)
                   end)

  (* ===================================================================
     Additions. Nothing above this line is changed or re-routed; the code
     below only adds names.
     =================================================================== *)

  (* ----- SameSite names ----- *)
  val sameSiteToString = sameSiteStr

  fun sameSiteFromString s =
    case lower s of
        "strict" => SOME Strict
      | "lax" => SOME Lax
      | "none" => SOME None
      | _ => NONE

  (* ----- record updaters ----- *)
  fun withValue v (c : set_cookie) : set_cookie =
    { name = #name c, value = v, path = #path c, domain = #domain c
    , maxAge = #maxAge c, expires = #expires c, secure = #secure c
    , httpOnly = #httpOnly c, sameSite = #sameSite c }

  fun setPath p (c : set_cookie) : set_cookie =
    { name = #name c, value = #value c, path = p, domain = #domain c
    , maxAge = #maxAge c, expires = #expires c, secure = #secure c
    , httpOnly = #httpOnly c, sameSite = #sameSite c }

  fun setDomain d (c : set_cookie) : set_cookie =
    { name = #name c, value = #value c, path = #path c, domain = d
    , maxAge = #maxAge c, expires = #expires c, secure = #secure c
    , httpOnly = #httpOnly c, sameSite = #sameSite c }

  fun setMaxAge a (c : set_cookie) : set_cookie =
    { name = #name c, value = #value c, path = #path c, domain = #domain c
    , maxAge = a, expires = #expires c, secure = #secure c
    , httpOnly = #httpOnly c, sameSite = #sameSite c }

  fun setExpires e (c : set_cookie) : set_cookie =
    { name = #name c, value = #value c, path = #path c, domain = #domain c
    , maxAge = #maxAge c, expires = e, secure = #secure c
    , httpOnly = #httpOnly c, sameSite = #sameSite c }

  fun withSecure b (c : set_cookie) : set_cookie =
    { name = #name c, value = #value c, path = #path c, domain = #domain c
    , maxAge = #maxAge c, expires = #expires c, secure = b
    , httpOnly = #httpOnly c, sameSite = #sameSite c }

  fun withHttpOnly b (c : set_cookie) : set_cookie =
    { name = #name c, value = #value c, path = #path c, domain = #domain c
    , maxAge = #maxAge c, expires = #expires c, secure = #secure c
    , httpOnly = b, sameSite = #sameSite c }

  fun setSameSite ss (c : set_cookie) : set_cookie =
    { name = #name c, value = #value c, path = #path c, domain = #domain c
    , maxAge = #maxAge c, expires = #expires c, secure = #secure c
    , httpOnly = #httpOnly c, sameSite = ss }

  fun withPath p c = setPath (SOME p) c
  fun withDomain d c = setDomain (SOME d) c
  fun withMaxAge n c = setMaxAge (SOME n) c
  fun withSameSite ss c = setSameSite (SOME ss) c

  (* ----- HTTP dates from an instant ----- *)
  fun httpDateOf (dt : DateTime.datetime) =
    if DateTime.isValidDateTime dt
    then
      let val t = #time dt
      in httpDate (#date dt) (#hour t, #minute t, #second t) end
    else raise DateTime.Invalid "httpDateOf: invalid datetime"

  (* 0000-01-01T00:00:00Z and 9999-12-31T23:59:59Z in epoch seconds. The
     range is checked first so that no larger value reaches the calendar
     arithmetic. *)
  val epochLo : LargeInt.int = ~62167219200
  val epochHi : LargeInt.int = 253402300799

  fun httpDateOfEpoch (n : LargeInt.int) =
    if n < epochLo orelse n > epochHi
    then raise DateTime.Invalid "httpDateOfEpoch: year outside 0-9999"
    else httpDateOf (DateTime.fromEpochSecond n)

  fun withExpires dt c = setExpires (SOME (httpDateOf dt)) c

  fun expire name : set_cookie =
    { name = name, value = ""
    , path = NONE, domain = NONE
    , maxAge = SOME 0, expires = SOME "Thu, 01 Jan 1970 00:00:00 GMT"
    , secure = false, httpOnly = false, sameSite = NONE }

  (* ----- cookie-date parsing (RFC 6265 section 5.1.1) -----

     delimiter = %x09 / %x20-2F / %x3B-40 / %x5B-60 / %x7B-7E. Everything
     else, including `:` and the digits, is part of a token. *)
  fun isDateDelim c =
    let val n = Char.ord c
    in
      n = 9 orelse (n >= 32 andalso n <= 47) orelse (n >= 59 andalso n <= 64)
      orelse (n >= 91 andalso n <= 96) orelse (n >= 123 andalso n <= 126)
    end

  (* Read one or two digits of `s` starting at `i`; the result is the value
     and the index after them. *)
  fun twoDigits (s, i, stop) =
    if i < stop andalso Char.isDigit (String.sub (s, i))
    then
      let val a = Char.ord (String.sub (s, i)) - 48
      in
        if i + 1 < stop andalso Char.isDigit (String.sub (s, i + 1))
        then SOME (a * 10 + (Char.ord (String.sub (s, i + 1)) - 48), i + 2)
        else SOME (a, i + 1)
      end
    else NONE

  fun colonAt (s, i, stop) = i < stop andalso String.sub (s, i) = #":"

  (* time = hms-time [ non-digit *OCTET ], hms-time = 1*2DIGIT ":" 1*2DIGIT
     ":" 1*2DIGIT. The token is s[i, stop). *)
  fun tokenTime (s, i, stop) =
    case twoDigits (s, i, stop) of
        NONE => NONE
      | SOME (h, i1) =>
          if not (colonAt (s, i1, stop)) then NONE else
          (case twoDigits (s, i1 + 1, stop) of
               NONE => NONE
             | SOME (m, i2) =>
                 if not (colonAt (s, i2, stop)) then NONE else
                 (case twoDigits (s, i2 + 1, stop) of
                      NONE => NONE
                    | SOME (sec, i3) =>
                        if i3 < stop andalso Char.isDigit (String.sub (s, i3))
                        then NONE
                        else SOME (h, m, sec)))

  (* The number of leading digits of the token, counting no further than
     five, and their value. *)
  fun leadingDigits (s, i, stop) =
    let
      fun go (j, k, v) =
        if k < 5 andalso j < stop andalso Char.isDigit (String.sub (s, j))
        then go (j + 1, k + 1, v * 10 + (Char.ord (String.sub (s, j)) - 48))
        else (k, v)
    in
      go (i, 0, 0)
    end

  fun tokenMonth (s, i, stop) =
    if stop - i < 3 then NONE
    else
      case String.map Char.toLower (String.substring (s, i, 3)) of
          "jan" => SOME 1 | "feb" => SOME 2 | "mar" => SOME 3
        | "apr" => SOME 4 | "may" => SOME 5 | "jun" => SOME 6
        | "jul" => SOME 7 | "aug" => SOME 8 | "sep" => SOME 9
        | "oct" => SOME 10 | "nov" => SOME 11 | "dec" => SOME 12
        | _ => NONE

  fun parseCookieDate s =
    let
      val n = String.size s
      (* end of the token that starts at i *)
      fun tokenEnd j =
        if j < n andalso not (isDateDelim (String.sub (s, j)))
        then tokenEnd (j + 1) else j
      (* Each of the four parts is taken from the first token that matches
         it, a token being tried as time, day, month, year in that order. *)
      fun scan (i, time, day, month, year) =
        if i >= n
           orelse (isSome time andalso isSome day andalso isSome month
                   andalso isSome year)
        then (time, day, month, year)
        else if isDateDelim (String.sub (s, i))
        then scan (i + 1, time, day, month, year)
        else
          let
            val stop = tokenEnd i
            val asTime = if isSome time then NONE else tokenTime (s, i, stop)
          in
            if isSome asTime then scan (stop, asTime, day, month, year)
            else
              let
                val (k, v) = leadingDigits (s, i, stop)
              in
                if not (isSome day) andalso (k = 1 orelse k = 2)
                then scan (stop, time, SOME v, month, year)
                else
                  let
                    val asMonth =
                      if isSome month then NONE else tokenMonth (s, i, stop)
                  in
                    if isSome asMonth then scan (stop, time, day, asMonth, year)
                    else if not (isSome year) andalso k >= 2 andalso k <= 4
                    then scan (stop, time, day, month, SOME v)
                    else scan (stop, time, day, month, year)
                  end
              end
          end
    in
      case scan (0, NONE, NONE, NONE, NONE) of
          (SOME (h, mi, sec), SOME d, SOME mo, SOME y0) =>
            let
              val y = if y0 >= 70 andalso y0 <= 99 then y0 + 1900
                      else if y0 >= 0 andalso y0 <= 69 then y0 + 2000
                      else y0
              val date = { year = y, month = mo, day = d }
            in
              if d < 1 orelse d > 31 orelse y < 1601 orelse h > 23
                 orelse mi > 59 orelse sec > 59
                 orelse not (DateTime.isValid date)
              then NONE
              else SOME { date = date
                        , time = { hour = h, minute = mi, second = sec
                                 , nano = 0 } }
            end
        | _ => NONE
    end

  fun expiresAt (c : set_cookie) =
    case #expires c of
        NONE => NONE
      | SOME e => parseCookieDate e

  (* ----- request-header helpers ----- *)
  fun buildCookieHeader pairs =
    String.concatWith "; "
      (List.rev
         (List.foldl
            (fn ((k, v), acc) =>
               (checkName k ^ "=" ^ checkField "value" v) :: acc)
            [] pairs))

  fun lookup name pairs =
    case List.find (fn (k, _ : string) => k = name) pairs of
        NONE => NONE
      | SOME (_, v) => SOME v

  fun lookupAll name pairs =
    List.rev
      (List.foldl (fn ((k, v : string), acc) => if k = name then v :: acc else acc)
                  [] pairs)

  fun unquote s =
    let val n = String.size s
    in
      if n >= 2 andalso String.sub (s, 0) = #"\""
         andalso String.sub (s, n - 1) = #"\""
      then String.substring (s, 1, n - 2)
      else s
    end

  (* cookie-octet = %x21 / %x23-2B / %x2D-3A / %x3C-5B / %x5D-7E
     (RFC 6265 4.1.1): printable ASCII without space, DQUOTE, comma,
     semicolon and backslash. *)
  fun isCookieOctet c =
    let val n = Char.ord c
    in
      n = 33 orelse (n >= 35 andalso n <= 43) orelse (n >= 45 andalso n <= 58)
      orelse (n >= 60 andalso n <= 91) orelse (n >= 93 andalso n <= 126)
    end

  val hexDigits = "0123456789ABCDEF"

  fun needsPct c = c = #"%" orelse not (isCookieOctet c)

  (* The output is written into an array of its exact size, so the work is
     one counting pass and one copying pass whatever the input. *)
  fun encodeValue s =
    let
      val escapes =
        CharVector.foldl (fn (c, k) => if needsPct c then k + 1 else k) 0 s
    in
      if escapes = 0 then s
      else
        let
          val out = CharArray.array (String.size s + 2 * escapes, #"%")
          fun put (c, j) =
            if needsPct c
            then
              let val n = Char.ord c
              in
                (* out[j] is already `%` *)
                CharArray.update (out, j + 1, String.sub (hexDigits, n div 16));
                CharArray.update (out, j + 2, String.sub (hexDigits, n mod 16));
                j + 3
              end
            else (CharArray.update (out, j, c); j + 1)
          val _ = CharVector.foldl put 0 s
        in
          CharArray.vector out
        end
    end

  fun hexVal c =
    if c >= #"0" andalso c <= #"9" then Char.ord c - 48
    else if c >= #"A" andalso c <= #"F" then Char.ord c - 55
    else if c >= #"a" andalso c <= #"f" then Char.ord c - 87
    else ~1

  fun decodeValue s =
    if not (CharVector.exists (fn c => c = #"%") s) then SOME s
    else
      let
        val n = String.size s
        (* the decoded text is never longer than the input *)
        val out = CharArray.array (n, #"\000")
        fun go (i, j) =
          if i >= n
          then SOME (CharArraySlice.vector (CharArraySlice.slice (out, 0, SOME j)))
          else
            let val c = String.sub (s, i)
            in
              if c <> #"%" then (CharArray.update (out, j, c); go (i + 1, j + 1))
              else if i + 2 >= n then NONE
              else
                let
                  val hi = hexVal (String.sub (s, i + 1))
                  val lo = hexVal (String.sub (s, i + 2))
                in
                  if hi < 0 orelse lo < 0 then NONE
                  else ( CharArray.update (out, j, Char.chr (hi * 16 + lo))
                       ; go (i + 3, j + 1) )
                end
            end
      in
        go (0, 0)
      end

  (* ----- strict validation ----- *)
  datatype error =
      BadName | BadValue | BadPath | BadDomain | BadExpires
    | SecurePrefix | HostPrefix | SameSiteNoneInsecure
    | PairTooLong | AttributeTooLong | BadExtra

  fun errorToString BadName = "name is not a token"
    | errorToString BadValue = "value holds a character outside cookie-octet"
    | errorToString BadPath =
        "Path does not start with '/' or holds ';', a control or a non-ASCII character"
    | errorToString BadDomain = "Domain is not a host name"
    | errorToString BadExpires =
        "Expires is not an IMF-fixdate of the year 1601 or later"
    | errorToString SecurePrefix = "__Secure- name without Secure"
    | errorToString HostPrefix =
        "__Host- name without Secure, with a Domain, or with a Path other than '/'"
    | errorToString SameSiteNoneInsecure = "SameSite=None without Secure"
    | errorToString PairTooLong = "name and value exceed 4096 bytes"
    | errorToString AttributeTooLong = "an attribute value exceeds 1024 bytes"
    | errorToString BadExtra =
        "an extra attribute is malformed or would not read back as written"

  (* tchar of RFC 7230 3.2.6 *)
  fun isTokenChar c =
    Char.isAlphaNum c
    orelse CharVector.exists (fn d => d = c) "!#$%&'*+-.^_`|~"

  fun validName s = s <> "" andalso CharVector.all isTokenChar s

  fun validValue s =
    CharVector.all isCookieOctet s
    orelse
      (let val n = String.size s
       in
         n >= 2 andalso String.sub (s, 0) = #"\""
         andalso String.sub (s, n - 1) = #"\""
         andalso CharVectorSlice.all isCookieOctet
                   (CharVectorSlice.slice (s, 1, SOME (n - 2)))
       end)

  (* path-value = any CHAR except CTLs or ";" (RFC 6265 4.1.1); user agents
     ignore a Path that does not start with "/" (5.2.4). *)
  fun validPath s =
    String.isPrefix "/" s
    andalso CharVector.all
              (fn c => c >= #" " andalso c < #"\127" andalso c <> #";") s

  (* A host name in the sense of RFC 1034 3.5 as relaxed by RFC 1123 2.1. *)
  fun validDomain s =
    let
      val n = String.size s
      (* `len` is the length of the label so far, `prev` its last character *)
      fun go (i, len, prev) =
        if i >= n then len >= 1 andalso prev <> #"-"
        else
          let val c = String.sub (s, i)
          in
            if c = #"." then len >= 1 andalso prev <> #"-" andalso go (i + 1, 0, c)
            else if Char.isAlphaNum c then len < 63 andalso go (i + 1, len + 1, c)
            else if c = #"-" then
              len >= 1 andalso len < 63 andalso go (i + 1, len + 1, c)
            else false
          end
    in
      n >= 1 andalso n <= 253 andalso go (0, 0, #".")
    end

  fun validExpires e =
    (case parseCookieDate e of
         NONE => false
       | SOME dt => httpDateOf dt = e)
    handle DateTime.Invalid _ => false

  fun hasPrefixCI prefix s =
    String.size s >= String.size prefix
    andalso lower (String.substring (s, 0, String.size prefix)) = prefix

  fun overLimit limit NONE = false
    | overLimit limit (SOME s) = String.size s > limit

  fun validate (c : set_cookie) =
    let
      fun bad NONE _ = false
        | bad (SOME x) ok = not (ok x)
      val checks =
        [ (BadName, not (validName (#name c)))
        , (BadValue, not (validValue (#value c)))
        , (BadPath, bad (#path c) validPath)
        , (BadDomain, bad (#domain c) validDomain)
        , (BadExpires, bad (#expires c) validExpires)
        , (SecurePrefix,
           hasPrefixCI "__secure-" (#name c) andalso not (#secure c))
        , (HostPrefix,
           hasPrefixCI "__host-" (#name c)
           andalso (not (#secure c) orelse isSome (#domain c)
                    orelse #path c <> SOME "/"))
        , (SameSiteNoneInsecure,
           #sameSite c = SOME None andalso not (#secure c))
        , (PairTooLong,
           String.size (#name c) > 4096 orelse String.size (#value c) > 4096
           orelse String.size (#name c) + String.size (#value c) > 4096)
        , (AttributeTooLong,
           overLimit 1024 (#path c) orelse overLimit 1024 (#domain c)
           orelse overLimit 1024 (#expires c)) ]
    in
      List.map #1 (List.filter #2 checks)
    end

  fun buildChecked c =
    if List.null (validate c)
    then (SOME (build c) handle Invalid _ => NONE)
    else NONE

  (* ----- parsing with unknown attributes kept, and RFC 6265 5.2 rules -----

     One routine serves both families. With `rfc = false` it must give the
     record `parseSetCookie` gives, which the tests check on generated
     input; `parseSetCookie` itself is left as it was. *)
  fun isWsp c = c = #" " orelse c = #"\t"

  fun trimWsp s =
    Substring.string (Substring.dropr isWsp
                        (Substring.dropl isWsp (Substring.full s)))

  (* A Max-Age that `isMaxAge` accepted, as an int clamped to the signed
     32-bit range, with a flag saying whether it had to be clamped. Long
     digit strings are settled by their length, so no big number is built
     from hostile input. *)
  fun maxAgeValue v =
    let
      val neg = String.isPrefix "-" v
      val digits =
        Substring.dropl (fn c => c = #"0")
          (Substring.extract (v, if neg then 1 else 0, NONE))
      val lo = ~2147483647 - 1
      val hi = 2147483647
    in
      if Substring.size digits > 10 then (if neg then lo else hi, true)
      else
        let
          val mag =
            Substring.foldl
              (fn (c, a) => a * 10 + IntInf.fromInt (Char.ord c - 48))
              (0 : IntInf.int) digits
          val n = if neg then ~mag else mag
        in
          if n < ~2147483648 then (lo, true)
          else if n > 2147483647 then (hi, true)
          else (IntInf.toInt n, false)
        end
    end

  fun parseKernel rfc header =
    case String.fields (fn c => c = #";") header of
        [] => NONE
      | (first :: attrs) =>
          (case splitFirst #"=" first of
               (_, NONE) => NONE
             | (name0, SOME value0) =>
                 let
                   val tr = if rfc then trimWsp else trim
                   val name = tr name0
                   fun step (attr, (acc : set_cookie, extras)) =
                     let
                       val (k, vOpt) = splitFirst #"=" attr
                       val rawKey = tr k
                       val v = case vOpt of SOME x => tr x | NONE => ""
                     in
                       case lower rawKey of
                           "path" =>
                             if not rfc then (setPath (SOME v) acc, extras)
                             else if String.isPrefix "/" v
                             then (setPath (SOME v) acc, extras)
                             else (setPath NONE acc, extras)
                         | "domain" =>
                             if not rfc then (setDomain (SOME v) acc, extras)
                             else
                               let
                                 val d = if String.isPrefix "." v
                                         then String.extract (v, 1, NONE)
                                         else v
                               in
                                 (* 5.2.3 ignores only an empty value. A
                                    value of "." becomes an empty Domain
                                    attribute, and the last Domain attribute
                                    decides (5.3 step 4): an empty one means
                                    a host-only cookie, so an earlier Domain
                                    is dropped. *)
                                 if v = "" then (acc, extras)
                                 else if d = "" then (setDomain NONE acc, extras)
                                 else (setDomain (SOME (lower d)) acc, extras)
                               end
                         | "max-age" =>
                             if not (isMaxAge v) then (acc, extras)
                             else
                               let val (n, clamped) = maxAgeValue v
                               in
                                 if clamped andalso not rfc
                                 then (setMaxAge NONE acc, extras)
                                 else (setMaxAge (SOME n) acc, extras)
                               end
                         | "expires" =>
                             if rfc andalso not (isSome (parseCookieDate v))
                             then (acc, extras)
                             else (setExpires (SOME v) acc, extras)
                         | "secure" => (withSecure true acc, extras)
                         | "httponly" => (withHttpOnly true acc, extras)
                         | "samesite" =>
                             (setSameSite (sameSiteFromString v) acc, extras)
                         | "" => (acc, extras)
                         | _ => (acc, (rawKey, v) :: extras)
                     end
                 in
                   if name = "" then NONE
                   else
                     let
                       val (c, extras) =
                         List.foldl step (cookie name (tr value0), []) attrs
                     in
                       SOME (c, List.rev extras)
                     end
                 end)

  fun parseSetCookieExt header = parseKernel false header
  fun parseSetCookieRfcExt header = parseKernel true header
  fun parseSetCookieRfc header =
    case parseKernel true header of
        NONE => NONE
      | SOME (c, _) => SOME c

  val knownAttrs =
    ["path", "domain", "max-age", "expires", "secure", "httponly", "samesite"]

  (* Every reader trims SP and HTAB around an attribute name and value
     (RFC 6265 5.2 step 4 of the attribute loop), so a padded extra would be
     read back as something else: "Secure " as the Secure flag. HTAB is a
     control character and is refused by `checkField` anyway. *)
  fun padded s =
    let val n = String.size s
    in n > 0 andalso (isWsp (String.sub (s, 0)) orelse isWsp (String.sub (s, n - 1)))
    end

  fun isKnownAttr s = List.exists (fn k => k = lower s) knownAttrs

  fun checkExtraName s =
    if s = "" then raise Invalid "extra attribute name is empty"
    else if CharVector.exists (fn c => c = #"=") s
    then raise Invalid "extra attribute name contains '='"
    else if padded s
    then raise Invalid "extra attribute name has a leading or trailing space"
    else if isKnownAttr s
    then raise Invalid "extra attribute duplicates a field of the record"
    else checkField "extra attribute name" s

  fun checkExtraValue s =
    if padded s
    then raise Invalid "extra attribute value has a leading or trailing space"
    else checkField "extra attribute value" s

  fun buildExt (c, extras) =
    String.concatWith "; "
      (build c ::
       List.rev
         (List.foldl
            (fn ((k, v), acc) =>
               (if v = "" then checkExtraName k
                else checkExtraName k ^ "=" ^ checkExtraValue v)
               :: acc)
            [] extras))

  (* extension-av = <any CHAR except CTLs or ";"> (RFC 6265 4.1.1) *)
  fun isExtChar c = c >= #" " andalso c < #"\127" andalso c <> #";"

  fun validExtra (k, v) =
    k <> "" andalso not (padded k) andalso not (padded v)
    andalso CharVector.all (fn c => isExtChar c andalso c <> #"=") k
    andalso CharVector.all isExtChar v
    andalso not (isKnownAttr k)

  fun validateExt (c, extras) =
    let
      val base = validate c
      val long = List.exists (fn (_, v) => String.size v > 1024) extras
      val badExtra = not (List.all validExtra extras)
      val withLong =
        if long andalso not (List.exists (fn e => e = AttributeTooLong) base)
        then base @ [AttributeTooLong]   (* the last constructor of `validate` *)
        else base
    in
      if badExtra then withLong @ [BadExtra] else withLong
    end

  fun buildExtChecked (c, extras) =
    if List.null (validateExt (c, extras))
    then (SOME (buildExt (c, extras)) handle Invalid _ => NONE)
    else NONE
end
