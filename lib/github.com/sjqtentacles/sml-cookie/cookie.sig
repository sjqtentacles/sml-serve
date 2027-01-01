(* cookie.sig

   RFC 6265 Cookie / Set-Cookie parsing and building.

   - `parseCookie`  reads a request "Cookie:" header value ("a=1; b=2") into
     name/value pairs.
   - `Set-Cookie` is modeled as a record with the standard attributes; `build`
     serializes it and `parseSetCookie` reads one back.

   Expires is formatted as an IMF-fixdate (RFC 7231) from a sml-datetime date
   (+ time of day); Max-Age is an integer count of seconds. SameSite is a small
   enum. *)

signature COOKIE =
sig
  datatype same_site = Strict | Lax | None

  type set_cookie =
    { name : string
    , value : string
    , path : string option
    , domain : string option
    , maxAge : int option              (* seconds *)
    , expires : string option          (* pre-formatted HTTP-date *)
    , secure : bool
    , httpOnly : bool
    , sameSite : same_site option }

  (* A bare cookie with sensible defaults (no attributes). *)
  val cookie : string -> string -> set_cookie

  (* Parse a request "Cookie" header value into pairs. *)
  val parseCookie : string -> (string * string) list

  (* Raised by `build`; the message names the offending field. *)
  exception Invalid of string

  (* Serialize a Set-Cookie value (without the "Set-Cookie:" prefix). Raises
     Invalid if the name is empty or contains `=`, or if any field contains `;`
     or a control character, since those would add attributes or headers. Encode
     arbitrary data (e.g. as Base64) before storing it. *)
  val build : set_cookie -> string
  (* Parse a Set-Cookie value back into a record. NONE if the text before
     the first `;` is not name=val with a non-empty name. A Max-Age that is not
     an optional `-` followed by digits is ignored; one outside the signed
     32-bit range gives `maxAge = NONE` (it never overflows the default
     `int`). *)
  val parseSetCookie : string -> set_cookie option

  (* Format an IMF-fixdate ("Sun, 06 Nov 1994 08:49:37 GMT") for `Expires`,
     from a date and a (h, m, s) time of day. Raises DateTime.Invalid on an
     invalid date, a year outside 0-9999, or a time outside 00:00:00-23:59:59
     (user agents reject a leap second in a cookie date, RFC 6265 5.1.1). *)
  val httpDate : DateTime.date -> int * int * int -> string

  (* ===================================================================
     Additions. Everything above keeps its behaviour; the functions below
     are new names.
     =================================================================== *)

  (* ---- SameSite names ---- *)

  (* "Strict", "Lax" or "None", as `build` writes them. *)
  val sameSiteToString : same_site -> string
  (* Case-insensitive inverse; NONE for any other text (no trimming). *)
  val sameSiteFromString : string -> same_site option

  (* ---- Record updaters ----
     Each returns the cookie with one field replaced, so a cookie can be
     written as
       withSecure true (withPath "/" (cookie "sid" "abc")).
     None of them validates; `build` and `validate` do. *)
  val withValue    : string -> set_cookie -> set_cookie
  val withPath     : string -> set_cookie -> set_cookie
  val withDomain   : string -> set_cookie -> set_cookie
  val withMaxAge   : int -> set_cookie -> set_cookie
  val withSecure   : bool -> set_cookie -> set_cookie
  val withHttpOnly : bool -> set_cookie -> set_cookie
  val withSameSite : same_site -> set_cookie -> set_cookie
  (* Sets `expires` to the IMF-fixdate of the instant (see `httpDateOf`,
     whose exception it shares). *)
  val withExpires  : DateTime.datetime -> set_cookie -> set_cookie

  (* A cookie that makes a user agent drop `name`: empty value, Max-Age=0
     and Expires at 1970-01-01 00:00:00 GMT. A user agent only replaces a
     cookie whose Path and Domain match, so add the same `withPath` /
     `withDomain` the cookie was set with. *)
  val expire : string -> set_cookie

  (* ---- HTTP dates ---- *)

  (* `httpDate` for an instant. The nanosecond field is dropped. Raises
     DateTime.Invalid on an invalid datetime or a year outside 0-9999. *)
  val httpDateOf : DateTime.datetime -> string
  (* `httpDate` for seconds since 1970-01-01T00:00:00Z. Raises
     DateTime.Invalid outside years 0-9999, that is outside
     ~62167219200 .. 253402300799. *)
  val httpDateOfEpoch : LargeInt.int -> string

  (* The cookie-date algorithm of RFC 6265 section 5.1.1, which is what user
     agents apply to an Expires value. The text is cut into tokens at
     delimiter characters; the first token that looks like a time
     (h:m:s), a day of month (one or two digits), a month (three letters,
     any case) and a year (two to four digits) is taken, in any order, so
     IMF-fixdate, the RFC 850 form and the asctime form are all read by the
     one routine. Two-digit years 70-99 mean 19xx and 0-69 mean 20xx.
     NONE when a part is missing, the day is outside 1-31, the year is below
     1601, the hour is over 23, a minute or second is over 59, or the date
     does not exist (30 Feb). Weekday names and zone names are not checked,
     as the RFC prescribes. Never raises; runs in one pass over the text. *)
  val parseCookieDate : string -> DateTime.datetime option

  (* `parseCookieDate` of the cookie's `expires` field; NONE when the field
     is absent or is not a cookie date. *)
  val expiresAt : set_cookie -> DateTime.datetime option

  (* ---- Request "Cookie:" header helpers ---- *)

  (* The inverse of `parseCookie`: "a=1; b=2". Raises Invalid on the same
     conditions as `build` (empty name, `=` in a name, `;` or a control
     character anywhere). An empty list gives "". *)
  val buildCookieHeader : (string * string) list -> string

  (* The value of the first pair with this exact (case-sensitive) name. *)
  val lookup : string -> (string * string) list -> string option
  (* The values of every pair with this name, in order. A request can carry
     several cookies of one name (different Path or Domain). *)
  val lookupAll : string -> (string * string) list -> string list

  (* Remove one pair of surrounding double quotes, which the cookie-value
     grammar allows ("abc" and abc are both legal values); any other string
     is returned as it is. *)
  val unquote : string -> string

  (* Percent-encoding for values that hold arbitrary bytes. `encodeValue`
     writes every byte that is not a cookie-octet (RFC 6265 4.1.1), and `%`
     itself, as %XX with upper-case hex; the result always passes
     `validate` as a value. `decodeValue` reverses it (hex digits in either
     case); NONE when a `%` is not followed by two hex digits. `+` is not
     treated as a space. *)
  val encodeValue : string -> string
  val decodeValue : string -> string option

  (* ---- Strict validation (server side) ----

     `build` refuses only what would break out of a field. `validate`
     applies the server grammar of RFC 6265 section 4.1.1 to the name, the
     value, Path, Domain and Expires, and the server-side rules of the
     RFC 6265bis draft (draft-ietf-httpbis-rfc6265bis), and returns every
     rule the cookie breaks, each at most once, in the order of the
     constructors below. An empty list means the cookie is well formed.

     Max-Age is NOT checked. The grammar wants a positive number
     (`non-zero-digit *DIGIT`), but zero and negative values are what a
     server sends to delete a cookie (`expire` does) and user agents read
     them (5.2.2), so `validate` and `buildChecked` let any `maxAge`
     through.

       BadName       the name is not an RFC 7230 token (empty, or holds a
                     separator, space, control or non-ASCII character)
       BadValue      the value is not cookie-octets, optionally inside one
                     pair of double quotes (no space, `"`, `,`, `;`, `\`,
                     control or non-ASCII character)
       BadPath       Path holds `;`, a control or a non-ASCII character, or
                     does not start with `/`
       BadDomain     Domain is not a host name: labels of letters, digits
                     and `-`, 1-63 characters each, not starting or ending
                     with `-`, 253 characters in all; a leading `.` is
                     reported too, since the grammar has none
       BadExpires    Expires is not exactly an IMF-fixdate with the right
                     weekday (the form `httpDate` writes), or its year is
                     below 1601. `httpDate` can write such years, but a
                     user agent refuses a year below 1601 and reads 0000
                     to 0099 as 2000-2069 and 1970-1999 (5.1.1), so the
                     cookie would not expire when the text says
       SecurePrefix  the name starts with `__Secure-` (any case) and the
                     cookie is not Secure
       HostPrefix    the name starts with `__Host-` (any case) and the
                     cookie is not Secure, has a Domain, or its Path is not
                     exactly `/`
       SameSiteNoneInsecure   SameSite=None without Secure, which current
                     browsers reject
       PairTooLong   name and value together exceed 4096 bytes
       AttributeTooLong       Path, Domain or Expires exceeds 1024 bytes
                     (`validateExt`: or the value of an extra attribute)
       BadExtra      reported by `validateExt` only, see there

     What reads back. A cookie that `validate` accepts is written by `build`
     and read back field for field by `parseSetCookie` and by
     `parseSetCookieRfc`, with three exceptions, all of them things the
     grammar allows but a reader does not keep:
       - spaces at the end of a Path are trimmed by both parsers
         ("/a " reads back as "/a");
       - `parseSetCookieRfc` lower-cases the Domain;
       - where `int` is wider than 32 bits, a `maxAge` outside the signed
         32-bit range is dropped by `parseSetCookie` and clamped by
         `parseSetCookieRfc`. *)
  datatype error =
      BadName | BadValue | BadPath | BadDomain | BadExpires
    | SecurePrefix | HostPrefix | SameSiteNoneInsecure
    | PairTooLong | AttributeTooLong | BadExtra

  val validate : set_cookie -> error list
  (* A short English description of one error. *)
  val errorToString : error -> string
  (* `SOME (build c)` when `validate c` is empty, otherwise NONE. Never
     raises. *)
  val buildChecked : set_cookie -> string option

  (* ---- Attributes the record has no field for ----

     `parseSetCookieExt` reads exactly what `parseSetCookie` reads (its
     first component always equals the `parseSetCookie` result) and also
     returns the attributes `parseSetCookie` drops because it does not know
     them, such as Partitioned or Priority=High, in order, as (name, value)
     with the name as written and both trimmed. An attribute without `=`
     has the value "" (so `Partitioned` and `Partitioned=` are not told
     apart). Segments with an empty name are skipped.

     `buildExt` writes `build c` followed by the extra attributes, a bare
     name when the value is "". Raises Invalid when `build` would, when an
     extra name is empty or holds `=`, when an extra name or value holds
     `;` or a control character or starts or ends with a space (every
     reader trims it, so "Secure " would be read as the Secure flag), or
     when an extra name is one of the seven attributes the record already
     has (any case). The extras it accepts are read back unchanged by
     `parseSetCookieExt` and `parseSetCookieRfcExt`.

     `validateExt` is `validate` for a cookie with extras: the errors of
     `validate c`, plus
       AttributeTooLong  when the value of an extra exceeds 1024 bytes,
                         the limit the RFC 6265bis draft puts on every
                         attribute value;
       BadExtra          (always last) when an extra is not an
                         `extension-av` of RFC 6265 4.1.1 that reads back
                         as itself: the name is empty, holds `=`, or is
                         one of the seven attributes of the record (any
                         case); or the name or value holds `;`, a control
                         or non-ASCII character, or starts or ends with a
                         space.
     `buildExtChecked` is `SOME (buildExt (c, extras))` when `validateExt`
     gives an empty list, otherwise NONE. Neither raises. *)
  val parseSetCookieExt : string -> (set_cookie * (string * string) list) option
  val buildExt : set_cookie * (string * string) list -> string
  val validateExt : set_cookie * (string * string) list -> error list
  val buildExtChecked : set_cookie * (string * string) list -> string option

  (* ---- User-agent parsing ----

     `parseSetCookieRfc` follows the attribute rules of RFC 6265 section
     5.2 where `parseSetCookie` keeps the text as received:

       - only SP and HTAB are trimmed (`parseSetCookie` trims every
         `Char.isSpace` character);
       - Max-Age beyond the signed 32-bit range is clamped to ~2147483648
         or 2147483647 instead of being dropped, so a huge negative value
         still means "expire now" (5.2.2);
       - Domain loses one leading `.` and is lower-cased. An empty Domain
         is ignored (5.2.3). A Domain that is only `.` is an empty Domain
         attribute, and since the last Domain attribute decides and an
         empty one means a host-only cookie (5.3 steps 4 and 6), it resets
         `domain` to NONE: "Domain=example.com; Domain=." gives NONE;
       - a Path that is empty or does not start with `/` resets `path` to
         NONE, the default path (5.2.4);
       - an Expires value that `parseCookieDate` rejects is ignored (5.2.1);
         one it accepts is kept as the text received.

     Secure, HttpOnly and SameSite are read as `parseSetCookie` reads them.
     `parseSetCookieRfcExt` also returns the unknown attributes, as
     `parseSetCookieExt` does. Neither raises.

     This is RFC 6265 as published (2011), not the RFC 6265bis draft that
     current browsers track. Where the two differ the RFC is followed: a
     header without a name ("=v", or no `=` at all) is refused where the
     draft stores a nameless cookie; an empty Domain is ignored where the
     draft lets it reset the domain; the draft's limits (4096 bytes for
     name plus value, 1024 for an attribute value) and its refusal of
     control characters are not applied. So the result is what the RFC
     prescribes, which is not always what a current browser does. The
     storage-model steps of section 5.3 that need the request (domain
     matching, public suffixes, the default path) are outside this
     function. *)
  val parseSetCookieRfc : string -> set_cookie option
  val parseSetCookieRfcExt : string -> (set_cookie * (string * string) list) option
end
