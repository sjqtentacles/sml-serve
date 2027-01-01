(* negotiate.sig

   RFC 9110 12.1 proactive content negotiation (fields of 12.5). Parses Accept,
   Accept-Encoding, and Accept-Language header values into weighted entries
   and selects the best matching offer from a server's list.

   Quality (q) values range 0..1; q=0 means "not acceptable". Parsing is
   tolerant of whitespace and missing q (defaults to 1.0). An offer
   covered by several entries takes the q of the most specific one. Selection
   prefers higher q, then the server's offer order as a tie-breaker (stable). *)

signature NEGOTIATE =
sig
  type entry = { value : string, q : real }   (* value lowercased *)

  (* Parse a comma-separated weighted list, e.g.
     "text/html;q=0.8, application/json" -> entries with q. Commas and
     semicolons inside quoted parameter values do not split. *)
  val parse : string -> entry list

  (* Generic best-match: given the parsed Accept entries and the server's
     offers (in preference order), return the chosen offer or NONE.
     `matches (accepted, offer)` decides whether an Accept token covers an
     offer. A predicate cannot rank its matches, so an offer covered by several
     entries gets the highest of their q values. *)
  val best :
    { matches : string * string -> bool }
    -> entry list -> string list -> string option

  (* Accept (media types): supports "*/*" and "type/*" wildcards; an exact
     type outranks "type/*", which outranks "*/*". An empty header means no
     preference (first offer). *)
  val acceptMedia : { header : string, offers : string list } -> string option
  (* Accept-Encoding: supports "*" (codings not listed explicitly); "identity"
     is implicitly acceptable unless disabled with q=0. An empty
     header is taken as absent: no preference (first offer). *)
  val acceptEncoding : { header : string, offers : string list } -> string option
  (* The same, telling an absent header from an empty one (RFC 9110 12.5.3):
     NONE is no preference (first offer); SOME "" means the client wants no
     content coding, so only "identity" can be chosen. *)
  val acceptEncodingOpt :
    { header : string option, offers : string list } -> string option
  (* Accept-Language: RFC 4647 basic prefix matching ("en" matches "en-US");
     the longest matching range wins, and "*" covers only what no other range
     does. An empty header means no preference (first offer). *)
  val acceptLanguage : { header : string, offers : string list } -> string option

  (* ---- Additions. Nothing above changes. ---- *)

  (* The same as acceptMedia and acceptLanguage with an optional header: NONE
     (field absent) is no preference (first offer); SOME h is exactly
     acceptMedia / acceptLanguage on h. *)
  val acceptMediaOpt :
    { header : string option, offers : string list } -> string option
  val acceptLanguageOpt :
    { header : string option, offers : string list } -> string option

  (* The selection rule behind the accept* functions, with your own matcher.
     `specificity (accepted, offer)` gets the lowercased entry value and the
     lowercased offer; NONE means the entry does not cover the offer, SOME k
     that it does with rank k (higher is more specific). An offer takes the q
     of its highest-ranked entry (highest q among equal ranks); the offer with
     the highest q above 0 wins, the earliest one on a tie. The offer is
     returned as the caller wrote it. *)
  val bestBy :
    { specificity : string * string -> int option }
    -> entry list -> string list -> string option

  (* ---- q-values as integers ---- *)

  (* Strict qvalue of RFC 9110 12.4.2, in thousandths (0..1000):
     "0", "1", "0." or "1." followed by at most three digits, which must all
     be 0 after "1". No whitespace, sign, exponent or missing leading digit:
     those give NONE. `parse` is more tolerant and is unchanged. *)
  val parseQ : string -> int option
  (* An entry's q in thousandths, 0..1000: the double product q * 1000.0
     rounded to the nearest integer, a half going up (so a q written "0.0005"
     gives 1 and "0.0025" gives 3; the result is the same on every compiler,
     which Real.round's would not be). A NaN (which `parse` can produce from
     "q=nan") gives 0, as does any q at or below 0; a q of 1 or more gives
     1000. *)
  val qMilli : entry -> int

  (* Strict parse of a weighted list. SOME entries when every list element is
       value *( OWS ";" OWS name "=" ( token / quoted-string ) )
     with value a token or token "/" token (so "*", "*/*", "text/*" pass), at
     most one parameter named q (any case) holding a strict qvalue, and only
     space or tab as whitespace. Empty list elements are skipped (RFC 9110
     5.6.1.2). NONE on anything else; that includes an empty parameter
     ("text/html;" or "a;;q=1"), which the `parameters` rule of RFC 9110 5.6.6
     would let through. Values are lowercased; q is thousandths / 1000. Never
     raises. *)
  val parseStrict : string -> entry list option

  (* Write entries back as a field value: elements joined by ", ", each
     "value" or "value;q=0.ddd" with the q taken from qMilli, trailing zeros
     removed, and ";q=1" left out. Values are written as they are, so the
     result parses back when they are tokens:
     parseStrict (toString es) gives the same values and the same qMilli. *)
  val toString : entry list -> string

  (* Entries in descending q, keeping the written order among equal q. A NaN
     q counts as 0. *)
  val sortByQ : entry list -> entry list

  (* ---- Ranked results ----
     Every acceptable offer with its q, best first; equal q keeps offer order.
     The first pair, if any, is what the matching accept*Opt function returns.
     NONE (field absent), and for Accept and Accept-Language a field with no
     list elements, gives every offer with q 1.0.
     rankEncoding lists an "identity" offer that is acceptable only by the
     default rule of RFC 9110 12.5.3 (no entry covers it) last, with a
     nominal q: the RFC gives such an offer no weight. The nominal q is 0.001,
     or the lowest q in the rest of the list when that is smaller (`parse`
     accepts "gzip;q=0.0005"), so the q column never increases. *)
  val rankMedia :
    { header : string option, offers : string list } -> (string * real) list
  val rankEncoding :
    { header : string option, offers : string list } -> (string * real) list
  val rankLanguage :
    { header : string option, offers : string list } -> (string * real) list

  (* ---- Media ranges with parameters (RFC 9110 12.5.1) ----
     acceptMedia compares an entry with an offer as whole strings and drops
     every parameter but q. The functions below keep the parameters. *)

  (* typ and subtype are lowercased ("*" for a wildcard); parameter names are
     lowercased, values are kept as written with the quotes of a quoted-string
     removed. q is thousandths / 1000. *)
  type media_range =
    { typ : string, subtype : string, params : (string * string) list, q : real }

  (* Parse an Accept value into media ranges, in order. Tolerant: whitespace
     around ";" "," and "=" is ignored; the legacy bare "*" is read as "*/*";
     the first parameter named q is the weight and anything after it is
     ignored; q may lack the leading 0 (".5") or carry more than three
     decimals (cut to three), and a q above 1 counts as 1. An element is
     DROPPED when its type or subtype is not a token, when it is "*/subtype",
     or when its q is not a number of that shape ("q=abc", "q=", "q=1e3",
     "q=-1", "q=nan"). A parameter with no "=" or with an empty name is
     skipped ("a/b;v" is read as "a/b"). A parameter given twice is kept
     twice ("a/b;v=1;v=2" has two parameters and covers no offer that carries
     a single v). Never raises. *)
  val parseMedia : string -> media_range list

  (* How specifically a range covers an offer such as
     "text/html; charset=utf-8": NONE if it does not. A range covers an offer
     when the type and subtype agree (or are wildcards) and every parameter of
     the range is also on the offer (names and values compared without regard
     to case; the offer may have more).
       "*/*" gives SOME 0, "type/*" SOME 1, "type/subtype" SOME 2, and
       "type/subtype" with n >= 1 parameters SOME (2 + n). *)
  val mediaSpecificity : media_range * string -> int option

  (* Accept negotiation that honours parameters: an offer takes the q of the
     most specific range covering it (highest q among equally specific ones);
     the highest q above 0 wins, the earliest offer on a tie, returned as
     written. NONE for the header, or a header in which no element survives
     parseMedia, is no preference (first offer). *)
  val acceptMediaParams :
    { header : string option, offers : string list } -> string option
  (* The acceptable offers with their q, best first, stable in offer order. *)
  val rankMediaParams :
    { header : string option, offers : string list } -> (string * real) list
end

(* RFC 4647 matching of language ranges against language tags. All comparisons
   ignore the case of ASCII letters (bytes from 0x80 up are compared as
   written, as everywhere in this library); tags are returned as the caller
   wrote them. Nothing here validates tags or ranges: they are split on "-"
   and compared, so a malformed one gives a literal answer. For example the
   range "*" matches the empty tag in both filtering schemes, and
   truncations "en--us" is ["en--us", "en-", "en"]. *)
signature LANG_RANGE =
sig
  (* Basic filtering, RFC 4647 3.3.1: (range, tag) match when they are equal,
     when the range is a prefix of the tag followed by "-", or when the range
     is "*". The empty range matches nothing. *)
  val matchesBasic : string * string -> bool

  (* Extended filtering, RFC 4647 3.3.2: the first subtags must agree (or the
     range's is "*"); each further range subtag must then be found in the tag
     in order, where "*" in the range is skipped and non-matching tag subtags
     are skipped unless they are a single character. *)
  val matchesExtended : string * string -> bool

  (* filterBasic ranges tags / filterExtended ranges tags: the tags matched by
     at least one range, each once, ordered by the first range that matches
     them and then by their position in `tags`. *)
  val filterBasic    : string list -> string list -> string list
  val filterExtended : string list -> string list -> string list

  (* The fallback chain of the lookup scheme, RFC 4647 3.4: the range
     (lowercased), then the range with its last subtag removed, and so on; a
     single-character subtag left at the end is removed with the subtag after
     it. truncations "zh-Hant-CN-x-priv" is
     ["zh-hant-cn-x-priv", "zh-hant-cn", "zh-hant", "zh"]. The result takes
     space quadratic in the number of subtags. *)
  val truncations : string -> string list

  (* Lookup, RFC 4647 3.4: take the ranges in order; for each, return the
     first tag equal to the range or, failing that, to one of its truncations
     (longest first). A range "*" is skipped. If no range finds a tag the
     result is `default`.
     Cost: the T tags are sorted once (O(T log T) string comparisons). A
     truncation is searched for (one binary search, O(log T) comparisons,
     each of at most its own length in characters) only when some tag has
     exactly its length; the others are passed over without being built. So
     a range of n characters costs O(n) plus O(e log T) characters for each
     distinct tag length e <= n that is the length of one of its truncations:
     linear in the range when the tags are short or few, and at most
     O(M log T) per range for M characters of tags in total. *)
  val lookup :
    { ranges : string list, tags : string list, default : string option }
    -> string option

  (* Lookup driven by an Accept-Language value: the ranges of Negotiate.parse
     with q above 0, in descending q (written order among equal q). NONE for
     the header gives `default`. *)
  val acceptLanguageLookup :
    { header : string option, offers : string list, default : string option }
    -> string option
end
