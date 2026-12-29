(* negotiate.sig

   RFC 9110 5.3 proactive content negotiation. Parses Accept,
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
end
