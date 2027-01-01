(* negotiate-http.sig

   Negotiation straight from an sml-http header collection. Each function
   reads its request field with Headers.getAll and joins repeated field lines
   with ", " (RFC 9110 5.3), so a field that is absent stays distinct from one
   that is present and empty: absent means no preference (first offer).

   This is the only part of sml-negotiate that refers to sml-http. *)

signature NEGOTIATE_HTTP =
sig
  (* The combined value of a field, NONE if there is no such field line. *)
  val field : Headers.headers -> string -> string option

  (* Accept, by Negotiate.acceptMediaOpt. *)
  val mediaOf : Headers.headers -> string list -> string option
  (* Accept, by Negotiate.acceptMediaParams (media-type parameters count). *)
  val mediaParamsOf : Headers.headers -> string list -> string option
  (* Accept-Encoding, by Negotiate.acceptEncodingOpt. *)
  val encodingOf : Headers.headers -> string list -> string option
  (* Accept-Language, by Negotiate.acceptLanguageOpt. *)
  val languageOf : Headers.headers -> string list -> string option
  (* Accept-Language, by LangRange.acceptLanguageLookup. *)
  val languageLookupOf :
    Headers.headers -> { offers : string list, default : string option }
    -> string option
end
