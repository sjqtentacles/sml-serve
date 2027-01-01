(* negotiate-http.sml -- negotiation from sml-http headers. *)

structure NegotiateHttp :> NEGOTIATE_HTTP =
struct
  fun field headers name =
    case Headers.getAll headers name of
        [] => NONE
      | values => SOME (String.concatWith ", " values)

  fun mediaOf headers offers =
    Negotiate.acceptMediaOpt { header = field headers "accept", offers = offers }

  fun mediaParamsOf headers offers =
    Negotiate.acceptMediaParams
      { header = field headers "accept", offers = offers }

  fun encodingOf headers offers =
    Negotiate.acceptEncodingOpt
      { header = field headers "accept-encoding", offers = offers }

  fun languageOf headers offers =
    Negotiate.acceptLanguageOpt
      { header = field headers "accept-language", offers = offers }

  fun languageLookupOf headers { offers, default } =
    LangRange.acceptLanguageLookup
      { header = field headers "accept-language", offers = offers
      , default = default }
end
