(* web.sml -- the umbrella app wiring router + middleware + negotiation. *)

structure Web :> WEB =
struct
  type request = Http.request
  type response = Http.response

  type app = { handler : request -> response }

  fun make { middleware, routes, notFound } =
    let
      val router = Router.make routes
      val base : request -> response =
        fn req => Router.dispatch router notFound req
      val handler = Middleware.compose middleware base
    in
      { handler = handler }
    end

  fun run (app : app) req = #handler app req

  fun isBlank s = List.all Char.isSpace (String.explode s)

  (* The non-blank elements of a comma-separated field, over all its lines. *)
  fun elements headers name =
    let
      fun trim s =
        Substring.string
          (Substring.dropl Char.isSpace (Substring.dropr Char.isSpace (Substring.full s)))
    in
      case Headers.getCombined headers name of
          NONE => []
        | SOME v =>
            List.filter (fn e => e <> "") (List.map trim (String.fields (fn c => c = #",") v))
    end

  fun isLength s = s <> "" andalso List.all Char.isDigit (String.explode s)

  (* Decode the message framing: Http.parseRequest leaves the bytes after the
     head as they are. A decoded chunked body no longer matches its
     Transfer-Encoding, so that header is rewritten (RFC 9112 7.1.3) and a
     handler that decodes again gets the same body. NONE on bad framing. *)
  fun decodeFraming ({ method, target, version, headers, body } : request) =
    let
      val te = "Transfer-Encoding" and cl = "Content-Length"
      fun request (headers, body) =
        { method = method, target = target, version = version
        , headers = headers, body = body }
      fun decode headers = Http.decodeBody headers body
      fun mentionsChunked c = String.isSubstring "chunked" (String.map Char.toLower c)
    in
      case (List.rev (elements headers te), elements headers cl) of
          ([], []) =>
            if Headers.has headers cl then NONE   (* blank Content-Length *)
            else SOME (request (Headers.remove headers te, body))
        | ([], n :: ns) =>
            (* a repeated length is one length if all copies agree (RFC 9110 8.6) *)
            if isLength n andalso List.all (fn m => m = n) ns
            then
              let
                val headers = Headers.remove headers te
                val headers = if List.null ns then headers else Headers.set headers cl n
              in Option.map (fn b => request (headers, b)) (decode headers) end
            else NONE
        | (last :: before', _) =>
            (* chunked must come last, once, without parameters (RFC 9112 6.1) *)
            if List.exists mentionsChunked before' then NONE
            else if String.map Char.toLower last = "chunked" then
              Option.map
                (fn b =>
                   let
                     val hs = Headers.set headers cl (Int.toString (String.size b))
                   in
                     request
                       ( case List.rev before' of
                             [] => Headers.remove hs te
                           | rest => Headers.set hs te (String.concatWith ", " rest)
                       , b )
                   end)
                (decode (Headers.set headers te last))
            else if mentionsChunked last then NONE
            else SOME (request (headers, body))
    end

  fun runString app raw =
    Option.map (run app) (Option.mapPartial decodeFraming (Http.parseRequest raw))

  (* Repeated field lines form one comma-separated list (RFC 9110 5.3). NONE
     when the field is absent, SOME "" when every line of it is blank. *)
  fun listHeader (req : request) name =
    if Headers.has (#headers req) name
    then SOME (String.concatWith ", "
                 (List.filter (not o isBlank) (Headers.getAll (#headers req) name)))
    else NONE

  fun headerOr req name = Option.getOpt (listHeader req name, "")

  fun negotiateMedia req offers =
    Negotiate.acceptMedia { header = headerOr req "accept", offers = offers }

  fun negotiateLanguage req offers =
    Negotiate.acceptLanguage { header = headerOr req "accept-language", offers = offers }

  (* An absent Accept-Encoding is no preference, but an empty one asks for no
     content coding (RFC 9110 12.5.3). Negotiate.acceptEncoding cannot tell the
     two apart from a string, so neither is passed to it as "". *)
  fun negotiateEncoding req offers =
    case listHeader req "accept-encoding" of
        NONE => (case offers of [] => NONE | first :: _ => SOME first)
      | SOME "" => Negotiate.acceptEncoding { header = "identity", offers = offers }
      | SOME v => Negotiate.acceptEncoding { header = v, offers = offers }
end
