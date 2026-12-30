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
end
