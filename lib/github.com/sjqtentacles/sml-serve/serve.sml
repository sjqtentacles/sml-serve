(* serve.sml -- the one impure edge of the sjqtentacles web stack.

   A real, MLton-only socket adapter that drives a pure `Web.app` (from
   sml-web) over a live TCP listener, using the sml-async scheduler as the
   accept event loop. It is the only module in the whole stack that opens
   sockets, reads/writes bytes, and touches the OS; everything it dispatches
   to (`Web.run` / `Http.*`) is pure and fully tested in the core repos.

   Pipeline (per the README's "Responsibilities of the adapter"):

     1. Listen   -- bind a passive stream socket on host/port.
     2. Accept   -- on the sml-async scheduler, wait with Socket.select until
                    the listener or some open connection is ready.
     3. Read     -- frame one full HTTP/1.1 message: headers up to CRLFCRLF,
                    then a body sized by Content-Length or Transfer-Encoding:
                    chunked (decoded before the app sees it).
     4. Dispatch -- hand the assembled request to the pure app (Web.run); a
                    malformed message becomes a 400, a failing app a 500.
     5. Write    -- check the head for injected line breaks, serialize with
                    Http.serializeResponse and write it back.
     6. Repeat   -- loop for keep-alive (RFC 9112), or close.

   Quarantine: MLton-only, impure, NOT covered by the dual-compiler
   byte-identical purity guarantee that the rest of the stack provides. *)

structure Serve =
struct
  structure WV  = Word8Vector
  structure WVS = Word8VectorSlice

  type sock = (INetSock.inet, Socket.active Socket.stream) Socket.sock

  infix >>= ;  val op>>= = Async.>>=

  val chunkSize = 4096

  (* ---- byte <-> string helpers over MLton sockets ---- *)

  fun sendAll (sock : sock) (s : string) : unit =
    let
      val v = Byte.stringToBytes s
      fun go i =
        if i >= WV.length v then ()
        else
          let val sent = Socket.sendVec (sock, WVS.slice (v, i, NONE))
          in if sent <= 0 then () else go (i + sent) end
    in
      go 0
    end

  (* Receive one chunk; NONE marks an orderly shutdown / EOF. *)
  fun recvChunk (sock : sock) : string option =
    let val v = Socket.recvVec (sock, chunkSize)
    in if WV.length v = 0 then NONE else SOME (Byte.bytesToString v) end

  (* Read every remaining byte until EOF (used by the close path / clients). *)
  fun recvAll (sock : sock) : string =
    let
      fun go acc =
        case recvChunk sock of
            NONE => String.concat (List.rev acc)
          | SOME more => go (more :: acc)
    in
      go []
    end

  (* ---- HTTP/1.1 message framing ---- *)

  (* A request that cannot be framed; the argument is the status to answer. *)
  exception BadMessage of int

  (* Index just past the empty line that ends the head, if present. Lines may
     end in CRLF or a bare LF (RFC 9112 2.2). *)
  fun headerEnd (buf : string) : int option =
    let
      val n = String.size buf
      fun isLF i = i < n andalso String.sub (buf, i) = #"\n"
      fun go i =
        if i >= n then NONE
        else if not (isLF i) then go (i + 1)
        else if isLF (i + 1) then SOME (i + 2)
        else if isLF (i + 2) andalso String.sub (buf, i + 1) = #"\r"
        then SOME (i + 3)
        else go (i + 1)
    in
      go 0
    end

  (* What may go on the wire in a message head: a field name is a token
     (RFC 9110 5.6.2), and a value holds no CR, LF or NUL (RFC 9110 5.5).
     Checked here, not in Http, whose serializer trusts its input. *)
  fun isToken s =
    s <> "" andalso
    CharVector.all (fn c => Char.isAlphaNum c
                            orelse Char.contains "!#$%&'*+-.^_`|~" c) s
  fun isLineSafe s =
    CharVector.all (fn c => c <> #"\r" andalso c <> #"\n" andalso c <> #"\000") s
  fun validHeaders hs =
    List.all (fn (k, v) => isToken k andalso isLineSafe v) (Headers.toList hs)

  (* One or more digits and nothing else, bounded to 2^31 - 1 before each
     multiplication, so nothing raises Overflow. *)
  fun parseDigits base s =
    let
      fun digit c =
        if Char.isDigit c then Char.ord c - Char.ord #"0"
        else if Char.isHexDigit c
        then Char.ord (Char.toLower c) - Char.ord #"a" + 10
        else base
      fun loop (c, acc) =
        case acc of
            NONE => NONE
          | SOME n =>
              let val d = digit c in
                if d >= base orelse n > (2147483647 - d) div base then NONE
                else SOME (n * base + d)
              end
    in
      if s = "" then NONE else CharVector.foldl loop (SOME 0) s
    end

  (* Find the end of the chunked body that starts at index `start` of `buf`.
     SOME (decoded body, index after it), or NONE if more bytes are needed.
     Raises BadMessage 400 if it is malformed. *)
  fun chunkedBody (buf : string) (start : int) : (string * int) option =
    let
      val n = String.size buf
      fun bad () = raise BadMessage 400
      (* The line at i without its CRLF, and the index after it. *)
      fun line i =
        let
          fun find j =
            if j >= n then NONE
            else if String.sub (buf, j) <> #"\n" then find (j + 1)
            else if j > i andalso String.sub (buf, j - 1) = #"\r"
            then SOME (String.substring (buf, i, j - 1 - i), j + 1)
            else bad ()
        in find i end
      fun size l =
        let val digits = Substring.takel (fn c => c <> #";") (Substring.full l)
            val digits = Substring.dropr (fn c => c = #" " orelse c = #"\t") digits
        in
          case parseDigits 16 (Substring.string digits) of
              SOME k => k
            | NONE => bad ()
        end
      (* Trailer fields are checked, then dropped. *)
      fun trailer i =
        case line i of
            NONE => NONE
          | SOME ("", next) => SOME next
          | SOME (l, next) =>
              let val (name, rest) = Substring.position ":" (Substring.full l)
              in
                if isToken (Substring.string name) andalso isLineSafe l
                   andalso not (Substring.isEmpty rest)
                then trailer next else bad ()
              end
      fun chunk i acc =
        case line i of
            NONE => NONE
          | SOME (l, i1) =>
              (case size l of
                   0 => Option.map (fn next => (String.concat (List.rev acc), next))
                                   (trailer i1)
                 | k =>
                     if k > n - i1 then NONE
                     else
                       case line (i1 + k) of
                           NONE => if n - (i1 + k) >= 2 then bad () else NONE
                         | SOME ("", next) =>
                             chunk next (String.substring (buf, i1, k) :: acc)
                         | SOME _ => bad ())
    in
      chunk start []
    end

  (* Members of a comma-separated field, over all of its lines. *)
  fun codings headers =
    let
      fun trim s = Substring.string (Substring.dropr Char.isSpace
                     (Substring.dropl Char.isSpace (Substring.full s)))
    in
      List.filter (fn c => c <> "")
        (List.map (String.map Char.toLower o trim)
          (List.concat (List.map (String.fields (fn c => c = #","))
            (Headers.getAll headers "Transfer-Encoding"))))
    end

  (* The body that starts at index `start` of `buf`, framed per RFC 9112 6.3,
     and the index after it. NONE means "need more bytes from the socket".
     Raises BadMessage if the framing is invalid. *)
  fun bodyAt headers (buf : string) (start : int) : (string * int) option =
    if Headers.has headers "Transfer-Encoding" then
      (case List.rev (codings headers) of
           ["chunked"] => chunkedBody buf start
         | "chunked" :: others =>
             (* a coding under chunked that we cannot undo *)
             raise BadMessage
               (if List.exists (fn c => c = "chunked") others then 400 else 501)
         | _ => raise BadMessage 400)
    else
      case List.map (parseDigits 10) (Headers.getAll headers "Content-Length") of
          (* No framing headers => a request has no body. *)
          [] => SOME ("", start)
        | SOME n :: others =>
            if List.exists (fn x => x <> SOME n) others then raise BadMessage 400
            else if n > String.size buf - start then NONE
            else SOME (String.substring (buf, start, n), start + n)
        | NONE :: _ => raise BadMessage 400

  (* Split the bytes after a head into this message's body, with any chunked
     framing removed, and what remains for the next pipelined message. NONE
     means "need more bytes". Raises BadMessage if the framing is invalid. *)
  fun frameBody headers (afterHead : string)
      : { body : string, rest : string } option =
    Option.map (fn (body, next) =>
                  { body = body, rest = String.extract (afterHead, next, NONE) })
               (bodyAt headers afterHead 0)

  (* The first complete request in `buf` and the bytes after it. NONE means
     "need more bytes". Raises BadMessage if it is malformed. A chunked body is
     handed over decoded, with Content-Length in place of Transfer-Encoding
     (RFC 9112 7.1.3). `close` is set if the framing requires closing the
     connection after the response (RFC 9112 6.1). *)
  fun frameRequest (buf : string)
      : { request : Http.request, close : bool, rest : string } option =
    case headerEnd buf of
        NONE => NONE
      | SOME start =>
          case Http.parseRequest (String.substring (buf, 0, start)) of
              NONE => raise BadMessage 400
            | SOME { method, target, version, headers, ... } =>
                if not (validHeaders headers) then raise BadMessage 400
                else
                  case bodyAt headers buf start of
                      NONE => NONE
                    | SOME (body, next) =>
                        let
                          val chunked = Headers.has headers "Transfer-Encoding"
                          val hs =
                            if chunked
                            then Headers.set
                                   (Headers.remove
                                     (Headers.remove headers "Transfer-Encoding") "Trailer")
                                   "Content-Length" (Int.toString (String.size body))
                            else headers
                        in
                          SOME { request = { method = method, target = target
                                           , version = version, headers = hs, body = body }
                               , close = chunked
                                         andalso (Headers.has headers "Content-Length"
                                                  orelse version = "HTTP/1.0")
                               , rest = String.extract (buf, next, NONE) }
                        end

  (* Read exactly one full HTTP message, starting from any bytes already
     buffered in `initial`. Returns SOME (message, leftover), with a chunked
     body already decoded, or NONE on EOF before any bytes arrived. Raises
     BadMessage on a malformed or truncated message. *)
  fun readMessage (sock : sock) (initial : string)
      : (string * string) option =
    case frameRequest initial of
        SOME { request, rest, ... } => SOME (Http.serializeRequest request, rest)
      | NONE =>
          (case recvChunk sock of
               NONE => if initial = "" then NONE else raise BadMessage 400
             | SOME more => readMessage sock (initial ^ more))

  (* ---- keep-alive policy (RFC 9112 9.x) ---- *)

  fun keepAlive (req : Http.request) : bool =
    case Headers.get (#headers req) "Connection" of
        SOME c => not (String.isSubstring "close" (String.map Char.toLower c))
      | NONE => #version req = "HTTP/1.1"

  (* Frame a response to a request with this method: add a Content-Length when
     the handler left the body unframed (no Content-Length and no
     Transfer-Encoding), drop the body where the protocol allows none
     (RFC 9110 6.4.1, 8.6; RFC 9112 6.1), and advertise the connection
     disposition we actually intend to use. *)
  fun finalizeFor (method : string) (alive : bool) (res : Http.response)
      : Http.response =
    let
      val status = #status res
      val hs0 = #headers res
      val framed = Headers.has hs0 "Content-Length"
                   orelse Headers.has hs0 "Transfer-Encoding"
      val noContent = status = 204 orelse (status >= 100 andalso status < 200)
      val bodiless = noContent orelse status = 304 orelse method = "HEAD"
      val hs1 =
        if noContent
        then Headers.remove (Headers.remove hs0 "Content-Length") "Transfer-Encoding"
        else if framed orelse status = 304
                (* a HEAD handler that gives no body does not tell us its length *)
                orelse (method = "HEAD" andalso #body res = "")
        then hs0
        else Headers.set hs0 "Content-Length"
               (Int.toString (String.size (#body res)))
      val hs2 = Headers.set hs1 "Connection"
                  (if alive then "keep-alive" else "close")
    in
      { version = #version res, status = status, reason = #reason res
      , headers = hs2, body = if bodiless then "" else #body res }
    end

  val finalize = finalizeFor "GET"

  fun badRequest () : Http.response = Http.text 400 "Bad Request"

  (* The app returned a head that cannot be sent: a line break or NUL in it
     would add header lines or split the response. *)
  exception InvalidResponse

  (* The only way a response reaches a socket. *)
  fun render (res : Http.response) : string =
    let
      val { version, status, reason, headers, ... } = res
      val validVersion =
        String.size version = 8 andalso String.isPrefix "HTTP/" version
        andalso Char.isDigit (String.sub (version, 5))
        andalso String.sub (version, 6) = #"."
        andalso Char.isDigit (String.sub (version, 7))
    in
      if validVersion andalso status >= 100 andalso status <= 999
         andalso isLineSafe reason andalso validHeaders headers
      then Http.serializeResponse res
      else raise InvalidResponse
    end

  (* ---- buffered bytes -> response bytes (no I/O) ---- *)

  (* `rest` is SOME of the bytes left for the next request, or NONE if the
     connection must be closed once `wire` is sent. `failure` is what the app
     raised, if it did. *)
  type answer = { wire : string, rest : string option, failure : exn option }

  fun refuse code : answer =
    { wire = render (finalizeFor "GET" false
                       (if code = 400 then badRequest ()
                        else Http.text code (Status.reason code)))
    , rest = NONE, failure = NONE }

  (* Answer the first request in `buf`; NONE means "need more bytes". *)
  fun answer (app : Web.app) (buf : string) : answer option =
    (case frameRequest buf of
         NONE => NONE
       | SOME { request, close, rest } =>
           let
             val alive = not close andalso keepAlive request
           in
             SOME { wire = render (finalizeFor (#method request) alive
                                     (Web.run app request))
                  , rest = if alive then SOME rest else NONE, failure = NONE }
             handle e =>
               SOME { wire = render (finalizeFor (#method request) false
                                       (Http.text 500 "Internal Server Error"))
                    , rest = NONE, failure = SOME e }
           end)
    handle BadMessage code => SOME (refuse code)

  (* What to answer when the client stops sending with `buf` unanswered. *)
  fun answerEOF "" = NONE
    | answerEOF _ = SOME (refuse 400)

  fun closeQuietly sock = Socket.close sock handle OS.SysErr _ => ()

  (* ---- per-connection handler (async) ---- *)

  (* Serve one accepted connection: frame -> dispatch (pure) -> write, looping
     while keep-alive holds, then close. All I/O is lifted through Async.delay
     so the handler is an ordinary `unit Async.async` the scheduler can run.
     It blocks while the client is silent. The socket is always closed; if the
     app raises, the client gets a 500 and the async fails with that exception. *)
  fun handleConn (app : Web.app) (sock : sock) : unit Async.async =
    let
      fun receive buf =
        case answer app buf of
            SOME a => SOME a
          | NONE =>
              (case recvChunk sock of
                   NONE => answerEOF buf
                 | SOME more => receive (buf ^ more))
      fun loop leftover =
        Async.delay (fn () => receive leftover) >>= (fn next =>
          case next of
              NONE => Async.return ()
            | SOME { wire, rest, failure } =>
                Async.delay (fn () => sendAll sock wire) >>= (fn () =>
                  case (failure, rest) of
                      (SOME e, _) => Async.fail e
                    | (NONE, SOME more) => loop more
                    | (NONE, NONE) => Async.return ()))
      fun closed () = Async.delay (fn () => closeQuietly sock)
    in
      Async.recover (loop "") (fn e => closed () >>= (fn () => Async.fail e))
      >>= closed
    end

  (* ---- listener setup ---- *)

  (* The host name could not be resolved. *)
  exception Resolve of string

  (* "" is every interface, like "0.0.0.0". *)
  fun resolveAddr ("", port : int) : INetSock.sock_addr = INetSock.any port
    | resolveAddr (host : string, port) =
    case NetHostDB.fromString host of
        SOME ia => INetSock.toAddr (ia, port)
      | NONE =>
          (case NetHostDB.getByName host of
               SOME entry => INetSock.toAddr (NetHostDB.addr entry, port)
             | NONE => raise Resolve host)

  (* Bind a passive listener and return it together with the port actually
     bound (useful when `port = 0` asks the OS for an ephemeral port). *)
  fun listenOn { host : string, port : int }
      : (INetSock.inet, Socket.passive Socket.stream) Socket.sock * int =
    let
      val addr = resolveAddr (host, port)
      val listener = INetSock.TCP.socket ()
      fun setup () =
        let
          val () = Socket.Ctl.setREUSEADDR (listener, true)
          val () = Socket.bind (listener, addr)
          val () = Socket.listen (listener, 128)
          val (_, boundPort) = INetSock.fromAddr (Socket.Ctl.getSockName listener)
        in
          (listener, boundPort)
        end
    in
      setup () handle e => (Socket.close listener; raise e)
    end

  (* ---- the event loop ---- *)

  (* An open connection: the bytes received but not yet answered, the response
     being sent with the number of its bytes already sent, and whether to close
     once it is sent. *)
  type conn = { sock : sock, buf : string
              , out : (WV.vector * int) option, closing : bool }

  (* Socket.select handles only descriptors below 1024. *)
  val maxConns = 512

  (* A write to a connection the client has closed must fail with an error, not
     kill the process. A handler that the program installed is left alone. *)
  fun ignoreSigPipe () =
    if MLton.Signal.Handler.isDefault (MLton.Signal.getHandler Posix.Signal.pipe)
    then MLton.Signal.setHandler (Posix.Signal.pipe, MLton.Signal.Handler.ignore)
    else ()

  (* sendVecNB alone can still block on macOS, which ignores MSG_DONTWAIT when
     sending, so the descriptor itself is made non-blocking. *)
  fun setNonBlocking (sock : sock) =
    case Posix.FileSys.iodToFD (Socket.ioDesc sock) of
        SOME fd => Posix.IO.setfl (fd, Posix.IO.O.nonblock)
      | NONE => ()

  (* Advance a connection as far as it goes without blocking. NONE: it was
     closed. *)
  fun send onError app (c as { sock, out, closing, buf } : conn) : conn option =
    case out of
        NONE => next onError app c
      | SOME (v, i) =>
          if i >= WV.length v then
            (if closing then (closeQuietly sock; NONE)
             else next onError app { sock = sock, buf = buf, out = NONE, closing = false })
          else
            case Socket.sendVecNB (sock, WVS.slice (v, i, NONE)) of
                NONE => SOME c
              | SOME k => send onError app { sock = sock, buf = buf
                                           , out = SOME (v, i + k), closing = closing }

  and next onError app (c : conn) =
    case answer app (#buf c) of
        NONE => SOME c
      | SOME a => queue onError app (#sock c) a

  and queue onError app sock ({ wire, rest, failure } : answer) =
    ( Option.app onError failure
    ; send onError app { sock = sock, buf = Option.getOpt (rest, "")
                       , out = SOME (Byte.stringToBytes wire, 0)
                       , closing = not (Option.isSome rest) } )

  (* The connection's socket is ready for what it was waiting for. *)
  fun advance onError app (c as { sock, buf, out, ... } : conn) : conn option =
    (if Option.isSome out then send onError app c
     else
       case Socket.recvVecNB (sock, chunkSize) of
           NONE => SOME c
         | SOME v =>
             if WV.length v > 0
             then next onError app { sock = sock, buf = buf ^ Byte.bytesToString v
                                   , out = NONE, closing = false }
             else
               case answerEOF buf of
                   NONE => (closeQuietly sock; NONE)
                 | SOME a => queue onError app sock a)
    handle OS.SysErr _ => (closeQuietly sock; NONE)   (* the client is gone *)

  (* ---- the public entry point ---- *)

  (* Bind a listener and serve forever on the sml-async scheduler. One thread
     serves all connections, waiting in Socket.select until one can be read or
     written, so a silent or slow client does not hold up the others. (The app
     itself runs to completion on each request.) When the process runs out of
     descriptors, or at maxConns, the connection that has been inactive longest
     is closed to make room.

     If the app raises or returns an invalid head, the client gets a 500 and
     `onError` gets the exception. SIGPIPE is ignored from here on, unless the
     program handles it.

     Each step is trampolined through `Scheduler.soon`, so the loop runs in
     constant stack space. *)
  fun serveWith { host : string, port : int, onError : exn -> unit }
                (app : Web.app) : unit =
    let
      val () = ignoreSigPipe ()
      val sched = Scheduler.new ()
      val (listener, _) = listenOn { host = host, port = port }
      fun member descs sock =
        let val d = Socket.sockDesc sock
        in List.exists (fn d' => Socket.sameDesc (d, d')) descs end

      (* `conns` has the least recently active connection first. *)
      fun dropOldest [] = []
        | dropOldest (c :: cs : conn list) = (closeQuietly (#sock c); cs)

      fun noDescriptor (OS.SysErr (_, err)) =
            err = SOME Posix.Error.mfile orelse err = SOME Posix.Error.nfile
        | noDescriptor _ = false

      (* Is there a descriptor for one more connection? Asked before accepting,
         because on macOS an accept that fails for want of one has already
         thrown the new connection away. *)
      fun canAccept () =
        case Posix.FileSys.iodToFD (Socket.ioDesc listener) of
            NONE => true
          | SOME fd => (Posix.IO.close (Posix.IO.dup fd); true)
                       handle e => not (noDescriptor e)

      (* Returns the connections, and whether to look for new ones at once. *)
      fun accept conns =
        if canAccept () then acceptOne conns
        else if List.null conns then (conns, false)
        else acceptOne (dropOldest conns)
      and acceptOne conns =
        (case Socket.acceptNB listener of
             NONE => (conns, true)
           | SOME (sock, _) =>
               ( setNonBlocking sock
               ; ((if List.length conns >= maxConns then dropOldest conns else conns)
                  @ [{ sock = sock, buf = "", out = NONE, closing = false }], true) ))
        handle OS.SysErr _ => (conns, false)

      (* After a failed accept, wait before trying again: the listener stays
         ready and the loop would spin. *)
      fun poll (conns, accepting) () =
        let
          val (sending, receiving) =
            List.partition (fn c : conn => Option.isSome (#out c)) conns
          val { rds, wrs, ... } =
            Socket.select
              { rds = (if accepting then [Socket.sockDesc listener] else [])
                      @ List.map (Socket.sockDesc o #sock) receiving
              , wrs = List.map (Socket.sockDesc o #sock) sending
              , exs = []
              , timeout = if accepting then NONE else SOME (Time.fromMilliseconds 100) }
            handle e as OS.SysErr (_, err) =>
              if err = SOME Posix.Error.intr then { rds = [], wrs = [], exs = [] }
              else raise e
          val (active, waiting) =
            List.partition (fn c : conn =>
              member (if Option.isSome (#out c) then wrs else rds) (#sock c)) conns
          val conns = waiting @ List.mapPartial (advance onError app) active
          val state = if accepting andalso member rds listener then accept conns
                      else (conns, true)
        in
          Scheduler.soon sched (poll state)
        end
      val () = Scheduler.soon sched (poll ([], true))
    in
      Scheduler.run sched
    end

  fun serve { host : string, port : int } (app : Web.app) : unit =
    serveWith { host = host, port = port, onError = fn _ => () } app
end
