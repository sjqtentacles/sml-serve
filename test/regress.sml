(* test/regress.sml -- regression tests for framing, error handling and the
   accept loop.

   The first group drives `Serve.handleConn` in this process, like
   integration.sml. The second runs `Serve.serve` in a forked child, because it
   needs several clients at once and `serve` never returns. Every client read
   has a timeout, so a server that never answers fails a check instead of
   hanging the suite. *)

structure RegressTests =
struct
  exception Boom

  fun has needle hay = String.isSubstring needle hay
  val occurrences = IntegrationTests.occurrences

  (* Echoes what the app was given, and misbehaves on request. *)
  val calls = ref 0
  fun reply status headers body =
    Http.response status (Headers.fromList headers) body
  fun handler (req : Http.request) : Http.response =
    let
      val hs = #headers req
      fun shown name = case Headers.get hs name of SOME v => v | NONE => "-"
    in
      calls := !calls + 1;
      case #target req of
          "/boom"      => raise Boom
        | "/204"       => reply 204 [("Transfer-Encoding", "chunked")] "body"
        | "/204len"    => Http.text 204 "body"
        | "/304"       => reply 304 [("ETag", "\"a\"")] "body"
        | "/plain"     => reply 200 [] "plain body"
        | "/value"     => reply 200 [("Location", "/a\r\nSet-Cookie: evil=1")] ""
        | "/value-lf"  => reply 200 [("Location", "/a\nSet-Cookie: evil=1")] ""
        | "/value-cr"  => reply 200 [("Location", "/a\rSet-Cookie: evil=1")] ""
        | "/value-nul" => reply 200 [("Location", "/a\000evil=1")] ""
        | "/name"      => reply 200 [("X: a\r\nevil", "1")] ""
        | "/name-empty" => reply 200 [("", "evil")] ""
        | "/reason"    =>
            { version = "HTTP/1.1", status = 200, reason = "OK\r\nevil: 1"
            , headers = Headers.empty, body = "" }
        | "/version"   =>
            { version = "HTTP/1.1 200 OK\r\nevil: 1\r\n", status = 200
            , reason = "OK", headers = Headers.empty, body = "" }
        | "/status"    => reply ~1 [] "evil"
        | "/tab"       => reply 200 [("X-Tab", "a\tb \200")] ""
        | "/big"       => reply 200 [] (CharVector.tabulate (4000000, fn _ => #"x"))
        | target       =>
            reply 200 []
              (String.concat [ "<", #method req, " ", target, " [", #body req
                             , "] te=", shown "Transfer-Encoding"
                             , " len=", shown "Content-Length", ">" ])
    end
  (* `:to` arrives percent-decoded, so it can hold CR and LF. *)
  val go : Router.handler =
    fn _ => fn params =>
      case params of
          (_, to) :: _ => Http.redirect ("/u/" ^ to)
        | [] => Http.text 500 "no parameter"
  val app = Web.make { middleware = [], routes = [ Router.get "/go/:to" go ]
                     , notFound = handler }

  (* ---- clients ---- *)

  fun connect port : Serve.sock =
    let val s : Serve.sock = INetSock.TCP.socket ()
    in
      (Socket.connect (s, IntegrationTests.loopbackAddr port); s)
      handle e => (Socket.close s; raise e)
    end

  fun readable (s : Serve.sock) =
    not (List.null (#rds (Socket.select
      { rds = [Socket.sockDesc s], wrs = [], exs = []
      , timeout = SOME (Time.fromSeconds 3) })))

  (* Read until `enough` holds, the peer closes, or nothing comes for 3 s. *)
  fun readUntil enough s =
    let
      fun go acc =
        if enough acc then acc
        else if not (readable s) then acc ^ "<TIMEOUT>"
        else case Serve.recvChunk s of
                 NONE => acc ^ "<EOF>"
               | SOME more => go (acc ^ more)
    in
      go "" handle OS.SysErr _ => "<RESET>"
    end
  val readAll = readUntil (fn _ => false)

  (* Send `request`, optionally shut down the write side, let the adapter
     finish the connection; returns the response and the async's result. *)
  fun talk shut request =
    let
      val (listener, port) = Serve.listenOn { host = "127.0.0.1", port = 0 }
      val client = connect port
      val () = Serve.sendAll client request
      val () = if shut then Socket.shutdown (client, Socket.NO_SENDS) else ()
      val (conn, _) = Socket.accept listener
      val result = Async.runToCompletion (Serve.handleConn app conn)
      val resp = readAll client
    in
      Socket.close client; Socket.close listener;
      (resp, result)
    end
  fun ask request = #1 (talk true request)

  val get = "GET /next HTTP/1.1\r\nConnection: close\r\n\r\n"
  fun post headers body =
    "POST /p HTTP/1.1\r\n" ^ headers ^ "\r\n" ^ body

  (* One response with this status, then close; the app never ran. *)
  fun rejects name status request =
    let
      val () = calls := 0
      val r = ask request
    in
      Harness.check name
        (String.isPrefix ("HTTP/1.1 " ^ status) r andalso occurrences "HTTP/1.1 " r = 1
         andalso has "Connection: close" r andalso String.isSuffix "<EOF>" r
         andalso !calls = 0)
    end

  fun contentLength () =
    ( Harness.section "Content-Length framing"
    ; List.app (fn v =>
        rejects ("rejected: \"" ^ v ^ "\"") "400"
          (post ("Content-Length: " ^ v ^ "\r\n") get))
        [ "4294967296", "2147483648", "-1", "~1", "+11", "11abc", "11, 12", "0x1", "" ]
    ; rejects "rejected: two different values" "400"
        (post "Content-Length: 0\r\nContent-Length: 5\r\n" get)
    ; rejects "rejected: space before the colon" "400"
        (post "Content-Length : 5\r\n" get)
    ; let val r = ask (post "Content-Length: 2\r\ncontent-length: 2\r\n" ("hi" ^ get))
      in
        Harness.check "repeated equal values: body and next request"
          (has "<POST /p [hi]" r andalso has "<GET /next []" r)
      end
    ; let val r = ask (post "Content-Length: 0\r\n" get)
      in
        Harness.check "zero: empty body and next request"
          (has "<POST /p []" r andalso has "<GET /next []" r)
      end )

  val te = "Transfer-Encoding: chunked\r\n"

  fun chunked () =
    ( Harness.section "chunked framing"
    ; let val r = ask (post te ("5\r\nhello\r\n0\r\n\r\n" ^ get))
      in
        Harness.check "decoded body, rewritten headers"
          (has "<POST /p [hello] te=- len=5>" r);
        Harness.check "pipelined request after it is answered" (has "<GET /next []" r)
      end
    ; Harness.check "several chunks, hex sizes, extension, trailer"
        (let val r = ask (post te ("A;x=y\r\n0123456789\r\n01 ;z\r\n!\r\n000\r\nX-T: 1\r\n\r\n" ^ get))
         in has "[0123456789!]" r andalso has "<GET /next []" r end)
    ; Harness.check "empty chunked body" (has "<POST /p [] te=- len=0>" (ask (post te "0\r\n\r\n")))
    ; List.app (fn (name, body) => rejects ("rejected: " ^ name) "400" (post te (body ^ get)))
        [ ("size not hex", "zz\r\nhello\r\n0\r\n\r\n")
        , ("empty size", "\r\nhello\r\n0\r\n\r\n")
        , ("signed size", "-5\r\nhello\r\n0\r\n\r\n")
        , ("size 2^31", "80000000\r\nhello\r\n0\r\n\r\n")
        , ("size 2^32+5", "100000005\r\nhello\r\n0\r\n\r\n")
        , ("data longer than its size", "4\r\nhello\r\n0\r\n\r\n")
        , ("size line ended by a bare LF", "5\nhello\r\n0\r\n\r\n")
        , ("no empty line after the last chunk", "5\r\nhello\r\n0\r\n") ]
    ; List.app (fn (name, status, v) =>
        rejects ("rejected: " ^ name) status
          (post ("Transfer-Encoding: " ^ v ^ "\r\n") ("0\r\n\r\n" ^ get)))
        [ ("coding gzip alone", "400", "gzip")
        , ("coding xchunkedy", "400", "xchunkedy")
        , ("chunked not final", "400", "chunked, gzip")
        , ("chunked twice", "400", "chunked, chunked")
        , ("gzip under chunked", "501", "gzip, chunked") ]
    ; let val r = ask (post (te ^ "Content-Length: 3\r\n") ("5\r\nhello\r\n0\r\n\r\n" ^ get))
      in
        Harness.check "with Content-Length: chunked wins, then close"
          (has "[hello] te=- len=5>" r andalso occurrences "HTTP/1.1 200" r = 1
           andalso has "Connection: close" r)
      end )

  fun truncated () =
    ( Harness.section "truncated messages"
    ; rejects "head without its empty line" "400" "GET / HTTP/1.1\r\nHost: x\r\n"
    ; rejects "body shorter than Content-Length" "400" (post "Content-Length: 100\r\n" "abc")
    ; rejects "chunked body without its last chunk" "400" (post te "5\r\nhello\r\n")
    ; Harness.checkString "EOF before any byte: no response" ("<EOF>", ask "")
    ; Harness.check "head with bare LF line ends still accepted"
        (has "<GET /lf []" (ask "GET /lf HTTP/1.1\nHost: x\n\n")) )

  fun failures () =
    ( Harness.section "app failures"
    ; let val (r, result) = talk false "GET /boom HTTP/1.1\r\n\r\n"
      in
        Harness.check "exception: 500, then close"
          (String.isPrefix "HTTP/1.1 500" r andalso has "Connection: close" r
           andalso String.isSuffix "<EOF>" r);
        Harness.check "exception: still the result of handleConn"
          (case result of AsyncResult.Error Boom => true | _ => false)
      end )

  fun injection () =
    ( Harness.section "response head injection"
    ; List.app (fn target =>
        let val r = ask ("GET " ^ target ^ " HTTP/1.1\r\n\r\n")
        in
          Harness.check (target ^ ": 500, nothing injected")
            (String.isPrefix "HTTP/1.1 500" r andalso not (has "evil" r)
             andalso String.isSuffix "<EOF>" r)
        end)
        [ "/value", "/value-lf", "/value-cr", "/value-nul", "/name", "/name-empty"
        , "/reason", "/version", "/status" ]
    ; Harness.check "tab, space and high bytes in a value are kept"
        (has "X-Tab: a\tb \200\r\n" (ask "GET /tab HTTP/1.1\r\n\r\n")) )

  fun bodiless () =
    let
      fun bodyOf r =
        let val (_, rest) = Substring.position "\r\n\r\n" (Substring.full r)
        in Substring.string (Substring.triml 4 rest) end
      fun req m target = ask (m ^ " " ^ target ^ " HTTP/1.1\r\n\r\n")
      val head = req "HEAD" "/plain"
      val s204 = req "GET" "/204"
      val s204len = req "GET" "/204len"
      val s304 = req "GET" "/304"
      fun framed r = has "Content-Length" r orelse has "Transfer-Encoding" r
    in
      Harness.section "responses without a body";
      Harness.checkString "HEAD: no body" ("<EOF>", bodyOf head);
      Harness.check "HEAD: length of the GET body" (has "Content-Length: 10\r\n" head);
      Harness.checkString "204: no body" ("<EOF>", bodyOf s204);
      Harness.check "204: no framing header" (not (framed s204 orelse framed s204len));
      Harness.checkString "304: no body" ("<EOF>", bodyOf s304);
      Harness.check "304: no Content-Length added" (not (framed s304));
      Harness.checkString "GET: body kept" ("plain body<EOF>", bodyOf (req "GET" "/plain"))
    end

  fun listening () =
    ( Harness.section "listener"
    ; Harness.checkRaises "unresolvable host is an error, not every interface"
        (fn () =>
          let val (l, _) = Serve.listenOn { host = "no-such-host.invalid", port = 0 }
          in Socket.close l end)
    ; let
        val (l, _) = Serve.listenOn { host = "", port = 0 }
        val (addr, _) = INetSock.fromAddr (Socket.Ctl.getSockName l)
      in
        Harness.checkString "\"\" is every interface" ("0.0.0.0", NetHostDB.toString addr);
        Socket.close l
      end
    ; let
        val (l, port) = Serve.listenOn { host = "localhost", port = 0 }
      in
        Harness.check "localhost resolves" (port > 0); Socket.close l
      end )

  (* ---- `serve` in a child process ---- *)

  fun pause ms = ignore (OS.IO.poll ([], SOME (Time.fromMilliseconds ms)))

  (* Run `body port` against a server; `limit` caps its open files. *)
  fun withServer limit body =
    let
      val (l, port) = Serve.listenOn { host = "127.0.0.1", port = 0 }
      val () = Socket.close l
      val () = TextIO.flushOut TextIO.stdOut
    in
      case Posix.Process.fork () of
          NONE =>
            (( case limit of
                   NONE => ()
                 | SOME n =>
                     let val { hard, ... } = MLton.Rlimit.get MLton.Rlimit.numFiles
                     in MLton.Rlimit.set (MLton.Rlimit.numFiles, { hard = hard, soft = n }) end
             ; Serve.serve { host = "127.0.0.1", port = port } app )
             handle _ => ();
             Posix.Process.exit 0w1)
        | SOME pid =>
            let
              fun ready 0 = ()
                | ready n = Socket.close (connect port)
                            handle OS.SysErr _ => (pause 50; ready (n - 1))
              fun stop () =
                ( Posix.Process.kill (Posix.Process.K_PROC pid, Posix.Signal.kill)
                ; ignore (Posix.Process.waitpid (Posix.Process.W_CHILD pid, [])) )
                handle OS.SysErr _ => ()
            in
              (ready 100; body port) handle OS.SysErr (msg, _) => Harness.check ("server reachable: " ^ msg) false;
              stop ()
            end
    end

  (* Is a fresh client answered? *)
  fun answered port =
    let
      val c = connect port
      val r = (Serve.sendAll c get; readAll c)
    in
      Socket.close c; has "<GET /next []" r andalso String.isSuffix "<EOF>" r
    end
    handle OS.SysErr _ => false

  fun serving () =
    ( Harness.section "serve"
    ; withServer NONE (fn port =>
        let
          val idle = connect port
          val partial = connect port
          val () = Serve.sendAll partial "GET /slow HTTP/1.1\r\nConnec"
        in
          Harness.check "idle and slow clients do not block another" (answered port);
          Serve.sendAll partial "tion: close\r\n\r\n";
          Harness.check "slow client is answered when it finishes"
            (has "<GET /slow []" (readAll partial));
          Serve.sendAll idle "GET /1 HTTP/1.1\r\n\r\nGET /2 HTTP/1.1\r\n\r\n";
          Harness.check "keep-alive with pipelining"
            (let val r = readUntil (has "<GET /2 []") idle
             in has "<GET /1 []" r andalso not (has "<TIMEOUT>" r) end);
          Socket.close idle; Socket.close partial
        end)
    ; withServer NONE (fn port =>
        let
          val c = connect port
          val () = Serve.sendAll c "GET /big HTTP/1.1\r\nConnection: close\r\n\r\n"
          val () = pause 200
        in
          Harness.check "client that does not read does not block another" (answered port);
          Harness.check "large response arrives whole"
            (let val r = readAll c
             in String.size r > 4000000 andalso String.isSuffix "xxx<EOF>" r end);
          Socket.close c
        end)
    ; withServer NONE (fn port =>
        let
          fun fetch target =
            let
              val c = connect port
              val r = (Serve.sendAll c ("GET " ^ target ^ " HTTP/1.1\r\nConnection: close\r\n\r\n")
                      ; readAll c)
            in Socket.close c; r end
          fun refused name target =
            let val r = fetch target
            in
              Harness.check (name ^ " in a route parameter: 500, nothing injected")
                (String.isPrefix "HTTP/1.1 500" r andalso not (has "Set-Cookie" r)
                 andalso occurrences "HTTP/1.1 " r = 1 andalso String.isSuffix "<EOF>" r)
            end
        in
          refused "CR LF" "/go/x%0d%0aSet-Cookie:%20a=b";
          refused "a second response" "/go/x%0D%0A%0D%0AHTTP%2F1.1%20200%20OK%0D%0ASet-Cookie:%20a=b";
          refused "LF" "/go/x%0aSet-Cookie:%20a=b";
          refused "CR" "/go/x%0dSet-Cookie:%20a=b";
          Harness.check "an ordinary route parameter is decoded into the header"
            (has "\r\nLocation: /u/a b\r\n" (fetch "/go/a%20b"));
          Harness.check "still serving after refused responses" (answered port)
        end)
    ; withServer NONE (fn port =>
        let
          val c = connect port
          val r = (Serve.sendAll c "GET /boom HTTP/1.1\r\n\r\n"; readAll c)
        in
          Socket.close c;
          Harness.check "app exception: 500, then close"
            (String.isPrefix "HTTP/1.1 500" r andalso String.isSuffix "<EOF>" r);
          Harness.check "still serving after an app exception" (answered port)
        end)
    ; withServer NONE (fn port =>
        let
          fun quit 0 = ()
            | quit n =
                let val c = connect port
                in
                  Serve.sendAll c "GET /big HTTP/1.1\r\n\r\nGET /big HTTP/1.1\r\n\r\n";
                  pause 20; Socket.close c; quit (n - 1)
                end
        in
          quit 5;
          Harness.check "still serving after clients left early" (answered port)
        end)
    ; withServer (SOME (MLton.Rlimit.RLim.castFromSysWord 0w16)) (fn port =>
        let
          (* clients that are answered, then stay connected *)
          fun stay _ =
            let val c = connect port
            in
              Serve.sendAll c "GET /stay HTTP/1.1\r\n\r\n";
              (c, readUntil (has "<GET /stay []") c)
            end
          val cs = List.tabulate (30, fn _ => connect port)
          val stayed = List.tabulate (30, stay)
        in
          Harness.check "out of file descriptors: every new client is answered"
            (List.all (has "<GET /stay []" o #2) stayed);
          Harness.check "still serving when out of file descriptors" (answered port);
          List.app Socket.close cs;
          List.app (Socket.close o #1) stayed
        end) )

  fun run () =
    ( contentLength (); chunked (); truncated (); failures (); injection ()
    ; bodiless (); listening (); serving () )
end
