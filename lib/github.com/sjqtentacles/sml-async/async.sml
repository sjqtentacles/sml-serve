(* async.sml

   Implementation of ASYNC.

   An `'a async` is `Scheduler.t -> ('a result -> unit) -> unit`: given the
   engine and a continuation, it arranges for the continuation to be called
   with the eventual result. Combinators thread the scheduler through and
   compose continuations.

   `both`, `all`, and `race` are defined by reusing the Future combinators:
   we run each sub-computation into a future and combine those. *)

structure Async :> ASYNC =
struct
  structure R = AsyncResult
  structure F = Future

  type 'a async = Scheduler.t -> ('a R.result -> unit) -> unit

  fun return x = fn _ => fn k => k (R.ok x)
  fun fail e = fn _ => fn k => k (R.error e)

  fun delay thunk = fn _ => fn k => k (R.capture thunk)

  fun bind (a : 'a async) (g : 'a -> 'b async) : 'b async =
    fn s => fn k =>
      a s (fn r =>
            case r of
                R.Error e => k (R.error e)
              | R.Ok x =>
                  (case R.capture (fn () => g x) of
                       R.Error e => k (R.error e)
                     | R.Ok next => next s k))

  fun op >>= (a, g) = bind a g

  fun map g a = bind a (fn x => return (g x))

  fun andThen a b = bind a (fn _ => b)

  fun mapError g (a : 'a async) : 'a async =
    fn s => fn k =>
      a s (fn r =>
            case r of
                R.Ok x => k (R.ok x)
              | R.Error e =>
                  (case R.capture (fn () => g e) of
                       R.Ok e2 => k (R.error e2)
                     | R.Error e2 => k (R.error e2)))

  fun recover (a : 'a async) (h : exn -> 'a async) : 'a async =
    fn s => fn k =>
      a s (fn r =>
            case r of
                R.Ok x => k (R.ok x)
              | R.Error e =>
                  (case R.capture (fn () => h e) of
                       R.Error e2 => k (R.error e2)
                     | R.Ok next => next s k))

  (* `after` never runs its action itself, so only its own refusal (a negative
     delay) is captured here, not anything `k` raises. *)
  fun sleep n = fn s => fn k =>
    case R.capture (fn () => Scheduler.after s n (fn () => k (R.ok ()))) of
        R.Ok _ => ()
      | R.Error e => k (R.error e)

  fun fromFuture (fut : 'a F.future) : 'a async =
    fn s => fn k =>
      case F.peek fut of
          SOME r => Scheduler.soon s (fn () => k r)
        | NONE => F.onComplete fut k

  (* Run an async into a fresh future on the given scheduler. *)
  fun start s (a : 'a async) : 'a F.future =
    let
      val (p, fut) = F.promise s
    in
      a s (fn r => F.complete p r);
      fut
    end

  fun toFuture s a = start s a

  fun both (a, b) =
    fn s => fn k =>
      let
        val fa = start s a
        val fb = start s b
      in
        F.onComplete (F.both (fa, fb)) k
      end

  fun all (xs : 'a async list) : 'a list async =
    fn s => fn k =>
      (case xs of
           [] => k (R.ok [])
         | _ =>
             let val futs = List.map (fn a => start s a) xs
             in F.onComplete (F.all futs) k end)

  fun race (xs : 'a async list) : 'a async =
    fn s => fn k =>
      (case xs of
           [] => k (R.error Empty)
         | _ =>
             let val futs = List.map (fn a => start s a) xs
             in F.onComplete (F.race futs) k end)

  fun runToCompletion (a : 'a async) : 'a R.result =
    let
      val s = Scheduler.new ()
      val fut = start s a
      fun drive () =
        if F.isResolved fut orelse Scheduler.runSteps s 1 = 0 then ()
        else drive ()
      val () = drive ()
    in
      case F.peek fut of
          SOME r => r
        | NONE => raise Fail "Async.runToCompletion: computation never resolved"
    end

  fun runUntilResolved s (fut : 'a F.future) : 'a R.result option =
    let
      fun drive () =
        if F.isResolved fut orelse Scheduler.runSteps s 1 = 0 then ()
        else drive ()
    in
      drive ();
      F.peek fut
    end

  (* ---- the scheduler from inside a computation ---- *)

  val now : Scheduler.time async = fn s => fn k => k (R.ok (Scheduler.now s))

  val yield : unit async =
    fn s => fn k => Scheduler.soon s (fn () => k (R.ok ()))

  (* The later of t and the current time. *)
  fun notBefore s t =
    if Scheduler.timeLess (t, Scheduler.now s) then Scheduler.now s else t

  fun sleepUntil t : unit async =
    fn s => fn k =>
      (Scheduler.at s (notBefore s t) (fn () => k (R.ok ())); ())

  fun suspend (mk : unit -> 'a async) : 'a async =
    fn s => fn k =>
      case R.capture mk of
          R.Ok a => a s k
        | R.Error e => k (R.error e)

  fun fromResult (r : 'a R.result) : 'a async = fn _ => fn k => k r

  fun attempt (a : 'a async) : 'a R.result async =
    fn s => fn k => a s (fn r => k (R.ok r))

  (* While the registration function is still running, a call of the callback
     is only recorded; the continuation runs after registration returns. That
     way an exception raised by the continuation is never mistaken for a
     failure of the registration. *)
  fun fromCallback register : 'a async =
    fn s => fn k =>
      let
        val state = ref 0   (* 0 registering, 1 waiting, 2 done *)
        val early : 'a R.result option ref = ref NONE
        fun cb r =
          case !state of
              0 => (case !early of NONE => early := SOME r | SOME _ => ())
            | 1 => (state := 2; k r)
            | _ => ()
        val reg = R.capture (fn () => register s cb)
      in
        case (!early, reg) of
            (SOME r, _) => (state := 2; k r)
          | (NONE, R.Error e) => (state := 2; k (R.error e))
          | (NONE, R.Ok ()) => state := 1
      end

  (* ---- more combinators ---- *)

  fun map2 g (a, b) = map g (both (a, b))

  fun tap g a = map (fn x => (g x; x)) a

  fun finally (a : 'a async) (cleanup : unit async) : 'a async =
    fn s => fn k =>
      a s (fn r =>
            cleanup s (fn R.Ok () => k r
                        | R.Error e => k (R.error e)))

  fun bracket (acquire : 'r async) release (use : 'r -> 'a async) : 'a async =
    bind acquire
      (fn r => finally (suspend (fn () => use r)) (suspend (fn () => release r)))

  fun forever (a : unit async) : 'a async =
    fn s => fn k =>
      let
        fun loop () =
          a s (fn R.Ok () => loop ()
                | R.Error e => k (R.error e))
      in
        loop ()
      end

  fun traverse (g : 'a -> 'b async) (xs : 'a list) : 'b list async =
    fn s => fn k =>
      let
        fun go (acc, []) = k (R.ok (List.rev acc))
          | go (acc, x :: rest) =
              (case R.capture (fn () => g x) of
                   R.Error e => k (R.error e)
                 | R.Ok a =>
                     a s (fn R.Ok y => go (y :: acc, rest)
                           | R.Error e => k (R.error e)))
      in
        go ([], xs)
      end

  fun sequence xs = traverse (fn a => a) xs

  fun slotsToList (slots : 'a option array) =
    Array.foldr (fn (SOME v, acc) => v :: acc | (NONE, acc) => acc) [] slots

  fun parTraverse limit (g : 'a -> 'b async) (xs : 'a list) : 'b list async =
    fn s => fn k =>
      if limit < 1
      then k (R.error (Fail "Async.parTraverse: limit must be positive"))
      else
        let
          val total = List.length xs
          val slots : 'b option array = Array.array (total, NONE)
          val items = ref xs
          val next = ref 0
          val filled = ref 0
          val finished = ref false

          (* Start the next element, if any. When it resolves it starts the
             one after, so each of the `limit` chains runs one at a time. *)
          fun launch () =
            if !finished then ()
            else
              case !items of
                  [] => ()
                | x :: rest =>
                    let val i = !next
                    in
                      items := rest;
                      next := i + 1;
                      suspend (fn () => g x) s (fn r => settle (i, r))
                    end
          and settle (i, r) =
            if !finished then ()
            else
              case r of
                  R.Error e => (finished := true; items := []; k (R.error e))
                | R.Ok v =>
                    ( Array.update (slots, i, SOME v)
                    ; filled := !filled + 1
                    ; if !filled = total
                      then (finished := true; k (R.ok (slotsToList slots)))
                      else launch () )
          fun spawn j =
            if j >= limit orelse !finished orelse List.null (!items) then ()
            else (launch (); spawn (j + 1))
        in
          if total = 0 then k (R.ok []) else spawn 0
        end

  fun any (xs : 'a async list) : 'a async =
    fn s => fn k =>
      (case xs of
           [] => k (R.error Empty)
         | _ => F.onComplete (F.any (List.map (fn a => start s a) xs)) k)

  fun allSettled (xs : 'a async list) : 'a R.result list async =
    fn s => fn k =>
      (case xs of
           [] => k (R.ok [])
         | _ =>
             F.onComplete
               (F.allSettledOn s (List.map (fn a => start s a) xs)) k)

  (* ---- cancellation ---- *)

  structure C = Cancel

  type 'a cancellable = C.token -> 'a async

  exception Timeout

  (* Apply a cancellable to its token when run; a raise becomes a failure. *)
  fun applyC (c : 'a cancellable) tok : 'a async = suspend (fn () => c tok)

  fun startWith s tok (c : 'a cancellable) = start s (applyC c tok)

  val checkCancel : unit cancellable =
    fn tok => fn _ => fn k =>
      if C.isCancelled tok then k (R.error C.Cancelled) else k (R.ok ())

  fun fromCallbackC register : 'a cancellable =
    fn tok => fn s => fn k =>
      if C.isCancelled tok then k (R.error C.Cancelled)
      else
        let
          val state = ref 0   (* 0 registering, 1 waiting, 2 done *)
          val early : 'a R.result option ref = ref NONE
          val sub : C.subscription option ref = ref NONE
          fun unsub () =
            case !sub of SOME x => (sub := NONE; C.unsubscribe x) | NONE => ()
          fun cb r =
            case !state of
                0 => (case !early of NONE => early := SOME r | SOME _ => ())
              | 1 => (state := 2; unsub (); k r)
              | _ => ()
          val reg = R.capture (fn () => register s cb)
        in
          case (!early, reg) of
              (SOME r, _) => (state := 2; k r)
            | (NONE, R.Error e) => (state := 2; k (R.error e))
            | (NONE, R.Ok abort) =>
                ( state := 1
                ; sub := SOME (C.subscribe tok (fn () =>
                    if !state = 1
                    then ( state := 2
                         ; sub := NONE
                         ; abort () handle _ => ()
                         ; Scheduler.soon s (fn () => k (R.error C.Cancelled)) )
                    else ())) )
        end

  fun sleepC n : unit cancellable =
    fromCallbackC (fn s => fn cb =>
      let val timer = Scheduler.after s n (fn () => cb (R.ok ()))
      in fn () => Scheduler.cancel timer end)

  fun sleepUntilC t : unit cancellable =
    fromCallbackC (fn s => fn cb =>
      let val timer = Scheduler.at s (notBefore s t) (fn () => cb (R.ok ()))
      in fn () => Scheduler.cancel timer end)

  fun cancellable (a : 'a async) : 'a cancellable =
    fn tok => fn s => fn k =>
      if C.isCancelled tok then k (R.error C.Cancelled)
      else
        let
          val finished = ref false
          val sub = C.subscribe tok (fn () =>
            if !finished then ()
            else ( finished := true
                 ; Scheduler.soon s (fn () => k (R.error C.Cancelled)) ))
        in
          a s (fn r => if !finished then ()
                       else (finished := true; C.unsubscribe sub; k r))
        end

  fun uncancellable (c : 'a cancellable) : 'a cancellable =
    fn _ => fn s => fn k => applyC c (C.new ()) s k

  (* What a combinator does when its outer token is cancelled: cancel the
     branches, whose outcomes no longer count, and answer on a later step. *)
  fun answerCancel (s, finished, k, cancelBranches) () =
    if !finished then ()
    else ( finished := true
         ; cancelBranches ()
         ; Scheduler.soon s (fn () => k (R.error C.Cancelled)) )

  (* Start every branch under its own token and report each outcome, in
     resolution order, to `each`, together with two controls: `release` ends
     the link to the outer token, `cancelOthers i` also cancels every branch
     but the i-th. *)
  fun fanOut (tok, s, finished, k, cs : 'a cancellable list,
              each : { release : unit -> unit, cancelOthers : int -> unit }
                     -> int * 'a R.result -> unit) =
    let
      val toks = Vector.fromList (List.map (fn _ => C.new ()) cs)
      val sub = C.subscribe tok
        (answerCancel (s, finished, k, fn () => Vector.app C.cancel toks))
      fun release () = C.unsubscribe sub
      fun cancelOthers i =
        ( C.unsubscribe sub
        ; Vector.appi (fn (j, t) => if j = i then () else C.cancel t) toks )
      val ctl = { release = release, cancelOthers = cancelOthers }
      fun go (_, []) = ()
        | go (i, c :: rest) =
            ( F.onComplete (start s (applyC c (Vector.sub (toks, i))))
                           (fn r => each ctl (i, r))
            ; go (i + 1, rest) )
    in
      go (0, cs)
    end

  fun raceC (cs : 'a cancellable list) : 'a cancellable =
    fn tok => fn s => fn k =>
      if C.isCancelled tok then k (R.error C.Cancelled)
      else
        case cs of
            [] => k (R.error Empty)
          | _ =>
              let
                val finished = ref false
              in
                fanOut (tok, s, finished, k, cs, fn { cancelOthers, ... } => fn (i, r) =>
                  if !finished then ()
                  else (finished := true; cancelOthers i; k r))
              end

  fun anyC (cs : 'a cancellable list) : 'a cancellable =
    fn tok => fn s => fn k =>
      if C.isCancelled tok then k (R.error C.Cancelled)
      else
        case cs of
            [] => k (R.error Empty)
          | _ =>
              let
                val finished = ref false
                val remaining = ref (List.length cs)
              in
                fanOut (tok, s, finished, k, cs, fn { cancelOthers, release } => fn (i, r) =>
                  if !finished then ()
                  else
                    ( remaining := !remaining - 1
                    ; case r of
                          R.Ok _ => (finished := true; cancelOthers i; k r)
                        | R.Error _ =>
                            if !remaining = 0
                            then (finished := true; release (); k r)
                            else () ))
              end

  fun allC (cs : 'a cancellable list) : 'a list cancellable =
    fn tok => fn s => fn k =>
      if C.isCancelled tok then k (R.error C.Cancelled)
      else
        case cs of
            [] => k (R.ok [])
          | _ =>
              let
                val n = List.length cs
                val slots : 'a option array = Array.array (n, NONE)
                val remaining = ref n
                val finished = ref false
              in
                fanOut (tok, s, finished, k, cs, fn { cancelOthers, release } => fn (i, r) =>
                  if !finished then ()
                  else
                    case r of
                        R.Error e =>
                          (finished := true; cancelOthers i; k (R.error e))
                      | R.Ok v =>
                          ( Array.update (slots, i, SOME v)
                          ; remaining := !remaining - 1
                          ; if !remaining = 0
                            then ( finished := true
                                 ; release ()
                                 ; k (R.ok (slotsToList slots)) )
                            else () ))
              end

  fun bothC (ca : 'a cancellable, cb : 'b cancellable) : ('a * 'b) cancellable =
    fn tok => fn s => fn k =>
      if C.isCancelled tok then k (R.error C.Cancelled)
      else
        let
          val ta = C.new ()
          val tb = C.new ()
          val slotA : 'a option ref = ref NONE
          val slotB : 'b option ref = ref NONE
          val finished = ref false
          val sub = C.subscribe tok
            (answerCancel (s, finished, k,
                           fn () => (C.cancel ta; C.cancel tb)))
          fun fail (other, e) =
            if !finished then ()
            else ( finished := true
                 ; C.unsubscribe sub
                 ; C.cancel other
                 ; k (R.error e) )
          fun tryFinish () =
            case (!slotA, !slotB) of
                (SOME a, SOME b) =>
                  if !finished then ()
                  else (finished := true; C.unsubscribe sub; k (R.ok (a, b)))
              | _ => ()
          val fa = start s (applyC ca ta)
          val fb = start s (applyC cb tb)
        in
          F.onComplete fa (fn R.Ok a => (slotA := SOME a; tryFinish ())
                            | R.Error e => fail (tb, e));
          F.onComplete fb (fn R.Ok b => (slotB := SOME b; tryFinish ())
                            | R.Error e => fail (ta, e))
        end

  (* ---- time limits and retry ---- *)

  (* Run c under a timer made by setTimer. The timer is set first, so a
     refusal (a negative delay) fails before anything is started. *)
  fun limitC (setTimer : Scheduler.t -> (unit -> unit) -> Scheduler.timer)
             (c : 'a cancellable) : 'a cancellable =
    fn tok => fn s => fn k =>
      if C.isCancelled tok then k (R.error C.Cancelled)
      else
        let
          val inner = C.new ()
          val finished = ref false
          val sub : C.subscription option ref = ref NONE
          fun unsub () =
            case !sub of SOME x => (sub := NONE; C.unsubscribe x) | NONE => ()
          fun expire () =
            if !finished then ()
            else ( finished := true
                 ; unsub ()
                 ; C.cancel inner
                 ; k (R.error Timeout) )
        in
          case R.capture (fn () => setTimer s expire) of
              R.Error e => k (R.error e)
            | R.Ok timer =>
                ( sub := SOME (C.subscribe tok
                    (answerCancel (s, finished, k,
                       fn () => (Scheduler.cancel timer; C.cancel inner))))
                ; applyC c inner s
                    (fn r => if !finished then ()
                             else ( finished := true
                                  ; unsub ()
                                  ; Scheduler.cancel timer
                                  ; k r )) )
        end

  fun timeoutC n c = limitC (fn s => fn f => Scheduler.after s n f) c

  fun deadlineC t c =
    limitC (fn s => fn f => Scheduler.at s (notBefore s t) f) c

  fun timeout n (a : 'a async) : 'a async =
    fn s => fn k => timeoutC n (fn _ => a) (C.new ()) s k

  fun deadline t (a : 'a async) : 'a async =
    fn s => fn k => deadlineC t (fn _ => a) (C.new ()) s k

  fun timeoutOpt n (a : 'a async) : 'a option async =
    fn s => fn k =>
      timeout n a s (fn R.Ok x => k (R.ok (SOME x))
                      | R.Error Timeout => k (R.ok NONE)
                      | R.Error e => k (R.error e))

  (* `tok` only reaches the attempts and the waits; answering a cancel of it
     is left to retryC, which wraps this. *)
  fun tryAgain { attempts, delay } (mk : unit -> 'a cancellable) tok : 'a async =
    fn s => fn k =>
      if attempts < 1
      then k (R.error (Fail "Async.retry: attempts must be positive"))
      else
        let
          fun go i =
            suspend (fn () => mk () tok) s
              (fn r =>
                case r of
                    R.Ok _ => k r
                  | R.Error _ =>
                      if i >= attempts then k r
                      else
                        case R.capture (fn () => delay i) of
                            R.Error e => k (R.error e)
                          | R.Ok d =>
                              (* on a cancelled token this wait fails at once,
                                 so no further attempt starts *)
                              sleepC d tok s
                                (fn R.Ok () => go (i + 1)
                                  | R.Error e => k (R.error e)))
        in
          go 1
        end

  fun retryC policy (mk : unit -> 'a cancellable) : 'a cancellable =
    fn tok => cancellable (tryAgain policy mk tok) tok

  fun retry policy (mk : unit -> 'a async) : 'a async =
    fn s => fn k => tryAgain policy (fn () => fn _ => mk ()) (C.new ()) s k

  fun fixed (d : int) (_ : int) = d

  fun exponential { base, factor, max } i =
    if base < 0 orelse factor < 1 orelse max < 0
    then raise Fail "Async.exponential: need base >= 0, factor >= 1, max >= 0"
    else if factor = 1 orelse base = 0 then Int.min (base, max)
    else
      let
        val limit = IntInf.fromInt max
        val f = IntInf.fromInt factor
        (* v grows at least twofold per step, so this stops within about
           log2 max steps however large i is. *)
        fun grow (v : IntInf.int, j) =
          if j >= i orelse v >= limit then v else grow (v * f, j + 1)
        val v = grow (IntInf.fromInt base, 1)
      in
        if v >= limit then max else IntInf.toInt v
      end

  fun void a = map (fn _ => ()) a
end
