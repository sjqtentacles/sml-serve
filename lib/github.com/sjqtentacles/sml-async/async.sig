(* async.sig

   The async monad: an `'a async` is a recipe for an asynchronous
   computation that, when run on a Scheduler, eventually produces an
   `'a` (or fails). It is the ergonomic, composable surface over Futures.

   Representation is continuation-passing: an `'a async` is a function that,
   given the scheduler and a continuation expecting an `'a result`, arranges
   to eventually call that continuation. This keeps composition cheap and
   avoids allocating a future per intermediate step.

   `infix >>=` is provided for chaining; open Async or use Async.>>= with a
   local `infix` declaration to get the operator. *)

signature ASYNC =
sig
  type 'a async

  (* --- Constructing --- *)

  val return    : 'a -> 'a async
  val fail      : exn -> 'a async

  (* Lift a thunk; any exception it raises becomes a failure. *)
  val delay     : (unit -> 'a) -> 'a async

  (* Suspend for `n` logical ticks, then continue. A negative `n` fails. *)
  val sleep     : int -> unit async

  (* --- Sequencing --- *)

  val bind      : 'a async -> ('a -> 'b async) -> 'b async
  val >>=       : 'a async * ('a -> 'b async) -> 'b async
  val andThen   : 'a async -> 'b async -> 'b async   (* discard first result *)
  val map       : ('a -> 'b) -> 'a async -> 'b async

  (* --- Error handling --- *)

  val mapError  : (exn -> exn) -> 'a async -> 'a async
  val recover   : 'a async -> (exn -> 'a async) -> 'a async

  (* --- Combining --- *)

  val both      : 'a async * 'b async -> ('a * 'b) async
  val all       : 'a async list -> 'a list async
  val race      : 'a async list -> 'a async

  (* --- Future interop --- *)

  (* Await a future. A pending one resumes on the future's own scheduler, which
     must be the one being driven; a resolved one works on any scheduler. *)
  val fromFuture: 'a Future.future -> 'a async
  val toFuture  : Scheduler.t -> 'a async -> 'a Future.future

  (* --- Running --- *)

  (* Start the computation on the scheduler, returning a future for its
     result. Does NOT drive the scheduler; call Scheduler.run yourself. *)
  val start     : Scheduler.t -> 'a async -> 'a Future.future

  (* Convenience: start on a fresh scheduler, run it until its result
     is known, and return that. Work still queued then (such as the losers of a
     `race`) is left unrun. Raises if the computation never resolves. *)
  val runToCompletion : 'a async -> 'a AsyncResult.result

  (* Drive an existing scheduler until the future resolves or the scheduler
     goes idle, whichever is first. NONE means it went idle first. Work still
     queued when the future resolves is left for a later run. *)
  val runUntilResolved : Scheduler.t -> 'a Future.future
                         -> 'a AsyncResult.result option

  (* --- The scheduler from inside a computation --- *)

  (* The logical time at the moment the computation reaches this point. *)
  val now       : Scheduler.time async

  (* Go to the back of the ready queue, letting other ready work run first.
     A chain built only from `return`/`bind`/`delay` never returns to the
     scheduler by itself; put a `yield` in a long loop so that other ready
     computations get a turn. The clock does not move while anything is
     ready, so a loop that must let timers fire has to `sleep` instead. *)
  val yield     : unit async

  (* Suspend until the clock reads the given time. A time that is not after
     the current one behaves as `sleep 0`. *)
  val sleepUntil : Scheduler.time -> unit async

  (* Build the computation only when it is run. A raise from the function
     becomes a failure. *)
  val suspend   : (unit -> 'a async) -> 'a async

  val fromResult : 'a AsyncResult.result -> 'a async

  (* Never fails: the outcome of the computation becomes its value. *)
  val attempt   : 'a async -> 'a AsyncResult.result async

  (* Adapt a callback API. The function is given the running scheduler and a
     callback to call, now or later, with the outcome. Only the first call of
     the callback counts. If the function raises before calling it, the
     computation fails with that exception. *)
  val fromCallback : (Scheduler.t -> ('a AsyncResult.result -> unit) -> unit)
                     -> 'a async

  (* --- More combinators --- *)

  (* map2 f (a, b) runs both concurrently, as `both` does. *)
  val map2      : ('a * 'b -> 'c) -> 'a async * 'b async -> 'c async

  (* Run a side effect on success and pass the value through. *)
  val tap       : ('a -> unit) -> 'a async -> 'a async

  (* Keep the outcome, drop the value. *)
  val void      : 'a async -> unit async

  (* finally a cleanup runs cleanup after a has resolved, whether a succeeded,
     failed or was cancelled, and then resolves as a did. If cleanup fails,
     its error replaces a's outcome. *)
  val finally   : 'a async -> unit async -> 'a async

  (* bracket acquire release use: if acquire succeeds with r, run `use r` and
     then `release r`, whatever `use r` did, with the rules of `finally`. If
     acquire fails, neither of the others runs. *)
  val bracket   : 'r async -> ('r -> unit async) -> ('r -> 'a async) -> 'a async

  (* Repeat the computation until it fails; the failure is the result. The
     body should sleep or yield: a body that never suspends and never fails
     loops without returning to the scheduler. *)
  val forever   : unit async -> 'a async

  (* One at a time, in list order; stops at the first failure. *)
  val sequence  : 'a async list -> 'a list async
  val traverse  : ('a -> 'b async) -> 'a list -> 'b list async

  (* Like traverse, but with up to n computations running at once. Results
     are in input order. At the first failure no further element is started
     and the result is that failure; computations already running go on, and
     their outcomes are dropped. Fails if n < 1. *)
  val parTraverse : int -> ('a -> 'b async) -> 'a list -> 'b list async

  (* All are started. First to succeed wins; if all fail, fails with the
     error of the one that resolved last. The empty list fails with Empty. *)
  val any       : 'a async list -> 'a async

  (* All are started; every outcome is collected, in input order. *)
  val allSettled : 'a async list -> 'a AsyncResult.result list async

  (* --- Time limits and retry --- *)

  exception Timeout

  (* timeout n a fails with Timeout if a has not resolved n ticks after it
     was started. When a resolves first the timer is cancelled, so it does
     not hold the clock. When the limit passes first, a is not stopped (it
     has no way to be): it runs on and its outcome is dropped. Use timeoutC
     to stop it. A negative n fails as `sleep` does. *)
  val timeout   : int -> 'a async -> 'a async

  (* SOME on success, NONE on Timeout (also a Timeout that a itself produced);
     any other failure is passed on. *)
  val timeoutOpt : int -> 'a async -> 'a option async

  (* Like timeout with an absolute time. If that time has already passed, a
     still wins if it resolves without suspending. *)
  val deadline  : Scheduler.time -> 'a async -> 'a async

  (* Run the computation made by the function up to `attempts` times, until
     one succeeds. After failed attempt i (counting from 1), if attempts
     remain, sleep `delay i` ticks and try again. The result is the first
     success or the last failure. Fails if attempts < 1; a raise from the
     function counts as a failed attempt; a raise from `delay`, or a negative
     delay, ends the retry with that error. *)
  val retry     : { attempts : int, delay : int -> int }
                  -> (unit -> 'a async) -> 'a async

  (* Delay functions for retry. fixed d waits d ticks every time.
     exponential {base, factor, max} i is min (max, base * factor^(i-1)),
     computed without overflow; it raises Fail unless base >= 0, factor >= 1
     and max >= 0. Jitter is the caller's business: wrap either in a function
     that adds a value from a seeded generator. *)
  val fixed       : int -> int -> int
  val exponential : { base : int, factor : int, max : int } -> int -> int

  (* --- Cancellation ---

     A computation that can be cancelled is a function from a Cancel.token to
     an async. Nothing is implicit: the token reaches a primitive only by
     being passed to it, so the plain operations above behave exactly as they
     always did. A cancelled operation resolves with Error Cancel.Cancelled,
     on a later scheduler step (never inside the call of Cancel.cancel), so
     `recover`, `finally` and `bracket` see it like any other failure. That
     holds whatever the computations given to an operation do: one that takes
     no notice of its token runs on, and its outcome is dropped.
     Every operation below fails with Cancelled at once, without starting
     anything, when it is run with a token that is already cancelled. *)

  type 'a cancellable = Cancel.token -> 'a async

  (* Apply to the token and start. Adds nothing of its own: it is up to the
     computation to answer a cancel. *)
  val startWith : Scheduler.t -> Cancel.token -> 'a cancellable
                  -> 'a Future.future

  (* Succeeds if the token is live, fails with Cancelled otherwise. *)
  val checkCancel : unit cancellable

  (* Sleeps that cancel their timer, so an abandoned sleep does not hold the
     clock. *)
  val sleepC      : int -> unit cancellable
  val sleepUntilC : Scheduler.time -> unit cancellable

  (* fromCallback for an operation that can be abandoned: the function
     returns the action that abandons it, which is called (once) if the token
     is cancelled while the operation is outstanding. An exception raised by
     that action is discarded: the result is Cancelled all the same. *)
  val fromCallbackC : (Scheduler.t -> ('a AsyncResult.result -> unit)
                       -> (unit -> unit)) -> 'a cancellable

  (* Make any async abandonable: on cancellation the result is Cancelled and
     the async's own outcome is dropped. The async itself is not stopped. *)
  val cancellable : 'a async -> 'a cancellable

  (* Shield a computation: it is run with a fresh token that nobody cancels.
     So a cancel has no effect on it, and as a branch of an operation below it
     runs to its end even after that operation has answered. *)
  val uncancellable : 'a cancellable -> 'a cancellable

  (* The combinators below give each branch its own token, cancelled when the
     outer token is. They do not wait for a cancelled branch to wind down: on a
     cancel of the outer token they answer Cancelled themselves. *)

  (* First to resolve wins; the others are cancelled. *)
  val raceC     : 'a cancellable list -> 'a cancellable

  (* First to succeed wins and the others are cancelled; if all fail, fails
     with the error of the one that resolved last. *)
  val anyC      : 'a cancellable list -> 'a cancellable

  (* As both/all; the first failure cancels the other branches. *)
  val bothC     : 'a cancellable * 'b cancellable -> ('a * 'b) cancellable
  val allC      : 'a cancellable list -> 'a list cancellable

  (* As timeout/deadline; when the limit passes the computation is cancelled. *)
  val timeoutC  : int -> 'a cancellable -> 'a cancellable
  val deadlineC : Scheduler.time -> 'a cancellable -> 'a cancellable

  (* As retry, with cancellable waits. Every attempt gets the token itself.
     Once it is cancelled the result is Cancelled and no new attempt starts. *)
  val retryC    : { attempts : int, delay : int -> int }
                  -> (unit -> 'a cancellable) -> 'a cancellable
end
