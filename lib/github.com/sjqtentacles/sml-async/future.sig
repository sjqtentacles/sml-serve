(* future.sig

   A future is a write-once placeholder for a value that becomes available
   later. A promise is the write capability for a future: you hand out the
   future to consumers and keep the promise to fulfil it.

   Every future carries an `'a AsyncResult.result`, so it represents either
   eventual success or eventual failure.

   Callbacks registered on a future are never invoked synchronously at
   registration or resolution time; they are scheduled via the owning
   Scheduler. This keeps evaluation order deterministic and stack-safe. *)

signature FUTURE =
sig
  type 'a future
  type 'a promise

  (* --- Creating --- *)

  (* A fresh unresolved promise/future pair bound to a scheduler. *)
  val promise   : Scheduler.t -> 'a promise * 'a future

  (* Already-resolved futures. *)
  val resolved  : Scheduler.t -> 'a -> 'a future
  val failed    : Scheduler.t -> exn -> 'a future
  val fromResult: Scheduler.t -> 'a AsyncResult.result -> 'a future

  (* --- Fulfilling a promise (write-once; second write raises) --- *)

  val fulfil    : 'a promise -> 'a -> unit
  val reject    : 'a promise -> exn -> unit
  val complete  : 'a promise -> 'a AsyncResult.result -> unit

  (* --- Inspecting --- *)

  val isResolved: 'a future -> bool
  val peek      : 'a future -> 'a AsyncResult.result option
  val scheduler : 'a future -> Scheduler.t

  (* Register a callback to run (via the scheduler) once resolved.
     If already resolved, the callback is scheduled soon. *)
  val onComplete: 'a future -> ('a AsyncResult.result -> unit) -> unit

  (* --- Transforming --- *)

  (* map/bind only fire on success; an upstream Error propagates unchanged.
     If the function given to map, bind or mapError raises, the derived future
     fails with that exception. *)
  val map       : ('a -> 'b) -> 'a future -> 'b future
  val bind      : 'a future -> ('a -> 'b future) -> 'b future
  val mapError  : (exn -> exn) -> 'a future -> 'a future

  (* Recover from failure by mapping any Error into a fresh future. *)
  val recover   : 'a future -> (exn -> 'a future) -> 'a future

  (* --- Combining --- *)

  (* Succeeds with both values; fails as soon as either side fails. *)
  val both      : 'a future * 'b future -> ('a * 'b) future

  (* Wait for all; succeeds with all values in order, or fails with the
     first error (by resolution order). The result lives on the first
     future's scheduler, so an empty list has none and raises Fail; use
     allOn when the list may be empty. *)
  val all       : 'a future list -> 'a list future

  (* First future to resolve (success OR failure) wins. Requires a
     non-empty list; raises Empty otherwise. Needs a scheduler, taken from
     the first future. *)
  val race      : 'a future list -> 'a future

  (* --- More combinators --- *)

  (* Like `all`, but the result lives on the given scheduler, so the empty
     list is allowed and resolves with []. *)
  val allOn     : Scheduler.t -> 'a future list -> 'a list future

  (* Wait for every future and collect each outcome, in input order. Never
     fails. allSettled takes its scheduler from the first future and raises
     Empty on the empty list; allSettledOn resolves with [] for it. *)
  val allSettled   : 'a future list -> 'a AsyncResult.result list future
  val allSettledOn : Scheduler.t -> 'a future list
                     -> 'a AsyncResult.result list future

  (* First future to succeed wins. If every one fails, fails with the error
     of the one that resolved last. Raises Empty on the empty list. *)
  val any       : 'a future list -> 'a future

  (* Combine two successes with a function; fails as `both` does, or with
     whatever the function raises. *)
  val map2      : ('a * 'b -> 'c) -> 'a future * 'b future -> 'c future

  (* Run a side effect on success and pass the value through. If the effect
     raises, the derived future fails with that exception. *)
  val tap       : ('a -> unit) -> 'a future -> 'a future

  (* Keep the outcome, drop the value. *)
  val void      : 'a future -> unit future
end
