(* scheduler.sig

   The scheduler is the engine that drives all async work. It owns:

     - a FIFO ready-queue of `unit -> unit` thunks to run as soon as possible;
     - a set of timers, each scheduled at a logical time, ordered so the
       earliest fires first (ties broken by insertion order for determinism);
       with many timers pending, setting one costs O(log n);
     - a logical clock (an abstract, monotonic time) that only ever advances
       when the ready-queue is empty and a timer needs to fire.

   There is deliberately no wall-clock time and no OS I/O: time is a pure,
   logical quantity, which makes every program built on top fully
   deterministic and reproducible. *)

signature SCHEDULER =
sig
  type t

  (* A logical instant. Larger is later. The clock is unbounded, whatever the
     compiler's default int; timeToInt raises Overflow if the time does not
     fit that int, timeToLarge never does. *)
  eqtype time
  val zeroTime : time
  val timeToLarge : time -> IntInf.int
  val timeFromLarge : IntInf.int -> time
  val timeToInt : time -> int
  val timeFromInt : int -> time
  val timeLess : time * time -> bool
  val timeAdd : time * int -> time

  (* A handle to a scheduled timer, so it can be cancelled before it fires. *)
  type timer

  val new : unit -> t

  (* Current logical time. Starts at zeroTime, advances monotonically. *)
  val now : t -> time

  (* Enqueue a thunk to run as soon as possible, after already-ready work. *)
  val soon : t -> (unit -> unit) -> unit

  (* Run a thunk at an absolute logical time (>= now). Returns a cancel handle. *)
  val at : t -> time -> (unit -> unit) -> timer

  (* Run a thunk after `delay` ticks from now (delay >= 0). *)
  val after : t -> int -> (unit -> unit) -> timer

  (* Cancel a timer if it has not yet fired. Idempotent. *)
  val cancel : timer -> unit

  (* Are there no ready thunks and no pending timers? *)
  val isIdle : t -> bool

  (* Run until idle: drain ready thunks, advancing the clock to the next
     timer whenever the ready-queue empties, until nothing remains. *)
  val run : t -> unit

  (* Run at most `steps` ready-thunk executions (advancing the clock as
     needed between them). Returns the number of steps actually performed.
     Useful for stepping through execution in tests. *)
  val runSteps : t -> int -> int

  (* --- Time arithmetic --- *)

  val timeCompare : time * time -> order

  (* timeDiff (a, b) is a - b in ticks. Raises Overflow if that does not fit
     the default int. *)
  val timeDiff : time * time -> int

  (* --- Inspection (for tests and for an outer driver) --- *)

  (* Fire time of the earliest timer that is still pending, if any. *)
  val nextTimerTime : t -> time option

  (* Number of timers that are set and neither fired nor cancelled. A periodic
     timer counts as one. Linear in the number of timers held. *)
  val pendingTimers : t -> int

  (* Number of thunks on the ready queue. Linear in that number. *)
  val readyCount : t -> int

  (* --- Driving the clock from outside --- *)

  (* runUntil s t runs ready work and every timer due at or before t, in the
     usual order, and then sets the clock to t. Timers due after t stay
     pending. If t is before `now s`, only ready work runs and the clock is left
     alone; if t is `now s`, timers due now fire as well. Like `run`, it does not return while the ready queue keeps
     refilling itself. *)
  val runUntil : t -> time -> unit

  (* advanceBy s n is runUntil s (now s + n). Raises Fail if n < 0. *)
  val advanceBy : t -> int -> unit

  (* --- Periodic timers --- *)

  (* every s n f calls f at now + n, now + 2n, ... until the returned timer is
     cancelled; no call of f starts after the cancel. The next tick is armed
     before f runs, so a tick whose f raises does not stop the timer. Raises
     Fail if n < 1. A scheduler holding a periodic timer is never idle, so
     cancel it, or drive with runUntil/runSteps, rather than `run`. *)
  val every : t -> int -> (unit -> unit) -> timer

  (* --- Exceptions raised by thunks --- *)

  (* By default an exception raised by a ready thunk or a timer action leaves
     `run`/`runSteps`/`runUntil` (the thunk is already dequeued, so the
     scheduler can be run again). After setExnHandler s h, such an exception
     is passed to h instead and the run goes on. An exception raised by h
     itself is not caught. clearExnHandler restores the default.

     Each call of run, runSteps, runUntil or advanceBy looks for a handler when
     it starts: one that had none then lets exceptions out, even if a thunk it
     runs sets a handler. During a call that started with one, replacing or
     clearing the handler takes effect at once. *)
  val setExnHandler   : t -> (exn -> unit) -> unit
  val clearExnHandler : t -> unit
end
