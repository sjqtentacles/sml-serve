(* scheduler.sml

   Implementation of SCHEDULER.

   Data structures:

     - ready: a queue of thunks held as a pair of lists (front, back) so
       enqueue is O(1) on `back` and dequeue is amortised O(1) from `front`.
     - timers: a list kept sorted by (time, seq), where `seq` is a global
       insertion counter that makes ordering total and deterministic even
       when two timers share a logical time. For a handful of timers, or for
       timers set in descending order, nothing beats this list.
     - far timers: inserting into the list walks past every earlier timer. So
       one insertion in every `samplePeriod` is limited to `maxWalk` steps; if
       it gets that far, the timers from there on move to a binary min-heap on
       the same key. Until the heap has drained again every insertion is
       limited: a timer whose place is within the first `maxWalk` of the list
       goes there, any other goes into the heap. Every timer in the list
       precedes every timer in the heap, which is popped once the list is
       empty. (Williams, "Algorithm 232: Heapsort", CACM 7(6), 1964; Floyd,
       "Algorithm 245: Treesort 3", CACM 7(12), 1964 for the bottom-up
       rebuild.)
     - cancellation only sets a flag. A cancelled timer is skipped when it
       comes up; the heap also drops its cancelled timers whenever its array
       is full, before deciding whether to grow it.

   Determinism guarantees:
     - thunks enqueued with `soon` run in FIFO order;
     - timers at the same logical time fire in the order they were created;
     - the clock only advances when there is no ready work, and only to the
       time of the earliest pending timer (or, under `runUntil`, to the time
       asked for once no earlier timer remains). *)

structure Scheduler :> SCHEDULER =
struct
  type time = IntInf.int
  val zeroTime : time = 0
  fun timeToLarge (t : time) = t
  fun timeFromLarge (n : IntInf.int) : time = n
  fun timeToInt (t : time) = IntInf.toInt t
  fun timeFromInt n : time = IntInf.fromInt n
  fun timeLess (a : time, b : time) = a < b
  fun timeAdd (t : time, d) : time = t + IntInf.fromInt d
  fun timeCompare (a : time, b : time) = IntInf.compare (a, b)
  fun timeDiff (a : time, b : time) = IntInf.toInt (a - b)

  (* A timer carries its fire time, an insertion sequence number (for stable
     ordering), and the action. `cancelled` lets us cancel in O(1) and simply
     skip it when popped; the ticks of a periodic timer share one. *)
  type timer = { time : time
               , seq : int
               , action : unit -> unit
               , cancelled : bool ref }

  (* What most schedulers never need: the heap of far timers (slots
     0 .. size-1 of the array) and the exception handler. A heap slot holds a
     one-element list, or [] if it is vacant. (Lists rather than timers,
     because every timer costs 24 bytes more under MLton 20241230 once timers
     are stored directly in an array as well as in lists.) *)
  type extra = { heap : timer list array ref
               , size : int ref
               , handler : (exn -> unit) option ref }

  (* While the heap is empty, `nearUntil` is the sequence number of the next
     insertion to limit, and positive. While the heap is in use it is 0. *)
  type t = { clock : time ref
           , front : (unit -> unit) list ref
           , back  : (unit -> unit) list ref
           , timers : timer list ref      (* sorted ascending by (time, seq) *)
           , nextSeq : int ref
           , nearUntil : int ref
           , extra : extra option ref }   (* NONE until first needed *)

  val maxWalk = 16

  (* Odd, so that in a program that sets two kinds of timer in turn both kinds
     get looked at. *)
  val samplePeriod = 127

  fun new () : t =
    { clock = ref zeroTime
    , front = ref []
    , back = ref []
    , timers = ref []
    , nextSeq = ref 0
    , nearUntil = ref samplePeriod
    , extra = ref NONE }

  fun now (s : t) = !(#clock s)

  fun soon (s : t) thunk =
    #back s := thunk :: !(#back s)

  (* Pop the next ready thunk, refilling `front` from reversed `back`. *)
  fun popReady (s : t) : (unit -> unit) option =
    case !(#front s) of
        (x :: xs) => (#front s := xs; SOME x)
      | [] =>
          (case !(#back s) of
               [] => NONE
             | [x] => (#back s := []; SOME x)
             | ys =>
                 (case List.rev ys of
                      [] => NONE
                    | (x :: xs) => (#front s := xs; #back s := []; SOME x)))

  fun hasReady (s : t) =
    not (List.null (!(#front s))) orelse not (List.null (!(#back s)))

  fun extraOf (s : t) : extra =
    case !(#extra s) of
        SOME x => x
      | NONE =>
          let
            val x = { heap = ref (Array.fromList []), size = ref 0
                    , handler = ref NONE }
          in
            #extra s := SOME x;
            x
          end

  fun precedes (a : timer, b : timer) =
    (#time a) < (#time b)
    orelse ((#time a) = (#time b) andalso (#seq a) < (#seq b))

  (* ---- the heap of far timers ---- *)

  fun cellPrecedes (a :: _ : timer list, b :: _ : timer list) = precedes (a, b)
    | cellPrecedes _ = false

  fun cellLive (t :: _ : timer list) = not (!(#cancelled t))
    | cellLive [] = false

  fun siftUp (h : timer list array, i, c) =
    if i = 0 then Array.update (h, 0, c)
    else
      let
        val parent = (i - 1) div 2
        val p = Array.sub (h, parent)
      in
        if cellPrecedes (c, p)
        then (Array.update (h, i, p); siftUp (h, parent, c))
        else Array.update (h, i, c)
      end

  (* Place c at slot i of a heap of n slots, moving smaller children up. *)
  fun siftDown (h : timer list array, n, i, c) =
    let
      val l = 2 * i + 1
    in
      if l >= n then Array.update (h, i, c)
      else
        let
          val r = l + 1
          val lc = Array.sub (h, l)
          val (j, jc) =
            if r < n
            then let val rc = Array.sub (h, r)
                 in if cellPrecedes (rc, lc) then (r, rc) else (l, lc) end
            else (l, lc)
        in
          if cellPrecedes (jc, c)
          then (Array.update (h, i, jc); siftDown (h, n, j, c))
          else Array.update (h, i, c)
        end
    end

  (* Rebuild the heap without its cancelled timers. O(n). *)
  fun compact ({ heap, size, ... } : extra) =
    let
      val h = !heap
      val n = !size
      fun keep (i, j) =
        if i >= n then j
        else
          let val c = Array.sub (h, i)
          in
            if cellLive c then (Array.update (h, j, c); keep (i + 1, j + 1))
            else keep (i + 1, j)
          end
      val m = keep (0, 0)
      fun clear i =
        if i >= n then () else (Array.update (h, i, []); clear (i + 1))
      fun heapify i =
        if i < 0 then ()
        else (siftDown (h, m, i, Array.sub (h, i)); heapify (i - 1))
    in
      if m = n then () else (clear m; heapify (m div 2 - 1));
      size := m
    end

  (* Called with a full array: drop the cancelled timers, and double the array
     unless that freed at least half of it. Either way at least half as many
     pushes as were scanned here go by before the next call. *)
  fun makeRoom (x as { heap, size, ... } : extra) =
    let
      val () = compact x
      val h = !heap
      val n = Array.length h
    in
      if n = 0 then heap := Array.array (32, [])
      else if 2 * !size > n
      then
        let val h' = Array.array (2 * n, [])
        in Array.copy { src = h, dst = h', di = 0 }; heap := h' end
      else ()
    end

  fun pushFar (x as { heap, size, ... } : extra) cell =
    ( if !size < Array.length (!heap) then () else makeRoom x
    ; size := !size + 1
    ; siftUp (!heap, !size - 1, cell) )

  (* The sequence number of the next insertion to limit, after one with
     number seq. (At the very end of the int range: every one.) *)
  fun nextSample seq = seq + samplePeriod handle Overflow => seq

  (* Remove the top of the heap, which must be in use. An emptied heap gives
     up its array. *)
  fun popFar (s : t) =
    let
      val { heap, size, ... } = extraOf s
      val h = !heap
      val n = !size - 1
      val last = Array.sub (h, n)
    in
      size := n;
      if n = 0
      then ( heap := Array.fromList []
           ; #nearUntil s := nextSample (!(#nextSeq s)) )
      else (Array.update (h, n, []); siftDown (h, n, 0, last))
    end

  (* The slot of the heap's earliest live timer, or [] if there is none, after
     dropping the cancelled ones above it. *)
  fun peekFar (s : t) : timer list =
    if !(#nearUntil s) > 0 then []
    else
      let val c = Array.sub (!(#heap (extraOf s)), 0)
      in if cellLive c then c else (popFar s; peekFar s) end

  (* ---- timers ---- *)

  (* Insert a new timer into the sorted timer list, keyed on (time, seq). It
     has the highest seq so far, so it goes before the first later time. *)
  fun insertNear (s : t) (timer : timer) =
    let
      fun ins [] = [timer]
        | ins (rest as t :: ts) =
            if #time timer < #time t then timer :: rest
            else t :: ins ts
    in
      #timers s := ins (!(#timers s))
    end

  (* The same with a limit on the walk: past it, or at the end of the list
     while the heap is in use, the timer goes into the heap. *)
  fun insertFar (s : t) (timer : timer) =
    let
      fun ins (_, []) =
            if !(#nearUntil s) > 0 then [timer]
            else (pushFar (extraOf s) [timer]; [])
        | ins (left, rest as t :: ts) =
            if #time timer < #time t then timer :: rest
            else if left = 0
            then
              let val x = extraOf s
              in
                #nearUntil s := 0;
                List.app (fn t => pushFar x [t]) rest;
                pushFar x [timer];
                []
              end
            else t :: ins (left - 1, ts)
    in
      if !(#nearUntil s) > 0
      then #nearUntil s := nextSample (#seq timer) else ();
      #timers s := ins (maxWalk, !(#timers s))
    end

  fun insertTimer (s : t) (timer : timer) =
    if #seq timer < !(#nearUntil s) then insertNear s timer
    else insertFar s timer

  fun at (s : t) when action =
    let
      val () = if timeLess (when, now s)
               then raise Fail "Scheduler.at: time is in the past"
               else ()
      val seq = !(#nextSeq s)
      val () = #nextSeq s := seq + 1
      val timer = { time = when, seq = seq
                  , action = action, cancelled = ref false }
      val () = insertTimer s timer
    in
      timer
    end

  fun after (s : t) delay action =
    if delay < 0 then raise Fail "Scheduler.after: negative delay"
    else at s (timeAdd (now s, delay)) action

  fun cancel (timer : timer) =
    (#cancelled timer) := true

  (* Drop already-cancelled timers from the front of the (sorted) list. *)
  fun dropCancelled (s : t) =
    let
      fun loop [] = []
        | loop (t :: ts) = if !(#cancelled t) then loop ts else t :: ts
    in
      #timers s := loop (!(#timers s))
    end

  fun isIdle (s : t) =
    (dropCancelled s;
     not (hasReady s) andalso List.null (!(#timers s))
     andalso List.null (peekFar s))

  (* Advance the clock to the next live timer and move its action onto the
     ready queue. Returns true if a timer was promoted, false if none remain. *)
  fun fireNextTimer (s : t) : bool =
    case !(#timers s) of
        t :: ts =>
          ( #timers s := ts
          ; if !(#cancelled t) then fireNextTimer s
            else ( #clock s := (#time t)
                 ; soon s (#action t)
                 ; true ) )
      | [] =>
          (case peekFar s of
               t :: _ =>
                 ( popFar s
                 ; #clock s := (#time t)
                 ; soon s (#action t)
                 ; true )
             | [] => false)

  (* Run a single ready thunk if one exists (promoting a timer first if the
     ready queue is empty). Returns true if a thunk ran. *)
  fun step (s : t) : bool =
    case popReady s of
        SOME thunk => (thunk (); true)
      | NONE =>
          if fireNextTimer s then
            (case popReady s of
                 SOME thunk => (thunk (); true)
               | NONE => false)
          else false

  fun handlerOf (s : t) =
    case !(#extra s) of NONE => NONE | SOME x => !(#handler x)

  fun drive (s : t) =
    if step s then drive s else ()

  fun driveSteps (s : t) maxSteps =
    let
      fun loop n =
        if n >= maxSteps then n
        else if step s then loop (n + 1)
        else n
    in
      loop 0
    end

  (* The same with a handler: what a thunk raises goes to the handler, or is
     raised again unchanged if the handler has been cleared meanwhile. *)
  fun escaped (s : t) e =
    case handlerOf s of NONE => raise e | SOME h => h e

  fun guardedDrive (s : t) =
    drive s handle e => (escaped s e; guardedDrive s)

  fun guardedStep (s : t) : bool =
    driveSteps s 1 = 1 handle e => (escaped s e; true)

  fun guardedSteps (s : t) maxSteps =
    let
      fun loop n =
        if n >= maxSteps then n
        else if guardedStep s then loop (n + 1)
        else n
    in
      loop 0
    end

  (* A handler is looked for once per call, so that a run without one costs
     nothing extra. *)
  fun run (s : t) =
    case handlerOf s of NONE => drive s | SOME _ => guardedDrive s

  fun runSteps (s : t) maxSteps =
    case handlerOf s of
        NONE => driveSteps s maxSteps
      | SOME _ => guardedSteps s maxSteps

  (* ---- inspection ---- *)

  fun nextTimerTime (s : t) =
    (dropCancelled s;
     case !(#timers s) of
         t :: _ => SOME (#time t)
       | [] => (case peekFar s of t :: _ => SOME (#time t) | [] => NONE))

  fun pendingTimers (s : t) =
    let
      fun count (t : timer, n) = if !(#cancelled t) then n else n + 1
      val near = List.foldl count 0 (!(#timers s))
    in
      case !(#extra s) of
          NONE => near
        | SOME x =>
            Array.foldl (fn (c, n) => if cellLive c then n + 1 else n)
                        near (!(#heap x))
    end

  fun readyCount (s : t) =
    List.length (!(#front s)) + List.length (!(#back s))

  (* ---- driving the clock from outside ---- *)

  fun runUntil (s : t) (limit : time) =
    let
      val guarded = Option.isSome (handlerOf s)
      fun one () = if guarded then guardedStep s else driveSteps s 1 = 1
      fun due () =
        case nextTimerTime s of
            NONE => false
          | SOME t => not (limit < t)
      (* A step takes ready work first and otherwise fires the next timer,
         so it is only taken when one of the two is wanted. *)
      fun loop () =
        if hasReady s orelse due () then (ignore (one ()); loop ()) else ()
    in
      loop ();
      if !(#clock s) < limit then #clock s := limit else ()
    end

  fun advanceBy (s : t) n =
    if n < 0 then raise Fail "Scheduler.advanceBy: negative delay"
    else runUntil s (timeAdd (now s, n))

  (* ---- periodic timers ---- *)

  fun every (s : t) period (f : unit -> unit) =
    if period < 1 then raise Fail "Scheduler.every: period must be positive"
    else
      let
        (* Shared by every tick, so cancelling any of them cancels whichever
           is pending. A tick runs in the same step that takes it off, so one
           that runs was not cancelled; it arms its successor before calling
           f, and a cancel from inside f cancels that successor. *)
        val cancelled = ref false
        fun arm when =
          let
            val seq = !(#nextSeq s)
            val () = #nextSeq s := seq + 1
            val timer = { time = when, seq = seq
                        , action = fn () => tick when, cancelled = cancelled }
          in
            insertTimer s timer;
            timer
          end
        and tick when = (ignore (arm (timeAdd (when, period))); f ())
      in
        arm (timeAdd (now s, period))
      end

  (* ---- exceptions raised by thunks ---- *)

  fun setExnHandler (s : t) h = #handler (extraOf s) := SOME h
  fun clearExnHandler (s : t) =
    case !(#extra s) of
        NONE => ()
      | SOME x => #handler x := NONE
end
