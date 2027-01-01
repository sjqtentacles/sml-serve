(* result.sml

   A small success/failure carrier so futures and the async monad can
   propagate errors as values rather than relying on exceptions crossing
   callback (and scheduler) boundaries.

   Errors are carried as `exn`, which is SML's open, extensible sum type:
   any module can introduce its own error constructors without this core
   needing to know about them.

   The second half of the file holds `Cancel`, the cancellation tokens that
   the cancellable operations of `Async` take. It lives here, and not in a file
   of its own, so that projects which list this library's files one by one
   need no change. *)

signature ASYNC_RESULT =
sig
  datatype 'a result = Ok of 'a | Error of exn

  val ok      : 'a -> 'a result
  val error   : exn -> 'a result

  val isOk    : 'a result -> bool
  val isError : 'a result -> bool

  (* Project out the success value, raising the carried exn on Error. *)
  val get     : 'a result -> 'a

  val map     : ('a -> 'b) -> 'a result -> 'b result
  val mapError: (exn -> exn) -> 'a result -> 'a result
  val bind    : 'a result -> ('a -> 'b result) -> 'b result

  (* Run f, capturing any raised exception as Error. *)
  val capture : (unit -> 'a) -> 'a result

  (* SOME on Ok, NONE on Error (the exception is dropped). *)
  val toOption : 'a result -> 'a option

  (* Ok on SOME; on NONE, Error with the given exception. *)
  val fromOption : exn -> 'a option -> 'a result

  (* The success value, or the given default on Error. *)
  val getOr : 'a -> 'a result -> 'a
end

structure AsyncResult :> ASYNC_RESULT =
struct
  datatype 'a result = Ok of 'a | Error of exn

  fun ok x = Ok x
  fun error e = Error e

  fun isOk (Ok _) = true
    | isOk _ = false

  fun isError r = not (isOk r)

  fun get (Ok x) = x
    | get (Error e) = raise e

  fun map f (Ok x) = Ok (f x)
    | map _ (Error e) = Error e

  fun mapError _ (Ok x) = Ok x
    | mapError f (Error e) = Error (f e)

  fun bind (Ok x) f = f x
    | bind (Error e) _ = Error e

  fun capture f = Ok (f ()) handle e => Error e

  fun toOption (Ok x) = SOME x
    | toOption (Error _) = NONE

  fun fromOption _ (SOME x) = Ok x
    | fromOption e NONE = Error e

  fun getOr _ (Ok x) = x
    | getOr d (Error _) = d
end

(* Cancellation tokens.

   A token is a one-way switch: it starts live and `cancel` flips it to
   cancelled, once. Work that can be abandoned takes a token, registers a
   callback on it (to cancel a timer, say) and unregisters the callback when
   it finishes normally. The token knows nothing about schedulers or futures;
   `Async` builds its cancellable operations (`sleepC`, `raceC`, `timeoutC`,
   ...) on top of it.

   Order is deterministic: `cancel` runs the callbacks that are still
   registered in registration order, each exactly once. A child token is a
   callback on its parent, so it is cancelled at the point where `child` was
   called relative to the parent's other callbacks. *)

signature CANCEL =
sig
  type token

  (* The error a cancelled operation resolves with. *)
  exception Cancelled

  (* A fresh live token. *)
  val new : unit -> token

  (* A token that is cancelled when its parent is (at once if the parent is
     already cancelled). Cancelling the child does not affect the parent, and
     takes the child off the parent again. Until one of the two is cancelled
     the parent keeps a reference to the child, so when a piece of work with a
     child token of its own is done, cancel that token. *)
  val child : token -> token

  (* Cancel the token and run its callbacks. Idempotent: a second call does
     nothing. `cancel` itself never raises; an exception raised by a callback
     is discarded and the remaining callbacks still run. *)
  val cancel : token -> unit

  val isCancelled : token -> bool

  (* Run the callback when the token is cancelled; immediately, and before
     onCancel returns, if it already is. *)
  val onCancel : token -> (unit -> unit) -> unit

  (* Like onCancel, but returns a handle that takes the callback off again.
     `unsubscribe` is idempotent and is a no-op once the callback has run.
     Unsubscribed callbacks are released, so a long-lived token does not grow
     with the number of operations that have used it. *)
  type subscription
  val subscribe   : token -> (unit -> unit) -> subscription
  val unsubscribe : subscription -> unit

  (* Number of callbacks currently registered and not yet run. *)
  val subscribers : token -> int
end

structure Cancel :> CANCEL =
struct
  exception Cancelled

  (* `f` is replaced by a no-op when the callback is run or unsubscribed, so
     the closure is released even while the cell is still in the list. *)
  type cell = { alive : bool ref, f : (unit -> unit) ref }

  type token = { cancelled : bool ref
               , cells : cell list ref     (* most recently added first *)
               , live : int ref            (* cells with alive = true *)
               , total : int ref           (* length of cells *)
               , detach : (unit -> unit) ref }   (* ends the link to a parent *)

  type subscription = { cell : cell, owner : token }

  fun noop () = ()

  fun new () : token =
    { cancelled = ref false, cells = ref [], live = ref 0, total = ref 0
    , detach = ref noop }

  fun isCancelled (t : token) = !(#cancelled t)

  fun subscribers (t : token) = !(#live t)

  fun runCell (c : cell) =
    if !(#alive c)
    then
      let val f = !(#f c)
      in
        #alive c := false;
        #f c := noop;
        f () handle _ => ()
      end
    else ()

  fun subscribe (t : token) (f : unit -> unit) : subscription =
    let
      val c = { alive = ref true, f = ref f }
    in
      if !(#cancelled t) then runCell c
      else ( #cells t := c :: !(#cells t)
           ; #live t := !(#live t) + 1
           ; #total t := !(#total t) + 1 );
      { cell = c, owner = t }
    end

  fun onCancel t f = ignore (subscribe t f)

  (* Drop dead cells once they outnumber the live ones, so the list stays
     within a constant factor of the number of live callbacks and each
     unsubscribe costs amortised O(1). *)
  fun unsubscribe ({ cell, owner } : subscription) =
    if !(#alive cell)
    then
      ( #alive cell := false
      ; #f cell := noop
      ; #live owner := !(#live owner) - 1
      ; if !(#total owner) > 16 andalso 2 * !(#live owner) < !(#total owner)
        then ( #cells owner := List.filter (fn c => !(#alive c)) (!(#cells owner))
             ; #total owner := !(#live owner) )
        else () )
    else ()

  fun cancel (t : token) =
    if !(#cancelled t) then ()
    else
      let
        val cells = List.rev (!(#cells t))
        val detach = !(#detach t)
      in
        #cancelled t := true;
        #detach t := noop;
        detach ();
        #cells t := [];
        #total t := 0;
        (* `live` is counted down as the callbacks run, so a callback that
           unsubscribes a later one keeps the count right. *)
        List.app (fn c => if !(#alive c)
                          then (#live t := !(#live t) - 1; runCell c)
                          else ())
                 cells
      end

  fun child (parent : token) : token =
    let
      val c = new ()
      val link = subscribe parent (fn () => cancel c)
    in
      if isCancelled c then ()
      else #detach c := (fn () => unsubscribe link);
      c
    end
end
