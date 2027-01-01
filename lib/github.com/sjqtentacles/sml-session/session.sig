(* session.sig

   Pure session handling, two backends sharing one data model.

   A `session` is an ordered string -> string map (insertion order preserved,
   last write wins). Helpers `get`/`put`/`remove`/`toList`/`fromList` are pure.

   Backends:
   - `Memory`: a server-side store keyed by session id. `create` makes the
     id from secure random bytes that the caller supplies; the store is an immutable value threaded
     through `load`/`save`/`destroy`. Good for tests and single-process apps.
   - `SignedCookie`: stateless. The whole session is JSON-serialized and stored
     in an HMAC-signed cookie value (sml-crypto); `decode` verifies and parses
     it back, rejecting tampered payloads. No server storage.

   Time never comes from a clock in here. Every function that needs the
   current time takes it as an argument, in whole seconds since the Unix epoch
   as an `IntInf.int` (`time`), so results are the same on every run and the
   default `int` of either compiler never limits the date.

   This file holds two signatures, SESSION_BACKEND and then SESSION, so that a
   build which lists this library's files one by one needs no new entry for
   them. The HTTP edge (Set-Cookie and Cookie headers) is a separate module,
   `SessionCookie`, in session-cookie.sig and session-cookie.sml. It needs
   sml-cookie, so sources.mlb leaves it out: include session-cookie.mlb. *)

(* One shape for both backends, so request-handling code can be written once
   as a functor over it. The string that goes to and comes from the browser
   (the cookie value) is an id for the memory backend and the whole signed
   session for the cookie backend.

   `read state now value`     the session that `value` stands for at time
                              `now`, or NONE if it is unknown, forged or
                              expired.
   `write state now old sess` store `sess` and return the cookie value to send
                              back together with the new state. `old` is the
                              value the request carried, if any. NONE means
                              the backend could not store it (see each
                              backend).
   `drop state value`         forget `value` on the server side.

   At login, or whenever a user gains rights, the value the browser held
   before must not become the logged-in session (session fixation). `write`
   with the old value may keep it, so drop it and write without it:

     B.write (B.drop state old) now NONE sess

   This works for every backend. The new session's lifetime starts at `now`.
   If the answer is NONE, nothing was stored and `state` is still good: refuse
   the login. *)
signature SESSION_BACKEND =
sig
  type session
  type time
  type state
  val read  : state -> time -> string -> session option
  val write : state -> time -> string option -> session
              -> (string * state) option
  val drop  : state -> string -> state
end

signature SESSION =
sig
  type session

  (* Whole seconds since 1970-01-01T00:00:00Z. Negative values are allowed. *)
  type time = IntInf.int

  datatype ('a, 'e) result = Ok of 'a | Error of 'e

  val empty   : session
  val get     : session -> string -> string option
  val put     : session -> string -> string -> session
  val remove  : session -> string -> session
  val toList  : session -> (string * string) list
  val fromList : (string * string) list -> session

  (* JSON round-trip used by the cookie backend (also handy directly). *)
  val toJson   : session -> string
  (* Accepts any JSON object whose values are strings, integers or booleans,
     and turns integers and booleans into their text ("42", "~7" for -7,
     "true"). A key that appears twice keeps its first position and its last
     value. So `fromJson` is lenient: `toJson (valOf (fromJson t))` need not
     be `t`. Use `fromJsonStrict` when that matters. *)
  val fromJson : string -> session option

  (* Only a JSON object whose values are all strings and whose keys are all
     different; anything else is NONE. `fromJsonStrict (toJson s)` is `SOME`
     of a session equal to `s`, for every `s`. Never raises; time linear in
     the text apart from an O(n log n) check for repeated keys. *)
  val fromJsonStrict : string -> session option

  (* ---- whole-session helpers ---- *)

  (* Number of keys. O(n). *)
  val size    : session -> int
  val isEmpty : session -> bool
  (* `member s k` is `isSome (get s k)`. *)
  val member  : session -> string -> bool
  (* Keys, and values, in insertion order: `ListPair.zip (keys s, values s)`
     is `toList s`. *)
  val keys    : session -> string list
  val values  : session -> string list
  (* `fold f z s` applies `f (key, value, acc)` to each binding in insertion
     order. *)
  val fold    : (string * string * 'a -> 'a) -> 'a -> session -> 'a
  (* Same bindings in the same order (`session` is not an equality type). *)
  val equal   : session * session -> bool
  (* Same bindings, in any order. O(n log n). *)
  val sameBindings : session * session -> bool

  (* ---- typed values ----
     A session stores strings. These read and write the usual text forms.

     `putInt` writes decimal digits with a leading "-" for a negative number.
     `getInt` reads that form and also the "~" that `fromJson` writes for a
     negative JSON number. It wants digits only after the optional sign: no
     "+", no spaces, no empty string. NONE if the key is absent or the text
     is anything else.

     `putBool` writes "true" or "false"; `getBool` reads exactly those. *)
  val getInt  : session -> string -> IntInf.int option
  val putInt  : session -> string -> IntInf.int -> session
  val getBool : session -> string -> bool option
  val putBool : session -> string -> bool -> session

  structure Memory :
  sig
    type store
    val empty   : store
    (* Raised by `create`; the string says what is wrong with the bytes. *)
    exception Entropy of string
    (* `create store entropy sess` stores `sess` under a new id, the lowercase
       hex form of `entropy`, and returns the id and the new store.
       Whoever knows an id owns the session, so `entropy` must be 16 or more
       bytes taken from the operating system's secure generator (such as
       /dev/urandom) for this one call. Raises Entropy for fewer than 16 bytes,
       and for bytes whose id is already in the store: they were used before.
       It cannot tell whether the bytes are really random, or were used for a
       session that has since been destroyed. *)
    val create  : store -> string -> session -> string * store
    val load    : store -> string -> session option
    val save    : store -> string -> session -> store
    val destroy : store -> string -> store

    (* ---- added later; everything above behaves as it always has ---- *)

    (* `create` without the exception: NONE where `create` raises Entropy. *)
    val tryCreate : store -> string -> session -> (string * store) option

    (* True for lowercase hex digits, an even number of them, from 32 to 128:
       the id `create` makes from 16 to 64 bytes. Check a cookie value with
       this before it reaches a log line or a `save`. `create` itself has no
       upper limit, and an id it makes from more than 64 bytes is refused
       here; 16 to 32 bytes are plenty. *)
    val isValidId : string -> bool

    (* `saveExisting store id sess` replaces the session under `id` and is
       NONE when the store has no such id. Unlike `save` it cannot create an
       entry, so a request cannot plant a session under an id of its own
       choosing. Keeps the entry's times. *)
    val saveExisting : store -> string -> session -> store option

    (* `update store id f` replaces the session under `id` by `f` of it; the
       store is returned as it is when `id` is unknown. *)
    val update : store -> string -> (session -> session) -> store

    val member : store -> string -> bool
    (* Number of sessions. O(n). *)
    val count  : store -> int
    (* Every id, most recently created or saved first. *)
    val ids    : store -> string list

    (* `regenerate store entropy id` moves the session under `id` to a new id
       made from `entropy` (as in `create`) and removes the old id, keeping
       the session's times. Call it when a user logs in or gains rights, so
       an id that an attacker planted or saw earlier stops working (session
       fixation). NONE if `id` is unknown, `entropy` is shorter than 16 bytes
       or its id is already in the store; the store is then unchanged. *)
    val regenerate : store -> string -> string -> (string * store) option

    (* ---- lifetimes ----
       A session can carry two times: when it was created and when it was last
       used. `createAt` and `touch` set them. A session made by `create`,
       `tryCreate` or by `save` on a new id carries none until it is touched:
       it is never expired by `loadAt`, `access` or `sweep`.

       `idle = SOME n` expires a session once `now - lastUsed >= n`;
       `absolute = SOME n` once `now - created >= n`. NONE switches that limit
       off. A limit of zero or less expires every session that carries times.
       A clock that runs backwards never expires anything. *)
    type limits = {now : time, idle : time option, absolute : time option}

    (* `create` with both times set to the given time; NONE where `create`
       raises Entropy. *)
    val createAt : store -> time -> string -> session -> (string * store) option

    (* The session under the id unless it has expired. Changes nothing: an
       expired session stays in the store until `access`, `sweep` or `destroy`
       removes it. *)
    val loadAt : store -> limits -> string -> session option

    (* `touch store now id` sets the last-used time of `id` to `now`, and its
       creation time too if it carried none. Unknown id: store unchanged. *)
    val touch  : store -> time -> string -> store

    (* What a request handler wants: `loadAt`, then `touch` if the session is
       live, or `destroy` if it has expired. *)
    val access : store -> limits -> string -> session option * store

    (* Remove every expired session; the int is how many were removed.
       O(n log n) in the number of sessions. *)
    val sweep  : store -> limits -> store * int

    (* The two times of a session, NONE if it is unknown or carries none. *)
    val times  : store -> string -> {created : time, lastUsed : time} option
  end

  structure SignedCookie :
  sig
    (* key -> session -> signed cookie value (use as a Set-Cookie value). *)
    val encode : string -> session -> string
    (* key -> cookie value -> SOME session if signature + JSON are valid
       and the value is spelled exactly as `encode` writes it. *)
    val decode : string -> string -> session option

    (* ---- added later; `encode` and `decode` behave as they always have ----

       Cookies that know when they were issued and when they expire. The
       signed text is the JSON object {"v":1,"iat":I,"exp":E,"d":{...}}
       ("exp" is left out when there is no expiry) and the signature is
       sml-crypto's `Token.signWith` under the context
       "sml-session cookie v1/" ^ purpose. So:
         - a cookie from `encode` is refused by every function below, and a
           cookie from below is refused by `decode`, even under one key;
         - a cookie made for one purpose is refused for another;
         - a `Token.sign` value made elsewhere with the same key cannot be
           replayed as a session.
       The payload is readable by anyone who holds the cookie (it is Base64,
       not encryption). *)

    datatype error =
        Malformed      (* not two dot-separated canonical Base64url fields *)
      | BadSignature   (* no key given signs this text for this purpose *)
      | BadPayload     (* signed by us, but not a version 1 session *)
      | Expired        (* now >= exp + leeway *)
      | NotYetValid    (* iat > now + leeway: issued in the future *)
      | Revoked        (* iat < minIat *)

    (* "malformed", "bad signature", "bad payload", "expired",
       "not yet valid" or "revoked". *)
    val errorToString : error -> string

    (* True for a key of 16 bytes or more. No function here refuses a short
       key (`encode ""` signs with the empty key, as it always has): check
       your key once at start-up. Use 32 random bytes. *)
    val validKey : string -> bool

    (* `encodeFor {key, purpose, now, ttl} sess` issues a cookie at time `now`
       that expires `ttl` seconds later, or never with `ttl = NONE`. `purpose`
       names what the cookie is for ("login", "cart"); any string is allowed.
       A `ttl` of zero or less gives a cookie that has already expired. *)
    val encodeFor : {key : string, purpose : string, now : time,
                     ttl : time option} -> session -> string

    (* `decodeFor {keys, purpose, now, leeway, minIat} cookie` checks, in this
       order: the shape (Malformed), the signature under each of `keys`
       (BadSignature), the payload (BadPayload), `minIat` (Revoked), the
       expiry (Expired) and the issue time (NotYetValid). The last three are
       only ever reported for an authentic cookie.

       `keys` lists the current key first and older keys after it. The bool is
       true when an older key matched: issue a fresh cookie with the current
       key. With no keys every well-formed cookie is BadSignature.

       `leeway` is how many seconds of clock difference between servers to
       forgive; a negative leeway counts as 0. `minIat = SOME t` refuses every
       cookie issued before `t`: the only way to revoke stateless cookies
       (all of them at once, or per user if you keep a time per user).
       Never raises. *)
    val decodeFor : {keys : string list, purpose : string, now : time,
                     leeway : time, minIat : time option}
                    -> string -> (session * bool, error) result

    (* `encodeFor` and `decodeFor` with the empty purpose and one key. *)
    val encodeAt : {key : string, now : time, ttl : time option}
                   -> session -> string
    val decodeAt : {key : string, now : time, leeway : time,
                    minIat : time option} -> string -> (session, error) result

    (* `decodeFor` with the empty purpose: current key first. *)
    val decodeAny : string list
                    -> {now : time, leeway : time, minIat : time option}
                    -> string -> (session * bool, error) result

    (* What an authentic cookie says, whatever the clock reads: for deciding
       when to renew one, or for showing a user when a session began. It
       checks shape, signature and payload only, so it also answers for a
       cookie that has expired. Do not use it to let a request in. *)
    val inspectFor : {keys : string list, purpose : string} -> string
                     -> ({session : session, issuedAt : time,
                          expires : time option, rotated : bool}, error) result
  end

  (* ---- the two backends behind one signature (SESSION_BACKEND) ----

     `MemoryBackend`: the cookie value is a session id. `entropy` is a pool of
     secure random bytes (see `Memory.create`); each new session takes the
     first 16 of them, and the rest stay in the state. `idle` and `absolute`
     are the limits of `Memory.loadAt`.
       read   `Memory.loadAt`. It does not mark the session as used (it
              returns no state); `write` does, so idle time runs from the
              last `write`.
       write  with the id of a live session, replaces it and marks it used,
              and returns the same id (at login, `drop` the old id first and
              write with NONE: see SESSION_BACKEND). Otherwise (no id, unknown or expired
              id) stores the session under a NEW id and removes the expired
              one; it never adopts an id the request chose. NONE if that
              needs 16 bytes and the pool has fewer, or they were used before.
       drop   `Memory.destroy`.

     `CookieBackend`: the cookie value is the signed session
     (`SignedCookie.encodeFor` / `decodeFor`); `keys` lists the current key
     first.
       read   `decodeFor`; any error is NONE.
       write  signs with the first key; NONE if `keys` is empty. The old
              value is ignored and the state comes back unchanged.
       drop   returns the state unchanged: a stateless cookie cannot be
              withdrawn on the server. Clear it in the browser
              (`SessionCookie.clearCookie`), or raise `minIat`. *)
  structure MemoryBackend : SESSION_BACKEND
    where type session = session
    where type time = IntInf.int
    where type state = {store : Memory.store, idle : IntInf.int option,
                        absolute : IntInf.int option, entropy : string}

  structure CookieBackend : SESSION_BACKEND
    where type session = session
    where type time = IntInf.int
    where type state = {keys : string list, purpose : string,
                        ttl : IntInf.int option, leeway : IntInf.int,
                        minIat : IntInf.int option}
end
