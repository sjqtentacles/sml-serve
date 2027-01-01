(* session.sml -- pure session model with in-memory and signed-cookie backends. *)

structure Session :> SESSION =
struct
  (* Ordered map as an assoc list; newest writes overwrite in place so order
     is stable across put/remove. *)
  type session = (string * string) list

  type time = IntInf.int

  datatype ('a, 'e) result = Ok of 'a | Error of 'e

  val empty = []

  fun get s k =
    Option.map #2 (List.find (fn (k', _) => k' = k) s)

  fun remove s k = List.filter (fn (k', _) => k' <> k) s

  fun put s k v =
    let
      fun go [] = [(k, v)]
        | go ((k', v') :: rest) =
            if k' = k then (k, v) :: rest else (k', v') :: go rest
    in
      go s
    end

  fun toList s = s
  fun fromList pairs = List.foldl (fn ((k, v), acc) => put acc k v) [] pairs

  (* ----- JSON serialization (flat object of strings) ----- *)
  fun toJson s =
    JsonPretty.toString (Json.JObj (List.map (fn (k, v) => (k, Json.JStr v)) s))

  fun fromJson str =
    case Json.parseJson str of
        CharParsec.Ok (Json.JObj fields) =>
          let
            fun conv (k, Json.JStr v) = SOME (k, v)
              (* Json.JInt now carries an arbitrary-precision IntInf.int (upstream
                 sml-json widened it to fix an Overflow crash on large integers).
                 IntInf.toString renders it losslessly and identically under MLton
                 (fixed-width default int) and Poly/ML (fixed-width 63-bit int) --
                 both would overflow Int.toString on a value past their Int range. *)
              | conv (k, Json.JInt n) = SOME (k, IntInf.toString n)
              | conv (k, Json.JBool b) = SOME (k, Bool.toString b)
              | conv _ = NONE
          in
            case List.foldr (fn (f, acc) =>
                   case (conv f, acc) of
                       (SOME p, SOME ps) => SOME (p :: ps)
                     | _ => NONE) (SOME []) fields of
                SOME ps => SOME (fromList ps)
              | NONE => NONE
          end
      | _ => NONE

  (* ----- strict JSON form: an object of strings with distinct keys ----- *)

  (* Depth 1 admits the object and nothing nested inside it; RejectDup makes
     the parser refuse a repeated key. *)
  val strictOptions : Json.parseOptions =
    { maxDepth = SOME 1, duplicateKeys = Json.RejectDup
    , allowBom = false, validateUtf8 = false }

  (* The members of an object as session bindings, if every value is a
     string. Tail recursive; the keys are already known to be distinct, so
     the list is a session as it stands. *)
  fun stringMembers fields =
    let
      fun go ([], acc) = SOME (List.rev acc)
        | go ((k, Json.JStr v) :: rest, acc) = go (rest, (k, v) :: acc)
        | go _ = NONE
    in
      go (fields, [])
    end

  fun fromJsonStrict str =
    case Json.parseTextWith strictOptions str of
        Json.Parsed (Json.JObj fields) => stringMembers fields
      | _ => NONE

  (* ----- whole-session helpers ----- *)

  fun size (s : session) = List.length s
  fun isEmpty (s : session) = List.null s
  fun member s k = List.exists (fn (k', _) => k' = k) s
  fun keys (s : session) = List.map #1 s
  fun values (s : session) = List.map #2 s
  fun fold f z (s : session) = List.foldl (fn ((k, v), acc) => f (k, v, acc)) z s
  fun equal (a : session, b : session) = a = b
  (* Keys are distinct within a session, so sorting by key gives one order. *)
  fun sameBindings (a : session, b : session) =
    Json.sortMembers a = Json.sortMembers b

  (* ----- typed values ----- *)

  fun intToText (n : IntInf.int) =
    if n < 0 then "-" ^ IntInf.toString (~n) else IntInf.toString n

  fun textToInt v =
    let
      val neg = String.size v > 0
                andalso (String.sub (v, 0) = #"-" orelse String.sub (v, 0) = #"~")
      val digits = if neg then String.extract (v, 1, NONE) else v
    in
      if digits = "" orelse not (CharVector.all Char.isDigit digits) then NONE
      else
        case IntInf.fromString digits of
            SOME m => SOME (if neg then ~m else m)
          | NONE => NONE
    end

  fun getInt s k = case get s k of NONE => NONE | SOME v => textToInt v
  fun putInt s k n = put s k (intToText n)
  fun getBool s k =
    case get s k of
        SOME "true" => SOME true
      | SOME "false" => SOME false
      | _ => NONE
  fun putBool s k b = put s k (if b then "true" else "false")

  structure Memory =
  struct
    (* `ss` is the store as it has always been: id -> session, newest save
       first. `ts` holds the times of the sessions that carry any (see
       `touch`); an id in `ts` is always in `ss`, and neither list repeats an
       id. Sessions made without a time cost nothing in `ts`. *)
    type stamp = {created : time, lastUsed : time}
    type store = {ss : (string * session) list, ts : (string * stamp) list}

    val empty : store = {ss = [], ts = []}

    fun load ({ss, ...} : store) sid =
      Option.map #2 (List.find (fn (s, _) => s = sid) ss)

    fun save ({ss, ts} : store) sid sess : store =
      {ss = (sid, sess) :: List.filter (fn (s, _) => s <> sid) ss, ts = ts}

    fun dropStamp ([] : (string * stamp) list) _ = []
      | dropStamp ts sid = List.filter (fn (s, _) => s <> sid) ts

    fun destroy ({ss, ts} : store) sid : store =
      {ss = List.filter (fn (s, _) => s <> sid) ss, ts = dropStamp ts sid}

    exception Entropy of string

    val minEntropy = 16   (* bytes, i.e. 128 bits *)

    fun create store entropy sess =
      if String.size entropy < minEntropy then
        raise Entropy "Session.Memory.create: needs at least 16 random bytes"
      else
        let
          val sid = Base16.encode entropy
        in
          (* never replace an existing session *)
          if isSome (load store sid) then
            raise Entropy "Session.Memory.create: random bytes used before"
          else (sid, save store sid sess)
        end

    (* ----- added later ----- *)

    fun member ({ss, ...} : store) sid = List.exists (fn (s, _) => s = sid) ss
    fun count ({ss, ...} : store) = List.length ss
    fun ids ({ss, ...} : store) = List.map #1 ss

    fun tryCreate store entropy sess =
      if String.size entropy < minEntropy then NONE
      else
        let
          val sid = Base16.encode entropy
        in
          if member store sid then NONE else SOME (sid, save store sid sess)
        end

    fun isLowerHex c =
      (c >= #"0" andalso c <= #"9") orelse (c >= #"a" andalso c <= #"f")

    val maxIdDigits = 128   (* the id of 64 bytes *)

    fun isValidId sid =
      String.size sid >= 2 * minEntropy
      andalso String.size sid <= maxIdDigits
      andalso String.size sid mod 2 = 0
      andalso CharVector.all isLowerHex sid

    (* Replace in place, so the entry keeps its position. *)
    fun replaceIn ss sid sess =
      List.map (fn (e as (s, _)) => if s = sid then (sid, sess) else e) ss

    fun saveExisting (store as {ss, ts} : store) sid sess : store option =
      if member store sid then SOME {ss = replaceIn ss sid sess, ts = ts}
      else NONE

    fun update (store as {ss, ts} : store) sid f : store =
      case load store sid of
          NONE => store
        | SOME sess => {ss = replaceIn ss sid (f sess), ts = ts}

    fun stampOf ({ts, ...} : store) sid =
      Option.map #2 (List.find (fn (s, _) => s = sid) ts)

    fun times store sid : stamp option = stampOf store sid

    fun regenerate (store as {ss, ts} : store) entropy old =
      case load store old of
          NONE => NONE
        | SOME sess =>
            if String.size entropy < minEntropy then NONE
            else
              let
                val new = Base16.encode entropy
              in
                if member store new then NONE
                else
                  SOME (new,
                        { ss = (new, sess) :: List.filter (fn (s, _) => s <> old) ss
                        , ts = List.map (fn (e as (s, st)) =>
                                           if s = old then (new, st) else e) ts })
              end

    type limits = {now : time, idle : time option, absolute : time option}

    fun expired ({now, idle, absolute} : limits) ({created, lastUsed} : stamp) =
      (case idle of SOME n => now - lastUsed >= n | NONE => false)
      orelse
      (case absolute of SOME n => now - created >= n | NONE => false)

    fun createAt store (now : time) entropy sess =
      case tryCreate store entropy sess of
          NONE => NONE
        | SOME (sid, {ss, ts}) =>
            SOME (sid, {ss = ss, ts = (sid, {created = now, lastUsed = now}) :: ts})

    fun loadAt store limits sid =
      case load store sid of
          NONE => NONE
        | SOME sess =>
            (case stampOf store sid of
                 SOME st => if expired limits st then NONE else SOME sess
               | NONE => SOME sess)

    fun touch (store as {ss, ts} : store) (now : time) sid : store =
      if not (member store sid) then store
      else
        let
          val created = case stampOf store sid of
                            SOME {created, ...} => created
                          | NONE => now
        in
          { ss = ss
          , ts = (sid, {created = created, lastUsed = now}) :: dropStamp ts sid }
        end

    fun access store (limits : limits) sid =
      case load store sid of
          NONE => (NONE, store)
        | SOME sess =>
            let
              val dead = case stampOf store sid of
                             SOME st => expired limits st
                           | NONE => false
            in
              if dead then (NONE, destroy store sid)
              else (SOME sess, touch store (#now limits) sid)
            end

    (* The expired ids go into a sorted vector, so that dropping them from
       `ss` is a binary search per session and not a scan of the list. *)
    fun sweep (store as {ss, ts} : store) limits : store * int =
      let
        val deadIds =
          List.foldl (fn ((s, st), acc) => if expired limits st then s :: acc else acc)
                     [] ts
      in
        if List.null deadIds then (store, 0)
        else
          let
            val sorted = Vector.fromList
                           (List.map #1 (Json.sortMembers
                                           (List.map (fn s => (s, ())) deadIds)))
            fun isDead sid =
              let
                fun go (lo, hi) =
                  if lo >= hi then false
                  else
                    let val mid = lo + (hi - lo) div 2
                    in
                      case String.compare (sid, Vector.sub (sorted, mid)) of
                          EQUAL => true
                        | LESS => go (lo, mid)
                        | GREATER => go (mid + 1, hi)
                    end
              in
                go (0, Vector.length sorted)
              end
          in
            ( { ss = List.filter (fn (s, _) => not (isDead s)) ss
              , ts = List.filter (fn (_, st) => not (expired limits st)) ts }
            , Vector.length sorted )
          end
      end
  end

  structure SignedCookie =
  struct
    fun encode key sess = Token.sign key (toJson sess)

    fun decode key token =
      case Token.verify key token of
          NONE => NONE
        | SOME payload =>
            (* Token.verify decodes Base64 leniently, so several spellings of one
               cookie pass it; accept only the one `encode` writes. *)
            if Token.sign key payload = token then fromJson payload else NONE

    (* ----- added later: cookies with an issue time and an expiry ----- *)

    datatype error =
        Malformed | BadSignature | BadPayload | Expired | NotYetValid | Revoked

    fun errorToString Malformed = "malformed"
      | errorToString BadSignature = "bad signature"
      | errorToString BadPayload = "bad payload"
      | errorToString Expired = "expired"
      | errorToString NotYetValid = "not yet valid"
      | errorToString Revoked = "revoked"

    fun validKey key = String.size key >= 16

    (* The Token.signWith context. Token frames it with its length, so no
       purpose can run into the payload. *)
    fun context purpose = "sml-session cookie v1/" ^ purpose

    fun encodeFor {key, purpose, now : time, ttl : time option} (sess : session) =
      let
        val data = Json.JObj (List.map (fn (k, v) => (k, Json.JStr v)) sess)
        val fields =
          [("v", Json.JInt 1), ("iat", Json.JInt now)]
          @ (case ttl of SOME t => [("exp", Json.JInt (now + t))] | NONE => [])
          @ [("d", data)]
      in
        Token.signWith {key = key, context = context purpose}
          (JsonPretty.toString (Json.JObj fields))
      end

    (* Depth 2: the envelope and the session object inside it. *)
    val envelopeOptions : Json.parseOptions =
      { maxDepth = SOME 2, duplicateKeys = Json.RejectDup
      , allowBom = false, validateUtf8 = false }

    (* The members `encodeFor` writes, in its order. Anything else that
       carries our signature is a later version. (White space and escapes are
       not compared: no one without the key can vary them.) *)
    fun readEnvelope payload =
      let
        fun finish (iat, exp, fields) =
          case stringMembers fields of
              SOME sess => SOME (sess : session, iat : time, exp : time option)
            | NONE => NONE
      in
        case Json.parseTextWith envelopeOptions payload of
            Json.Parsed (Json.JObj [("v", Json.JInt v), ("iat", Json.JInt iat),
                                    ("d", Json.JObj fields)]) =>
              if v = 1 then finish (iat, NONE, fields) else NONE
          | Json.Parsed (Json.JObj [("v", Json.JInt v), ("iat", Json.JInt iat),
                                    ("exp", Json.JInt exp), ("d", Json.JObj fields)]) =>
              if v = 1 then finish (iat, SOME exp, fields) else NONE
          | _ => NONE
      end

    (* Try the keys in order. Malformed does not depend on the key, so it
       ends the search at once. *)
    fun verifyAny (keys, purpose, cookie) =
      let
        val ctx = context purpose
        fun go ([], _) = Error BadSignature
          | go (key :: rest, first) =
              (case Token.verifyWith {keys = [key], context = ctx} cookie of
                   Token.Ok payload => Ok (payload, not first)
                 | Token.Error Token.Malformed => Error Malformed
                 | Token.Error _ => go (rest, false))
      in
        case keys of
            [] =>
              (* still tell a malformed cookie from a well-formed one *)
              (case Token.verifyWith {keys = [], context = ctx} cookie of
                   Token.Error Token.Malformed => Error Malformed
                 | _ => Error BadSignature)
          | _ => go (keys, true)
      end

    fun inspectFor {keys, purpose} cookie =
      case verifyAny (keys, purpose, cookie) of
          Error e => Error e
        | Ok (payload, rotated) =>
            (case readEnvelope payload of
                 NONE => Error BadPayload
               | SOME (sess, iat, exp) =>
                   Ok { session = sess, issuedAt = iat, expires = exp
                      , rotated = rotated })

    fun decodeFor {keys, purpose, now : time, leeway : time, minIat : time option}
                  cookie =
      case inspectFor {keys = keys, purpose = purpose} cookie of
          Error e => Error e
        | Ok {session, issuedAt, expires, rotated} =>
            let
              val slack = if leeway < 0 then 0 else leeway
              val revoked = case minIat of SOME m => issuedAt < m | NONE => false
              val late = case expires of SOME e => now >= e + slack | NONE => false
            in
              if revoked then Error Revoked
              else if late then Error Expired
              else if issuedAt > now + slack then Error NotYetValid
              else Ok (session, rotated)
            end

    fun encodeAt {key, now, ttl} sess =
      encodeFor {key = key, purpose = "", now = now, ttl = ttl} sess

    fun decodeAt {key, now, leeway, minIat} cookie =
      case decodeFor { keys = [key], purpose = "", now = now, leeway = leeway
                     , minIat = minIat } cookie of
          Ok (sess, _) => Ok sess
        | Error e => Error e

    fun decodeAny keys {now, leeway, minIat} cookie =
      decodeFor { keys = keys, purpose = "", now = now, leeway = leeway
                , minIat = minIat } cookie
  end

  (* ----- the two backends behind SESSION_BACKEND ----- *)

  structure MemoryBackend =
  struct
    type session = session
    type time = time
    type state = { store : Memory.store, idle : time option
                 , absolute : time option, entropy : string }

    fun limits ({idle, absolute, ...} : state) now : Memory.limits =
      {now = now, idle = idle, absolute = absolute}

    fun read (st : state) now value = Memory.loadAt (#store st) (limits st now) value

    fun write (st as {store, idle, absolute, entropy} : state) now old sess =
      let
        val live = case old of
                       SOME id => isSome (Memory.loadAt store (limits st now) id)
                     | NONE => false
      in
        case (live, old) of
            (true, SOME id) =>
              (case Memory.saveExisting store id sess of
                   NONE => NONE
                 | SOME store' =>
                     SOME (id, { store = Memory.touch store' now id, idle = idle
                               , absolute = absolute, entropy = entropy }))
          | _ =>
              if String.size entropy < 16 then NONE
              else
                let
                  (* an expired session under the old id goes now *)
                  val store0 = case old of
                                   SOME id => Memory.destroy store id
                                 | NONE => store
                in
                  case Memory.createAt store0 now (String.substring (entropy, 0, 16)) sess of
                      NONE => NONE
                    | SOME (id, store') =>
                        SOME (id, { store = store', idle = idle, absolute = absolute
                                  , entropy = String.extract (entropy, 16, NONE) })
                end
      end

    fun drop ({store, idle, absolute, entropy} : state) value : state =
      { store = Memory.destroy store value, idle = idle, absolute = absolute
      , entropy = entropy }
  end

  structure CookieBackend =
  struct
    type session = session
    type time = time
    type state = { keys : string list, purpose : string, ttl : time option
                 , leeway : time, minIat : time option }

    fun read ({keys, purpose, leeway, minIat, ...} : state) now value =
      case SignedCookie.decodeFor { keys = keys, purpose = purpose, now = now
                                  , leeway = leeway, minIat = minIat } value of
          Ok (sess, _) => SOME sess
        | Error _ => NONE

    fun write (st as {keys, purpose, ttl, ...} : state) now (_ : string option) sess =
      case keys of
          [] => NONE
        | key :: _ =>
            SOME (SignedCookie.encodeFor { key = key, purpose = purpose
                                         , now = now, ttl = ttl } sess, st)

    fun drop (st : state) (_ : string) = st
  end
end
