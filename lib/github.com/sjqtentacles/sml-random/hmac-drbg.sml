(* hmac-drbg.sml

   structure HmacDrbg      HMAC_DRBG with SHA-256: NIST SP 800-90A Rev. 1
                           (June 2015), section 10.1.2
   structure SecureRandom  RandomFn (HmacDrbg): the token and draw functions
                           of `Random` over that generator

   This is the generator to use for session IDs, CSRF nonces, OAuth
   verifiers and other secrets. It is deterministic like everything else
   here: the unpredictability comes only from the entropy the caller passes
   to `instantiate`, which must be at least 32 bytes read from the operating
   system (for instance /dev/urandom) and never reused. The library reads no
   entropy itself.

   SHA-256 follows FIPS 180-4 and HMAC follows RFC 2104 / FIPS 198-1; both
   are implemented here so that the library keeps no dependencies, and are
   exported as `HmacDrbg.sha256` and `HmacDrbg.hmacSha256`.

   A state must never be used twice. `HmacDrbg.t` is an immutable value and
   every function returns the state to use next; a state that is used again
   (kept in a closure or a global, forgotten in a `val (tok, drbg) = ...`
   rebinding, copied to another process, or written to disk and read back)
   gives the same "secret" bytes again. Thread the returned state, and
   instantiate afresh from new entropy in every process.

   This is an implementation of the algorithm, not a validated module: it
   has had no FIPS 140 / CAVP validation, and the test suite holds one CAVP
   vector. There are no health tests and no prediction resistance mode.

   Not constant-time and not zeroizing: SML strings are immutable and garbage
   collected, so old key material may linger in memory. *)

signature HMAC_DRBG =
sig
  type t

  (* Raised by `generate` (and so by every SecureRandom function) once
     `reseedInterval` requests have been served since the last (re)seeding. *)
  exception ReseedRequired

  (* 10.1.2.3. `entropy` must be at least 32 bytes (the 256-bit security
     strength), and `entropy` and `nonce` together at least 48 bytes, else
     `Domain`. That is the nonce rule of section 8.6.7: either a nonce of at
     least 16 bytes (half the security strength), never repeated with the
     same entropy, or that many more bytes of entropy, in which case the
     nonce may be "". Lengths are all the library can check: the quality of
     the entropy and the uniqueness of the nonce are the caller's.
     `personalization` is optional and may be "". *)
  val instantiate : {entropy : string, nonce : string, personalization : string} -> t
  (* 10.1.2.4. Fresh entropy (at least 32 bytes, else `Domain`) and optional
     additional input; resets the reseed counter. *)
  val reseed : t -> {entropy : string, additional : string} -> t
  (* 10.1.2.5 without additional input: n bytes, 0 <= n <= 65536 (the 2^19-bit
     limit on one request), else `Domain`. The result is the bytes and the
     only state that may be used next. `generate g 0` is a request like any
     other (a literal reading of 10.1.2.5): it returns "", runs the update,
     adds one to the reseed counter and so changes what the next request
     returns. Some implementations (OpenSSL 3 for one) leave the state alone
     for an empty request, so a stream matches theirs only if no request is
     empty. *)
  val generate : t -> int -> string * t
  (* 10.1.2.5 with additional input. *)
  val generateWith : t -> {additional : string} -> int -> string * t
  (* `generate g 8` read as a big-endian word. *)
  val nextWord : t -> Word64.word * t

  (* Requests served since the last (re)seeding, plus one. *)
  val reseedCounter  : t -> LargeInt.int
  (* 2^48 (SP 800-90A table 2) unless lowered. *)
  val reseedInterval : t -> LargeInt.int
  (* A shorter interval, 1 to 2^48, else `Domain`. *)
  val withReseedInterval : t -> LargeInt.int -> t

  (* Raw bytes in, 32 raw bytes out. *)
  val sha256     : string -> string
  val hmacSha256 : {key : string, data : string} -> string
end

structure HmacDrbg :> HMAC_DRBG =
struct
  (* ---- SHA-256 (FIPS 180-4, sections 4.1.2, 4.2.2, 5.1.1, 5.3.3, 6.2) ---- *)

  type w32 = Word32.word

  val kTable : w32 vector = Vector.fromList
    [0wx428a2f98, 0wx71374491, 0wxb5c0fbcf, 0wxe9b5dba5, 0wx3956c25b, 0wx59f111f1, 0wx923f82a4, 0wxab1c5ed5,
     0wxd807aa98, 0wx12835b01, 0wx243185be, 0wx550c7dc3, 0wx72be5d74, 0wx80deb1fe, 0wx9bdc06a7, 0wxc19bf174,
     0wxe49b69c1, 0wxefbe4786, 0wx0fc19dc6, 0wx240ca1cc, 0wx2de92c6f, 0wx4a7484aa, 0wx5cb0a9dc, 0wx76f988da,
     0wx983e5152, 0wxa831c66d, 0wxb00327c8, 0wxbf597fc7, 0wxc6e00bf3, 0wxd5a79147, 0wx06ca6351, 0wx14292967,
     0wx27b70a85, 0wx2e1b2138, 0wx4d2c6dfc, 0wx53380d13, 0wx650a7354, 0wx766a0abb, 0wx81c2c92e, 0wx92722c85,
     0wxa2bfe8a1, 0wxa81a664b, 0wxc24b8b70, 0wxc76c51a3, 0wxd192e819, 0wxd6990624, 0wxf40e3585, 0wx106aa070,
     0wx19a4c116, 0wx1e376c08, 0wx2748774c, 0wx34b0bcb5, 0wx391c0cb3, 0wx4ed8aa4a, 0wx5b9cca4f, 0wx682e6ff3,
     0wx748f82ee, 0wx78a5636f, 0wx84c87814, 0wx8cc70208, 0wx90befffa, 0wxa4506ceb, 0wxbef9a3f7, 0wxc67178f2]

  fun rotr (x : w32, n) = Word32.orb (Word32.>> (x, n), Word32.<< (x, 0w32 - n))

  fun bigSigma0 x = Word32.xorb (rotr (x, 0w2), Word32.xorb (rotr (x, 0w13), rotr (x, 0w22)))
  fun bigSigma1 x = Word32.xorb (rotr (x, 0w6), Word32.xorb (rotr (x, 0w11), rotr (x, 0w25)))
  fun smallSigma0 x = Word32.xorb (rotr (x, 0w7), Word32.xorb (rotr (x, 0w18), Word32.>> (x, 0w3)))
  fun smallSigma1 x = Word32.xorb (rotr (x, 0w17), Word32.xorb (rotr (x, 0w19), Word32.>> (x, 0w10)))

  fun byteAt (s, i) : w32 = Word32.fromInt (Char.ord (String.sub (s, i)))

  fun wordAt (s, i) : w32 =
    Word32.orb (Word32.<< (byteAt (s, i), 0w24),
    Word32.orb (Word32.<< (byteAt (s, i + 1), 0w16),
    Word32.orb (Word32.<< (byteAt (s, i + 2), 0w8), byteAt (s, i + 3))))

  (* The message with the 1 bit, the zero fill and the 64-bit bit count. *)
  fun pad msg =
    let
      val n = String.size msg
      val zeros = (119 - n mod 64) mod 64
      val bits = Word64.fromInt n * 0w8
      fun lenByte i =
        Char.chr (Word64.toInt (Word64.andb (Word64.>> (bits, Word.fromInt (8 * (7 - i))), 0wxFF)))
    in
      String.concat [msg, "\128", CharVector.tabulate (zeros, fn _ => #"\000"),
                     CharVector.tabulate (8, lenByte)]
    end

  fun sha256 msg =
    let
      val m = pad msg
      val blocks = String.size m div 64
      val w = Array.array (64, 0w0 : w32)
      val h = Array.fromList
        [0wx6a09e667, 0wxbb67ae85, 0wx3c6ef372, 0wxa54ff53a,
         0wx510e527f, 0wx9b05688c, 0wx1f83d9ab, 0wx5be0cd19 : w32]
      fun fill (base, t) =
        if t = 64 then ()
        else
          ( Array.update (w, t,
              if t < 16 then wordAt (m, base + 4 * t)
              else smallSigma1 (Array.sub (w, t - 2)) + Array.sub (w, t - 7)
                   + smallSigma0 (Array.sub (w, t - 15)) + Array.sub (w, t - 16))
          ; fill (base, t + 1) )
      fun rounds (t, a, b, c, d, e, f, g, hh) =
        if t = 64 then
          ( Array.update (h, 0, Array.sub (h, 0) + a)
          ; Array.update (h, 1, Array.sub (h, 1) + b)
          ; Array.update (h, 2, Array.sub (h, 2) + c)
          ; Array.update (h, 3, Array.sub (h, 3) + d)
          ; Array.update (h, 4, Array.sub (h, 4) + e)
          ; Array.update (h, 5, Array.sub (h, 5) + f)
          ; Array.update (h, 6, Array.sub (h, 6) + g)
          ; Array.update (h, 7, Array.sub (h, 7) + hh) )
        else
          let
            val ch = Word32.xorb (Word32.andb (e, f), Word32.andb (Word32.notb e, g))
            val maj = Word32.xorb (Word32.andb (a, b),
                        Word32.xorb (Word32.andb (a, c), Word32.andb (b, c)))
            val t1 = hh + bigSigma1 e + ch + Vector.sub (kTable, t) + Array.sub (w, t)
            val t2 = bigSigma0 a + maj
          in
            rounds (t + 1, t1 + t2, a, b, c, d + t1, e, f, g)
          end
      fun block i =
        if i = blocks then ()
        else
          ( fill (64 * i, 0)
          ; rounds (0, Array.sub (h, 0), Array.sub (h, 1), Array.sub (h, 2), Array.sub (h, 3),
                    Array.sub (h, 4), Array.sub (h, 5), Array.sub (h, 6), Array.sub (h, 7))
          ; block (i + 1) )
      val () = block 0
      fun outByte i =
        Char.chr (Word32.toInt (Word32.andb
          (Word32.>> (Array.sub (h, i div 4), Word.fromInt (8 * (3 - i mod 4))), 0wxFF)))
    in
      CharVector.tabulate (32, outByte)
    end

  (* ---- HMAC (RFC 2104) -------------------------------------------------- *)

  fun xorPad (key, c : Word8.word) =
    CharVector.tabulate (64, fn i =>
      let val k = if i < String.size key then Word8.fromInt (Char.ord (String.sub (key, i))) else 0w0
      in Char.chr (Word8.toInt (Word8.xorb (k, c))) end)

  fun hmac (key, data) =
    let val key = if String.size key > 64 then sha256 key else key
    in sha256 (xorPad (key, 0wx5c) ^ sha256 (xorPad (key, 0wx36) ^ data)) end

  fun hmacSha256 {key, data} = hmac (key, data)

  (* ---- HMAC_DRBG (SP 800-90A Rev. 1, 10.1.2) ----------------------------- *)

  exception ReseedRequired

  type t = {k : string, v : string, counter : LargeInt.int, interval : LargeInt.int}

  val maxInterval : LargeInt.int = 281474976710656          (* 2^48 *)
  val maxRequest = 65536                                    (* 2^19 bits *)
  val minEntropy = 32                                       (* 256 bits *)
  val minSeed = 48                    (* entropy + nonce: 256 + 128 bits, 8.6.7 *)

  (* HMAC_DRBG_Update, 10.1.2.2 *)
  fun update (provided, k, v) =
    let
      val k1 = hmac (k, String.concat [v, "\000", provided])
      val v1 = hmac (k1, v)
    in
      if provided = "" then (k1, v1)
      else
        let
          val k2 = hmac (k1, String.concat [v1, "\001", provided])
        in
          (k2, hmac (k2, v1))
        end
    end

  fun instantiate {entropy, nonce, personalization} : t =
    if String.size entropy < minEntropy
       orelse (String.size entropy < minSeed
               andalso String.size nonce < minSeed - String.size entropy)
    then raise Domain
    else
      let
        val (k, v) =
          update (String.concat [entropy, nonce, personalization],
                  CharVector.tabulate (32, fn _ => #"\000"),
                  CharVector.tabulate (32, fn _ => #"\001"))
      in
        {k = k, v = v, counter = 1, interval = maxInterval}
      end

  fun reseed ({k, v, interval, ...} : t) {entropy, additional} : t =
    if String.size entropy < minEntropy then raise Domain
    else
      let val (k', v') = update (entropy ^ additional, k, v)
      in {k = k', v = v', counter = 1, interval = interval} end

  fun generateWith ({k, v, counter, interval} : t) {additional} n =
    if n < 0 orelse n > maxRequest then raise Domain
    else if counter > interval then raise ReseedRequired
    else
      let
        val (k, v) = if additional = "" then (k, v) else update (additional, k, v)
        fun loop (have, v, acc) =
          if have >= n then (v, acc)
          else let val v' = hmac (k, v) in loop (have + 32, v', v' :: acc) end
        val (v, parts) = loop (0, v, [])
        val out = String.concat (List.rev parts)
        val out = if String.size out = n then out else String.substring (out, 0, n)
        val (k', v') = update (additional, k, v)
      in
        (out, {k = k', v = v', counter = counter + 1, interval = interval})
      end

  fun generate g n = generateWith g {additional = ""} n

  fun nextWord g =
    let
      val (s, g') = generate g 8
      fun go (i, acc) =
        if i = 8 then acc
        else go (i + 1, Word64.orb (Word64.<< (acc, 0w8),
                                    Word64.fromInt (Char.ord (String.sub (s, i)))))
    in
      (go (0, 0w0), g')
    end

  fun reseedCounter ({counter, ...} : t) = counter
  fun reseedInterval ({interval, ...} : t) = interval
  fun withReseedInterval ({k, v, counter, ...} : t) i : t =
    if i < 1 orelse i > maxInterval then raise Domain
    else {k = k, v = v, counter = counter, interval = i}
end

structure SecureRandom = RandomFn (HmacDrbg)
