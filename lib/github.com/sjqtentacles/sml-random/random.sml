(* random.sml

   functor RandomFn        the draw and token layer over any 64-bit source
   structure Random        SplitMix64 with a fixed increment (the original)
   structure SplittableRandom
                           SplitMix64 with a per-generator increment and the
                           split of java.util.SplittableRandom

   SplitMix64 (Steele, Lea and Flood 2014). The state is a 64-bit word `s`.
   Each step adds the increment GOLDEN to `s`; the incremented value is the
   new state and its finalizing mix (mix64) is the output. *)

(* Word64 <-> LargeInt through 32-bit halves: Poly/ML 5.7.1 mishandles the
   top bit in some whole-word conversions. *)
structure RandomWord64Cvt =
struct
  val two32 : LargeInt.int = 4294967296
  fun toLarge (w : Word64.word) : LargeInt.int =
    Word64.toLargeInt (Word64.>> (w, 0w32)) * two32
    + Word64.toLargeInt (Word64.andb (w, 0wxFFFFFFFF))
  (* n mod 2^64, for any n *)
  fun fromLarge (n : LargeInt.int) : Word64.word =
    let
      val lo = n mod two32
      val hi = (n div two32) mod two32
    in
      Word64.orb (Word64.<< (Word64.fromLargeInt hi, 0w32), Word64.fromLargeInt lo)
    end
end

functor RandomFn (G : RANDOM_SOURCE) :> RANDOM_DRAWS where type t = G.t =
struct
  type t = G.t

  val nextWord = G.nextWord

  val allOnes : Word64.word = 0wxFFFFFFFFFFFFFFFF

  (* One uniform value below the non-zero word b: reject the top 2^64 mod b
     words so that the accepted count is a multiple of b. *)
  fun below (s, b : Word64.word) =
    let
      val limit = allOnes - ((0w0 - b) mod b)
      fun loop st =
        let val (w, st') = nextWord st
        in
          if Word64.<= (w, limit) then (w mod b, st') else loop st'
        end
    in
      loop s
    end

  fun nextInt s bound =
    if bound <= 0 then raise Domain
    else
      let val (w, s') = below (s, Word64.fromInt bound)
      in (Word64.toInt w, s') end

  val two53 = Real.fromLargeInt (IntInf.pow (2, 53))

  fun nextReal s =
    let val (w, s') = nextWord s
    in (Real.fromLargeInt (Word64.toLargeInt (Word64.>> (w, 0w11))) / two53, s') end

  fun nextByte s =
    let val (w, s') = nextWord s
    in (Char.chr (Word64.toInt (Word64.andb (w, 0wxFF))), s') end

  fun bytes s n =
    let
      fun loop 0 st acc = (String.implode (List.rev acc), st)
        | loop k st acc =
            let val (c, st') = nextByte st in loop (k - 1) st' (c :: acc) end
    in
      if n < 0 then raise Domain else loop n s []
    end

  fun token s alphabet n =
    let
      val m = String.size alphabet
    in
      if m = 0 orelse n < 0 then raise Domain
      else
        let
          val b = Word64.fromInt m
          fun loop 0 st acc = (String.implode (List.rev acc), st)
            | loop k st acc =
                let val (w, st') = below (st, b)
                in loop (k - 1) st' (String.sub (alphabet, Word64.toInt w) :: acc) end
        in
          loop n s []
        end
    end

  val hexLower    = "0123456789abcdef"
  val digits      = "0123456789"
  val base62      = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz"
  val base64url   = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  val crockford32 = "0123456789ABCDEFGHJKMNPQRSTVWXYZ"

  fun hexToken s n = token s hexLower n

  (* --- draws ---------------------------------------------------------- *)

  fun nextBool s =
    let val (w, s') = nextWord s
    in (Word64.>> (w, 0w63) = 0w1, s') end

  fun nextWord32 s =
    let val (w, s') = nextWord s
    in (Word32.fromLarge (Word64.toLarge (Word64.>> (w, 0w32))), s') end

  val two64 : LargeInt.int = RandomWord64Cvt.two32 * RandomWord64Cvt.two32

  fun nextLargeInt s (bound : LargeInt.int) =
    if bound <= 0 then raise Domain
    else if bound < two64 then
      let val (w, s') = below (s, RandomWord64Cvt.fromLarge bound)
      in (RandomWord64Cvt.toLarge w, s') end
    else
      let
        val k = IntInf.log2 (bound - 1) + 1
        val nwords = (k + 63) div 64
        val drop = Word.fromInt (nwords * 64 - k)
        (* n words, most significant first, as one number. The words are
           joined by halves, so the shifts cost O(n log n) word operations in
           all and the recursion is log2 n deep; adding one word at a time
           to a growing number would cost O(n^2). *)
        fun gather (n, st) =
          if n = 1 then
            let val (w, st') = nextWord st
            in (RandomWord64Cvt.toLarge w, st') end
          else
            let
              val low = n div 2
              val (a, st1) = gather (n - low, st)
              val (b, st2) = gather (low, st1)
            in
              (IntInf.<< (a, Word.fromInt (64 * low)) + b, st2)
            end
        fun loop st =
          let
            val (v, st') = gather (nwords, st)
            val v = IntInf.~>> (v, drop)
          in
            if v < bound then (v, st') else loop st'
          end
      in
        loop s
      end

  fun nextIntRange s (lo, hi) =
    if lo >= hi then raise Domain
    else
      let
        val l = Int.toLarge lo
        val (off, s') = nextLargeInt s (Int.toLarge hi - l)
      in
        (Int.fromLarge (l + off), s')
      end

  fun choose s v =
    let val n = Vector.length v
    in
      if n = 0 then raise Domain
      else let val (i, s') = nextInt s n in (Vector.sub (v, i), s') end
    end

  fun swap (a, i, j) =
    if i = j then ()
    else
      let val x = Array.sub (a, i)
      in Array.update (a, i, Array.sub (a, j)); Array.update (a, j, x) end

  fun shuffle s xs =
    let
      val a = Array.fromList xs
      fun loop (i, st) =
        if i < 1 then st
        else
          let val (j, st') = nextInt st (i + 1)
          in swap (a, i, j); loop (i - 1, st') end
      val s' = loop (Array.length a - 1, s)
    in
      (Array.foldr (op ::) [] a, s')
    end

  fun sample s k xs =
    let
      val a = Array.fromList xs
      val n = Array.length a
      fun loop (i, st) =
        if i >= k then st
        else
          let val (j, st') = nextInt st (n - i)
          in swap (a, i, i + j); loop (i + 1, st') end
      fun front (i, acc) = if i < 0 then acc else front (i - 1, Array.sub (a, i) :: acc)
    in
      if k < 0 orelse k > n then raise Domain
      else
        let val s' = loop (0, s)
        in (front (k - 1, []), s') end
    end

  (* --- tokens --------------------------------------------------------- *)

  fun tokenLength alphabet bits =
    let
      val m = String.size alphabet
    in
      if m < 2 orelse bits > 4096 then raise Domain
      else if bits <= 0 then 0
      else
        let
          val fl = IntInf.log2 (Int.toLarge m)          (* floor (log2 m) >= 1 *)
          val target = IntInf.<< (1, Word.fromInt bits)
          (* b^e by squaring: IntInf.pow is linear in e on Poly/ML *)
          fun power (b : LargeInt.int, e, acc : LargeInt.int) =
            if e = 0 then acc
            else if e = 1 then acc * b
            else power (b * b, e div 2, if e mod 2 = 1 then acc * b else acc)
          fun enough n = power (Int.toLarge m, n, 1) >= target
          (* m >= 2^fl, so ceil (bits / fl) is enough; m < 2^(fl + 1), so
             nothing under ceil (bits / (fl + 1)) is. *)
          fun search (lo, hi) =          (* least n in [lo, hi], enough hi *)
            if lo >= hi then hi
            else
              let val mid = lo + (hi - lo) div 2
              in if enough mid then search (lo, mid) else search (mid + 1, hi) end
        in
          search ((bits - 1) div (fl + 1) + 1, (bits - 1) div fl + 1)
        end
    end

  fun tokenBits s alphabet bits = token s alphabet (tokenLength alphabet bits)

  fun numericCode s n = token s digits n

  (* Peel `take` units of `width` bits off the top of w onto acc. *)
  fun peel (w, width, take, f, acc) =
    let
      val mask = Word64.<< (0w1, width) - 0w1
      fun go (i, sh, acc) =
        if i = take then acc
        else go (i + 1, sh - width,
                 f (Word64.toInt (Word64.andb (Word64.>> (w, sh), mask))) :: acc)
    in
      go (0, 0w64 - width, acc)
    end

  fun packed (width, per, f) s n =
    let
      fun loop (k, st, acc) =
        if k = 0 then (String.implode (List.rev acc), st)
        else
          let
            val (w, st') = nextWord st
            val take = if k < per then k else per
          in
            loop (k - take, st', peel (w, width, take, f, acc))
          end
    in
      if n < 0 then raise Domain else loop (n, s, [])
    end

  fun packedBytes s n = packed (0w8, 8, Char.chr) s n
  fun packedHexToken s n = packed (0w4, 16, fn i => String.sub (hexLower, i)) s n
end

structure Random :> RANDOM_PLUS =
struct
  type t = Word64.word

  val golden : Word64.word = 0wx9E3779B97F4A7C15

  val xorb = Word64.xorb
  val andb = Word64.andb
  infix 5 andb
  infix 4 xorb
  fun >> (a, b) = Word64.>> (a, b)
  infix 6 >>
  val op ++ = Word64.+
  val op ** = Word64.*
  infix 6 ++
  infix 7 **

  fun fromSeed s = s
  (* Word64.fromInt of a negative loses the top bit on Poly/ML 5.7.1, so only
     non-negative values are converted: n = notb (~n - 1) in two's complement. *)
  fun fromInt n =
    if n >= 0 then Word64.fromInt n
    else Word64.notb (Word64.fromInt (~(n + 1)))

  (* mix64 finalizer from SplitMix64. *)
  fun mix z0 =
    let
      val z1 = (z0 xorb (z0 >> 0w30)) ** 0wxBF58476D1CE4E5B9
      val z2 = (z1 xorb (z1 >> 0w27)) ** 0wx94D049BB133111EB
    in
      z2 xorb (z2 >> 0w31)
    end

  fun nextWord s =
    let val s' = s ++ golden
    in (mix s', s') end

  (* Derive a fresh seed for splitting by mixing differently. *)
  fun split s =
    let
      val (w1, s1) = nextWord s
      val (w2, s2) = nextWord s1
    in
      (fromSeed (mix w1), fromSeed (mix (w2 xorb golden)))
    end

  fun nextReal s =
    let
      val (w, s') = nextWord s
      (* top 53 bits -> [0,1) *)
      val mant = Word64.toLargeInt (w >> 0w11)
      val denom = IntInf.pow (2, 53)
    in
      (Real.fromLargeInt mant / Real.fromLargeInt denom, s')
    end

  fun nextInt s bound =
    if bound <= 0 then raise Domain
    else
      let
        val b = Word64.fromInt bound
        (* rejection sampling to avoid modulo bias: drop the top 2^64 mod b
           words, so the number of accepted words is a multiple of b *)
        val limit = 0wxFFFFFFFFFFFFFFFF - ((0w0 - b) mod b)
        fun loop st =
          let val (w, st') = nextWord st
          in
            if Word64.<= (w, limit) then (Word64.toInt (w mod b), st')
            else loop st'
          end
      in
        loop s
      end

  fun nextByte s =
    let val (w, s') = nextWord s
    in (Char.chr (Word64.toInt (w andb 0wxFF)), s') end

  fun bytes s n =
    let
      fun loop 0 st acc = (String.implode (List.rev acc), st)
        | loop k st acc =
            let val (c, st') = nextByte st in loop (k - 1) st' (c :: acc) end
    in
      if n < 0 then raise Domain else loop n s []
    end

  fun token s alphabet n =
    let
      val m = String.size alphabet
    in
      if m = 0 then raise Domain
      else if n < 0 then raise Domain
      else
        let
          fun loop 0 st acc = (String.implode (List.rev acc), st)
            | loop k st acc =
                let val (i, st') = nextInt st m
                in loop (k - 1) st' (String.sub (alphabet, i) :: acc) end
        in
          loop n s []
        end
    end

  fun hexToken s n = token s "0123456789abcdef" n

  (* --- added after the first release; nothing above is changed --------- *)

  fun toSeed (s : t) = s
  fun eq (a : t, b : t) = a = b

  fun fromString str =
    let
      val n = String.size str
      (* bytes [i, i + 8) little-endian, zero-padded past the end *)
      fun chunk (i, j, sh, acc) =
        if j = 8 orelse i + j >= n then acc
        else chunk (i, j + 1, sh + 0w8,
                    Word64.orb (acc, Word64.<< (Word64.fromInt (Char.ord (String.sub (str, i + j))), sh)))
      fun loop (i, h) =
        if i >= n then h
        else loop (i + 8, mix ((h xorb chunk (i, 0, 0w0, 0w0)) ++ golden))
    in
      loop (0, mix (Word64.fromInt n ++ golden))
    end

  fun advance s n = s ++ RandomWord64Cvt.fromLarge n ** golden

  structure Draws = RandomFn (struct type t = t val nextWord = nextWord end)
  val nextBool = Draws.nextBool
  val nextWord32 = Draws.nextWord32
  val nextLargeInt = Draws.nextLargeInt
  val nextIntRange = Draws.nextIntRange
  val choose = Draws.choose
  val shuffle = Draws.shuffle
  val sample = Draws.sample
  val hexLower = Draws.hexLower
  val digits = Draws.digits
  val base62 = Draws.base62
  val base64url = Draws.base64url
  val crockford32 = Draws.crockford32
  val tokenLength = Draws.tokenLength
  val tokenBits = Draws.tokenBits
  val numericCode = Draws.numericCode
  val packedBytes = Draws.packedBytes
  val packedHexToken = Draws.packedHexToken
end

structure SplittableRandom :> SPLITTABLE_RANDOM =
struct
  structure Core =
  struct
    type t = Word64.word * Word64.word        (* seed, odd gamma *)

    val golden : Word64.word = 0wx9E3779B97F4A7C15

    fun mix64 z0 =
      let
        val z1 = Word64.xorb (z0, Word64.>> (z0, 0w30)) * 0wxBF58476D1CE4E5B9
        val z2 = Word64.xorb (z1, Word64.>> (z1, 0w27)) * 0wx94D049BB133111EB
      in
        Word64.xorb (z2, Word64.>> (z2, 0w31))
      end

    fun nextWord ((s, g) : t) =
      let val s' = s + g
      in (mix64 s', (s', g)) end
  end
  open Core

  fun popCount (w : Word64.word) =
    let fun go (w, n) = if w = 0w0 then n else go (Word64.andb (w, w - 0w1), n + 1)
    in go (w, 0) end

  (* After `mixGamma` of java.util.SplittableRandom: MurmurHash3's 64-bit
     finalizer, forced odd; a gamma whose neighbouring bits seldom differ
     (fewer than 24 01 and 10 pairs) is a weak increment and is flipped. *)
  fun mixGamma z0 =
    let
      val z1 = Word64.xorb (z0, Word64.>> (z0, 0w33)) * 0wxFF51AFD7ED558CCD
      val z2 = Word64.xorb (z1, Word64.>> (z1, 0w33)) * 0wxC4CEB9FE1A85EC53
      val z3 = Word64.orb (Word64.xorb (z2, Word64.>> (z2, 0w33)), 0w1)
    in
      if popCount (Word64.xorb (z3, Word64.>> (z3, 0w1))) < 24
      then Word64.xorb (z3, 0wxAAAAAAAAAAAAAAAA)
      else z3
    end

  fun fromSeed s : t = (s, golden)
  fun fromInt n = fromSeed (Random.toSeed (Random.fromInt n))
  fun fromString str = fromSeed (Random.toSeed (Random.fromString str))

  fun toWords (g : t) = g
  fun fromWords (s, g) : t = (s, Word64.orb (g, 0w1))
  fun eq (a : t, b : t) = a = b
  fun advance ((s, g) : t) n : t = (s + RandomWord64Cvt.fromLarge n * g, g)

  fun split ((s, g) : t) : t * t =
    let
      val s1 = s + g
      val s2 = s1 + g
    in
      ((s2, g), (mix64 s1, mixGamma s2))
    end

  fun splits g n =
    let
      fun loop (0, g, acc) = (List.rev acc, g)
        | loop (k, g, acc) =
            let val (g', c) = split g in loop (k - 1, g', c :: acc) end
    in
      if n < 0 then raise Domain else loop (n, g, [])
    end

  structure Draws = RandomFn (Core)
  open Draws
end
