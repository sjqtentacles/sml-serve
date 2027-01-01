(* random.sig

   A small, deterministic, splittable pseudo-random generator based on
   SplitMix64 (Steele, Lea & Flood 2014). Suitable for non-cryptographic
   needs -- test fixtures, simulation, jitter, sampling -- where
   reproducibility from a seed matters and OS entropy is undesirable in a pure
   core.

   NOT a cryptographically secure RNG, however it is seeded. The state is one
   64-bit word and the output function is invertible, so a single `nextWord`
   output reveals every earlier and later value. Never use it for session IDs,
   CSRF nonces, OAuth verifiers, keys or any other secret: take those bytes
   directly from the operating system's entropy source, or feed such entropy
   to `HmacDrbg.instantiate` (hmac-drbg.sml) and draw through `SecureRandom`,
   which offers the same token functions over HMAC_DRBG.

   Exceptions. `nextInt` raises `Domain` when the bound is not positive,
   `bytes` and `token` raise `Domain` on a negative length, and `token` raises
   `Domain` on an empty alphabet. Nothing else is raised.

   Words consumed (the reproducibility contract). `nextWord`, `nextReal` and
   `nextByte` take exactly one word. `nextInt` takes one word per attempt and
   retries only when the word falls in the top `2^64 mod bound` values, so a
   power-of-two bound always takes exactly one. `bytes g n` takes n words,
   `token g a n` and `hexToken g n` make n `nextInt` draws, and `split` takes
   two words.

   The state is immutable: each step returns a value and the next state, so
   generators can be freely copied, replayed, and `split` into independent
   streams. *)

signature RANDOM =
sig
  type t

  (* Create a generator from a 64-bit seed. *)
  val fromSeed : Word64.word -> t
  (* Convenience: seed from an int. *)
  val fromInt  : int -> t

  (* Next 64-bit word and the advanced generator. *)
  val nextWord : t -> Word64.word * t
  (* Next non-negative int in [0, bound) (bound must be > 0) and the advanced
     generator. Unbiased via rejection. *)
  val nextInt  : t -> int -> int * t
  (* Next real in [0.0, 1.0). *)
  val nextReal : t -> real * t
  (* Next single byte char (0..255). *)
  val nextByte : t -> char * t

  (* A pseudo-random string of n bytes (each 0..255). *)
  val bytes    : t -> int -> string * t
  (* A pseudo-random string of n characters drawn from the given alphabet
     (alphabet must be non-empty). For non-secret identifiers only. *)
  val token    : t -> string -> int -> string * t
  (* A hex token of n hex characters. Not a secret: see above. *)
  val hexToken : t -> int -> string * t

  (* Split into two independent generators. *)
  val split    : t -> t * t
end

(* ------------------------------------------------------------------------
   Everything below was added after the first release. `signature RANDOM`
   above is unchanged, and `RANDOM_PLUS` is a superset of it. *)

(* The least a generator must offer to get the draw and token layer from
   `RandomFn`: an immutable state and a step giving 64 uniform bits. *)
signature RANDOM_SOURCE =
sig
  type t
  val nextWord : t -> Word64.word * t
end

(* The draw and token layer, as produced by `functor RandomFn` for any
   RANDOM_SOURCE. The first seven values have the types and, over the
   SplitMix64 source, the exact outputs of the functions of the same name in
   `Random`.

   Whatever the source raises (for instance `HmacDrbg.ReseedRequired`) passes
   through unchanged. Apart from that, the only exception is `Domain`, raised
   as described at each value. *)
signature RANDOM_DRAWS =
sig
  type t

  val nextWord : t -> Word64.word * t
  (* [0, bound); `Domain` unless bound > 0. One word per attempt; a word is
     rejected only when it lies in the top `2^64 mod bound` values. *)
  val nextInt  : t -> int -> int * t
  (* [0.0, 1.0): the top 53 bits of one word, divided by 2^53. Exact, so the
     bits are the same on every compiler. *)
  val nextReal : t -> real * t
  (* The low 8 bits of one word. *)
  val nextByte : t -> char * t
  (* n bytes, one word each; `Domain` if n < 0. *)
  val bytes    : t -> int -> string * t
  (* n characters of the alphabet, one `nextInt` draw each; `Domain` if the
     alphabet is empty or n < 0. *)
  val token    : t -> string -> int -> string * t
  (* `token` over "0123456789abcdef". *)
  val hexToken : t -> int -> string * t

  (* --- draws ---------------------------------------------------------- *)

  (* The top bit of one word. *)
  val nextBool   : t -> bool * t
  (* The high 32 bits of one word. *)
  val nextWord32 : t -> Word32.word * t
  (* Uniform in [0, bound) for any positive bound, however large; `Domain`
     unless bound > 0. Below 2^64 this is the `nextInt` method (and gives the
     same values from the same state). From 2^64 up, with k the bit length of
     bound - 1, each attempt takes ceil (k / 64) words, most significant
     first, keeps the top k bits and retries when that is not below bound
     (under two attempts on average). The cost is that of the words plus
     O(k log k) bit operations to join them. *)
  val nextLargeInt : t -> LargeInt.int -> LargeInt.int * t
  (* Uniform in the half-open range [lo, hi); `Domain` unless lo < hi. The
     span is computed in `LargeInt`, so (valOf Int.minInt, valOf Int.maxInt)
     is fine. Equal to lo + nextLargeInt (hi - lo). *)
  val nextIntRange : t -> int * int -> int * t
  (* One element of a non-empty vector, by one `nextInt` draw; `Domain` if the
     vector is empty. *)
  val choose  : t -> 'a vector -> 'a * t
  (* A uniform permutation (Fisher-Yates, Knuth's Algorithm P, TAOCP 3.4.2):
     for i from n - 1 down to 1, swap positions i and `nextInt (i + 1)`.
     Takes n - 1 draws; linear time and space. *)
  val shuffle : t -> 'a list -> 'a list * t
  (* `sample g k xs` is k elements of xs without replacement, every ordered
     k-subset being equally likely: the first k steps of a Fisher-Yates
     shuffle, step i (from 0) swapping position i with
     i + `nextInt (n - i)`. Takes k draws. `Domain` unless 0 <= k <= n. *)
  val sample  : t -> int -> 'a list -> 'a list * t

  (* --- tokens --------------------------------------------------------- *)

  (* Alphabets without repeated characters. `crockford32` is Crockford's
     base-32 digit set (no I, L, O, U); `base64url` is the URL-safe set of
     RFC 4648 section 5 in table order. *)
  val hexLower    : string   (* 16: 0-9 a-f *)
  val digits      : string   (* 10: 0-9 *)
  val base62      : string   (* 62: 0-9 A-Z a-z *)
  val base64url   : string   (* 64: A-Z a-z 0-9 - _ *)
  val crockford32 : string   (* 32: 0-9 A-Z less I L O U *)

  (* `tokenLength alphabet bits` is the least n with size^n >= 2^bits, i.e.
     the shortest token whose entropy, n * log2 size, reaches `bits`. Computed
     exactly in integers. 0 when bits <= 0. `Domain` if the alphabet has
     fewer than two characters or bits > 4096. The entropy figure assumes
     the alphabet's characters are distinct; a repeated character makes some
     tokens likelier and so lowers it. *)
  val tokenLength : string -> int -> int
  (* `token g alphabet (tokenLength alphabet bits)`. The bits are only as
     unpredictable as the source: 64 at most for SplitMix64. *)
  val tokenBits   : t -> string -> int -> string * t
  (* An n-digit decimal code, leading zeros kept: `token g digits n`. *)
  val numericCode : t -> int -> string * t

  (* `bytes` and `hexToken` spend a whole word on each byte or digit. These
     use every bit: 8 bytes, or 16 hex digits, per word, most significant
     first; a final part-word gives up its leading bytes or digits and the
     rest is dropped. They consume ceil (n / 8) and ceil (n / 16) words, and
     `packedHexToken g n` is the first n digits of the lower-case hex of
     `packedBytes g (ceil (n / 2))`. Their output differs from that of
     `bytes` and `hexToken`. `Domain` if n < 0. *)
  val packedBytes    : t -> int -> string * t
  val packedHexToken : t -> int -> string * t
end

(* `Random` as it is today: everything in RANDOM, the draw and token layer,
   and access to the state. *)
signature RANDOM_PLUS =
sig
  include RANDOM_DRAWS

  val fromSeed : Word64.word -> t
  val fromInt  : int -> t
  (* Two generators made from two words of the parent, which should not be
     used again. Both children keep the one fixed increment, so they walk the
     same 2^64 cycle from different points; see `SplittableRandom.split` for
     the split of java.util.SplittableRandom, which gives each child its own
     increment. *)
  val split    : t -> t * t

  (* The state: `fromSeed (toSeed g)` continues exactly where g stood. *)
  val toSeed : t -> Word64.word
  val eq     : t * t -> bool
  (* A generator from any string, for named streams ("user-fixtures",
     "shard/17"). The bytes are absorbed 8 at a time, little-endian, the last
     chunk zero-padded: h starts as mix64 (len + GOLDEN) and each chunk c
     gives h := mix64 ((h xor c) + GOLDEN). Strings of one length up to 8
     bytes never collide; others collide with probability about 2^-64. Not a
     key derivation function. *)
  val fromString : string -> t
  (* `advance g n` is g after n steps, in constant time; n may be negative
     (that steps back) or exceed 2^64 (the cycle length; n is reduced). *)
  val advance : t -> LargeInt.int -> t
end

(* SplitMix (Steele, Lea and Flood, "Fast splittable pseudorandom number
   generators", OOPSLA 2014) in the form of java.util.SplittableRandom (the
   JDK's choice of mixers; not checked against the paper's own listing): the
   state is a seed and an odd increment ("gamma"); words come from the seed
   through the mix64 of `Random` (Stafford's variant 13); `split` gives the
   child a seed mixed that way and a gamma of its own from `mixGamma`
   (MurmurHash3's finalizer constants, forced odd, flipped when it has fewer
   than 24 bit transitions).
   Not compared against a running JDK.

   A generator made by `fromSeed` uses the golden gamma and produces exactly
   the words of `Random.fromSeed` with the same seed. Not cryptographically
   secure, for the same reason as `Random`. *)
signature SPLITTABLE_RANDOM =
sig
  include RANDOM_DRAWS

  val fromSeed   : Word64.word -> t
  val fromInt    : int -> t
  (* Same seed as `Random.fromString`, golden gamma. *)
  val fromString : string -> t

  (* (seed, gamma). `fromWords` forces the gamma odd by setting its low bit,
     so `fromWords (toWords g)` is g. *)
  val toWords   : t -> Word64.word * Word64.word
  val fromWords : Word64.word * Word64.word -> t
  val eq        : t * t -> bool
  val advance   : t -> LargeInt.int -> t

  (* `split g` is (g', child): g' is g advanced two steps and is the parent's
     continuation; child has seed mix64 (s + gamma) and gamma
     mixGamma (s + 2 * gamma), where mixGamma is the MurmurHash3 64-bit
     finalizer with the low bit set, xored with 0xAAAAAAAAAAAAAAAA when
     z xor (z >> 1) has fewer than 24 one bits. *)
  val split  : t -> t * t
  (* `splits g n` is n children by n successive splits, in order, and the
     parent's continuation; `Domain` if n < 0. *)
  val splits : t -> int -> t list * t
end
