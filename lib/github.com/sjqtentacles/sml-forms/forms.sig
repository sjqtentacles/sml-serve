(* forms.sig

   Decode form/query/JSON inputs into typed values with a validation
   applicative that *accumulates* errors (rather than failing on the first).

   The core is `'a validation = Valid of 'a | Invalid of error list`. Field
   readers pull a named value from a source and coerce it; `and2`/`and3`/...
   combine independent readers, collecting every field error before reporting.

   Sources are normalized to `(string -> string option)` lookups, so the same
   readers work over `application/x-www-form-urlencoded` bodies, query strings,
   or flattened JSON objects. *)

(* A richer input than `Forms.source`: it keeps every value of a repeated
   key, can list its keys, and can be narrowed to the keys under a prefix.
   Available as `Forms.Source` and, for short, as `FormSource`.

   Keys of nested input are written as dotted paths: `user.address.city`,
   `items.0.name`. No escaping is applied, so a key that itself contains a
   "." cannot be told from a path.

   Building a value sorts the distinct keys once: O(b log n) for n pairs
   with b bytes of keys, where the key of a JSON array counts once however
   many elements it has. `get`, `getAll` and `has` are then O(log n)
   comparisons of keys. *)
signature FORM_SOURCE =
sig
  type t

  val empty : t

  (* Every pair is kept, in order; a key may occur more than once. *)
  val fromPairs : (string * string) list -> t

  (* Parse "a=1&a=2&b=3" (no leading "?") with sml-uri's `Query.parse`;
     repeated keys keep all their values. *)
  val fromUrlEncoded : string -> t

  (* As `fromUrlEncoded`, with every key passed through `bracketKey`, so
     "user[address][city]=Oslo&tags[]=a&tags[]=b" has the keys
     `user.address.city` and `tags` (twice). *)
  val fromUrlEncodedNested : string -> t

  (* Rewrite a bracketed key to a dotted one: "a[b][c]" -> "a.b.c",
     "items[0][name]" -> "items.0.name", "tags[]" -> "tags". A key that is
     not of the form  head ("[" segment "]")*  with a non-empty head, no
     bracket inside a segment, and an empty segment only in the last pair
     of brackets, is returned unchanged ("a[b", "a[b]c", "[a]", "a[][b]",
     "a]"). *)
  val bracketKey : string -> string

  (* The members of a JSON object that are strings, numbers or booleans,
     as text (numbers as `Forms.fromJson` writes them, but see below). A
     member that is an array gives one value for each of its scalar elements, so
     {"tag":["a","b"]} reads like "tag=a&tag=b". `null`, nested objects, and
     nulls, arrays and objects inside an array give nothing. Members with
     the same key all contribute, in order. Not an object: `empty`.

     `toSource (fromJson j) k` equals `Forms.fromJson j k` unless the first
     member named k is null, an array or an object (`Forms.fromJson` then
     answers NONE and does not look further). One more exception: on
     Poly/ML `Forms.fromJson` writes wrong digits or a stray ".0" for some
     reals from about 1e99 up; the text here is the same, and exact, on
     both compilers. *)
  val fromJson : Json.json -> t

  (* As `fromJson`, descending into nested values: a member `k` of the
     object at path `p` is at `p.k`, and element number i (from 0) of an
     array at `p` is at `p.i` when it is an object or an array. Scalar
     elements of an array stay values of `p` itself, as in `fromJson`.
     {"user":{"name":"ada"},"items":[{"n":1},{"n":2}],"tags":["a","b"]}
     has the pairs user.name=ada, items.0.n=1, items.1.n=2, tags=a, tags=b.
     Uses no stack in proportion to the nesting depth.

     Dotted keys repeat the names of every enclosing object, so a small
     document (one long name over many members, or deep nesting with a value
     at each level) can have keys far larger than itself. NONE when the keys
     would take more than `maxKeyBytes` bytes in all; the keys of one array's
     scalars count once. Work and memory are so bounded by the document size
     plus that limit. A non-object gives SOME `empty`. `Forms.nestedJson` is
     the same with a `validation` result. *)
  val fromJsonNested : Json.json -> t option
  (* The same with a limit of your own, in bytes. *)
  val fromJsonNestedMax : int -> Json.json -> t option
  (* 8388608 (8 MiB). *)
  val maxKeyBytes : int

  (* First value of a key. *)
  val get    : t -> string -> string option
  (* All values of a key, in input order; [] when absent. *)
  val getAll : t -> string -> string list
  val has    : t -> string -> bool
  (* The distinct keys, each at the place of its first occurrence. *)
  val keys   : t -> string list
  (* All pairs, in input order. Values of one JSON array share one key
     string, so a list that is small in memory can be very long once printed
     or passed to `fromPairs`. *)
  val toPairs : t -> (string * string) list
  (* Number of pairs. *)
  val size   : t -> int

  (* `get` as a plain lookup, for the readers of `Forms`. *)
  val toSource : t -> string -> string option

  (* `within "user" t` holds the pairs of `t` whose key starts with "user.",
     with that prefix removed, in their original order; a pair whose key is
     exactly "user" is kept under the empty key "". A pair whose key is
     exactly "user." is left out: no name leads to it, as with
     `Forms.within`. Costs O(log n) plus
     O(m log m) for the m pairs kept, so narrowing to each of many small
     groups in turn is not quadratic. *)
  val within : string -> t -> t

  (* The numbers i for which `t` has a key `name.i` or `name.i.<more>`, in
     increasing order without repeats. Only plain decimal indices count: no
     sign, no leading zero (except "0" itself), at most 9 digits; other
     keys are skipped without an error, which `Forms.rejectUnknown` can
     report. Gaps are possible: keys items.0.x and items.5.x give [0, 5]. *)
  val indices : t -> string -> int list
end

signature FORMS =
sig
  type error = { field : string, message : string }

  datatype 'a validation = Valid of 'a | Invalid of error list

  type source = string -> string option   (* field name -> raw value *)

  (* Build a source from key/value pairs (first value wins). *)
  val fromPairs : (string * string) list -> source
  (* Parse "a=1&b=2" (urlencoded) into a source via sml-uri. *)
  val fromUrlEncoded : string -> source
  (* Build a source from a flat JSON object's string/number/bool members.
     Numbers are rendered with a leading `-` when negative; a real keeps its
     value, e.g. "3.5", "1e-20". *)
  val fromJson : Json.json -> source
  (* The same source with empty and whitespace-only values reported as absent.
     A browser submits an untouched text input as "name=", so wrap the source
     of an HTML form in this to make `string` reject such a field, `optional`
     yield NONE and `default` apply. *)
  val blankAsMissing : source -> source

  (* Field readers. Each yields a `validation`. "Required" means the field is
     present: an empty value counts unless the source is `blankAsMissing`. *)
  val string  : source -> string -> string validation        (* required *)
  val int     : source -> string -> int validation           (* required, strict *)
  val bool    : source -> string -> bool validation
  val optional : source -> string -> string option validation (* always Valid *)
  val default : string -> source -> string -> string validation

  (* Applicative combinators (errors accumulate). *)
  val map  : ('a -> 'b) -> 'a validation -> 'b validation
  val and2 : 'a validation * 'b validation -> ('a * 'b) validation
  val and3 : 'a validation * 'b validation * 'c validation -> ('a * 'b * 'c) validation
  val and4 : 'a validation * 'b validation * 'c validation * 'd validation
             -> ('a * 'b * 'c * 'd) validation

  (* Lift a pure value / a single error. *)
  val pure  : 'a -> 'a validation
  val fail  : string -> string -> 'a validation   (* field, message *)

  val isValid : 'a validation -> bool
  val errors  : 'a validation -> error list

  (* ================================================================
     Everything below was added after the first release. Nothing above
     changed. *)

  (* ---- repeated and nested input ---- *)

  structure Source : FORM_SOURCE

  (* ---- more combinators ---- *)

  (* Apply a validated function to a validated argument; errors of both
     sides accumulate, function side first:
     `ap (ap (pure (fn a => fn b => (a, b))) va) vb`. *)
  val ap : ('a -> 'b) validation -> 'a validation -> 'b validation

  (* Dependent step: runs the function only on a `Valid`, so it stops at the
     first failure and does NOT accumulate. For checks that need an earlier
     value. *)
  val andThen : ('a -> 'b validation) -> 'a validation -> 'b validation

  (* All valid, or all the errors in list order; one `Invalid []` makes the
     result `Invalid`, as in `and2`. Linear in the total size;
     tail recursive. `traverse f xs = sequence (List.map f xs)`, with `f`
     applied left to right. *)
  val sequence : 'a validation list -> 'a list validation
  val traverse : ('a -> 'b validation) -> 'a list -> 'b list validation

  (* The first if it is valid, else the second if that is valid, else the
     errors of both (first's first). *)
  val orElse : 'a validation * 'a validation -> 'a validation

  (* Rewrite every error of an `Invalid`; a `Valid` is returned as it is. *)
  val mapError : (error -> error) -> 'a validation -> 'a validation

  (* Destructor: `fold onValid onInvalid v`. *)
  val fold : ('a -> 'b) -> (error list -> 'b) -> 'a validation -> 'b

  val toOption : 'a validation -> 'a option

  val and5 : 'a validation * 'b validation * 'c validation * 'd validation
             * 'e validation -> ('a * 'b * 'c * 'd * 'e) validation
  val and6 : 'a validation * 'b validation * 'c validation * 'd validation
             * 'e validation * 'f validation
             -> ('a * 'b * 'c * 'd * 'e * 'f) validation
  val and7 : 'a validation * 'b validation * 'c validation * 'd validation
             * 'e validation * 'f validation * 'g validation
             -> ('a * 'b * 'c * 'd * 'e * 'f * 'g) validation
  val and8 : 'a validation * 'b validation * 'c validation * 'd validation
             * 'e validation * 'f validation * 'g validation * 'h validation
             -> ('a * 'b * 'c * 'd * 'e * 'f * 'g * 'h) validation

  (* ---- text parsers (total: NONE on bad text, never an exception) ---- *)

  (* What `int` accepts: an optional "-" or "+", then decimal digits only,
     in the signed 32-bit range on both compilers. *)
  val parseInt    : string -> int option
  (* The same syntax without a range limit. The conversion is the
     compiler's `IntInf.fromString`, which is quadratic in the number of
     digits on Poly/ML (about 7 s for 100000 digits there): limit the
     length first with `maxBytes` if the text is not trusted. *)
  val parseIntInf : string -> IntInf.int option
  (* Decimal number: optional "-" or "+", digits with an optional "."
     (at least one digit on one side of it), optional exponent "e"/"E" with
     optional sign. No "nan", "inf", hex, "~" or surrounding spaces. The
     result is the double nearest the number written (computed by sml-json's
     exact reader, so it is the same bits on MLton and Poly/ML); a number too
     large for a double is NONE, one too small is zero, and a zero keeps
     its sign ("-0" is negative zero). Linear in the length of the text. *)
  val parseReal   : string -> real option
  (* What `bool` accepts: true/false/1/0/on, in any letter case. *)
  val parseBool   : string -> bool option
  (* "YYYY-MM-DD", exactly: four, two and two digits, a real day of the
     proleptic Gregorian calendar (so 2024-02-29 but not 2023-02-29), years
     0000 to 9999. *)
  val parseDate   : string -> { year : int, month : int, day : int } option

  (* ---- more readers ---- *)

  (* Required, `parseReal`. Error: "must be a number". *)
  val real   : source -> string -> real validation
  (* Required, `parseIntInf`. Error: "must be an integer". *)
  val intInf : source -> string -> IntInf.int validation
  (* Required, exactly one byte. Error: "must be a single character". *)
  val char   : source -> string -> char validation
  (* Required, `parseDate`. Error: "must be a date (YYYY-MM-DD)". *)
  val date   : source -> string -> { year : int, month : int, day : int } validation
  (* An HTML checkbox: absent means false. Present: true/1/on give true,
     false/0/off give false (any letter case), anything else is
     "must be a boolean". *)
  val checkbox : source -> string -> bool validation
  (* Required; the value must be one of the listed spellings and is mapped
     to its partner (first match). Error: "must be one of: a, b, c". *)
  val enum : (string * 'a) list -> source -> string -> 'a validation

  (* The same source with leading and trailing whitespace (`Char.isSpace`)
     removed from every value. *)
  val trimmed : source -> source

  (* Lift any reader: `opt r` gives `Valid NONE` when the field is absent
     and otherwise `r`'s answer under SOME (so a present bad value is still
     an error); `withDefault d r` gives `Valid d` when absent. *)
  val opt : (source -> string -> 'a validation)
            -> source -> string -> 'a option validation
  val withDefault : 'a -> (source -> string -> 'a validation)
                    -> source -> string -> 'a validation

  (* ---- validators ----
     Each takes the field name to report and a validation. An `Invalid`
     passes through untouched; a `Valid` that fails the test becomes one
     error under that field. *)

  (* `ensure field message test v`. *)
  val ensure : string -> string -> ('a -> bool) -> 'a validation -> 'a validation
  (* Several tests at once: every failing (message, test) is reported, in
     list order (where chained `ensure`s would stop at the first). *)
  val ensureAll : string -> (string * ('a -> bool)) list
                  -> 'a validation -> 'a validation

  (* "must not be empty" for "". *)
  val nonEmpty  : string -> string validation -> string validation
  (* Length counted in characters, taking the value as UTF-8 (bytes that
     are not continuation bytes 0x80..0xBF); for ASCII that is the byte
     count. "must be at least N characters" / "must be at most N
     characters" ("character" when N is 1). *)
  val minLength : int -> string -> string validation -> string validation
  val maxLength : int -> string -> string validation -> string validation
  (* Length in bytes. "must be at most N bytes". *)
  val maxBytes  : int -> string -> string validation -> string validation
  (* Inclusive bounds. "must be between LO and HI", negative numbers
     written with "-", reals in the same way on both compilers. A NaN fails `realRange`. *)
  val range     : int * int -> string -> int validation -> int validation
  val realRange : real * real -> string -> real validation -> real validation
  (* "must be one of: a, b, c". *)
  val oneOf     : string list -> string -> string validation -> string validation
  (* Syntax only: local@domain with a dot-atom local part of at most 64
     bytes (RFC 5322 section 3.4.1; RFC 5321 section 4.5.3.1.1) and a domain
     of at least two letter/digit/hyphen labels, each 1 to 63 bytes, not
     starting or ending with a hyphen, at most 253 bytes in all (RFC 1035
     section 2.3.4). Quoted local parts, address literals, comments and
     non-ASCII addresses are rejected; labels of digits only are not, so
     "a@1.2" passes. "must be an email address". *)
  val email     : string -> string validation -> string validation
  (* An RFC 3986 URI (sml-uri's strict grammar) with a scheme and a
     non-empty host, such as "https://example.org/a?b". Port numbers are not
     range checked and the host is not looked up. "must be a URL".

     WARNING: every scheme is accepted, so "javascript://h/%0aalert(1)"
     passes, and runs script when put in an `href`. For a value that will be
     used as a link use `urlWith`. *)
  val url       : string -> string validation -> string validation
  (* `urlWith ["http", "https"]`: as `url`, and the scheme must be one of
     those listed (in any letter case, written without ":").
     "must be a URL (http, https)". *)
  val urlWith   : string list -> string -> string validation -> string validation
  (* `equalTo field other v`: when both are valid and differ, the error
     "does not match" under `field`; in every other case `v` unchanged
     (errors of `other` are not repeated). For confirmation fields. *)
  val equalTo   : string -> ''a validation -> ''a validation -> ''a validation

  (* The tests behind `email`, `url` (any scheme: see the warning there) and
     `urlWith`. *)
  val isEmail   : string -> bool
  val isUrl     : string -> bool
  val isUrlWith : string list -> string -> bool

  (* ---- JSON bodies ---- *)

  (* Parse a request body (sml-json `parseText`, nesting limit 512). A
     syntax error is `Invalid [{field = "", message = "is not valid JSON
     (line L, column C)"}]`; a document that is not an object is
     `{field = "", message = "must be a JSON object"}`. Linear in the length
     of the text, except that on Poly/ML an integer of very many digits
     costs the square of its length (0.3 s for 20000 digits), to read and
     again to write as text: limit the size of an untrusted body. *)
  val jsonObject : string -> Json.json validation
  (* `fromJson` that reports a non-object as "must be a JSON object"
     instead of reading it as an empty form, and writes large reals alike
     on both compilers (see `Source.fromJson`). *)
  val fromJsonChecked : Json.json -> source validation
  (* `jsonObject`, then `fromJsonChecked`. *)
  val fromJsonString  : string -> source validation
  (* `Source.fromJsonNested`, with errors: "must be a JSON object" for a
     non-object, "has too much nested data" when the dotted keys would take
     more than `Source.maxKeyBytes`; the field is "". *)
  val nestedJson      : Json.json -> Source.t validation
  (* `fromJson` reads an array or object member as absent, so a reader
     says "is required". `checkScalars names json` instead reports "must be
     a scalar" for each listed name whose first member is an array or an
     object (null and absent members are not reported). Combine it with
     the readers through `and2`. Valid for a non-object. *)
  val checkScalars : string list -> Json.json -> unit validation

  (* ---- readers over Source.t ---- *)

  (* Every value of a repeated key; always Valid ([] when absent). *)
  val strings : Source.t -> string -> string list validation
  (* `listOf parse message t name`: every value of the key through `parse`;
     if any gives NONE, one error `message` under `name`. Absent: Valid []. *)
  val listOf : (string -> 'a option) -> string -> Source.t -> string
               -> 'a list validation
  (* One error "is not a known field" for each key of the source that is
     not in the list, in `Source.keys` order. *)
  val rejectUnknown : string list -> Source.t -> unit validation

  (* ---- nested input ---- *)

  (* `within "user" src` looks `name` up as `user.name` (and the empty name
     as `user`). *)
  val within : string -> source -> source
  (* Put a path in front of every error field: `a` becomes `prefix.a`, the
     empty field becomes `prefix`. *)
  val prefixErrors : string -> 'a validation -> 'a validation
  (* `nested "user" decode src` = `prefixErrors "user" (decode (within
     "user" src))`: a decoder written for a flat form, run on a sub-object,
     with errors reported under full paths such as `user.name`. *)
  val nested : string -> (source -> 'a validation) -> source -> 'a validation
  (* A list of sub-forms `name.0.*`, `name.1.*`, ...: the decoder runs once
     for each index in `Source.indices t name` (increasing, gaps skipped)
     and the results are collected in that order; errors are reported as
     `name.i.field`. No index: Valid []. `subformsWith` hands the decoder
     the narrowed `Source.t` (for repeated keys and further nesting);
     `subforms` hands it a plain source. *)
  val subforms : Source.t -> string -> (source -> 'a validation)
                 -> 'a list validation
  val subformsWith : Source.t -> string -> (Source.t -> 'a validation)
                     -> 'a list validation

  (* ---- reporting errors ---- *)

  (* "field: message", or just the message when the field is empty. *)
  val errorToString : error -> string
  (* Messages grouped by field; fields in order of first occurrence,
     messages in their original order. O(n log n). *)
  val errorsByField : error list -> (string * string list) list
  (* `errorsByField` as a JSON object of field -> array of messages. *)
  val errorsToJson : error list -> Json.json

  (* A stable machine-readable code for the messages this library writes,
     recognised from the message text (so an error built by hand with one
     of these messages gets the code too); NONE for any other message.
       is required                      required
       must be an integer               not_int
       must be a boolean                not_bool
       must be a number                 not_number
       must be a single character       not_char
       must be a date (YYYY-MM-DD)      not_date
       must be one of: ...              not_one_of
       must not be empty                empty
       must be at least N character(s)  too_short
       must be at most N character(s)   too_long
       must be at most N byte(s)        too_long
       must be between A and B          out_of_range
       must be an email address         not_email
       must be a URL, ... URL (...)     not_url
       does not match                   mismatch
       is not a known field             unknown_field
       must be a JSON object            not_object
       must be a scalar                 not_scalar
       has too much nested data         too_large
       is not valid JSON ...            invalid_json *)
  val code : error -> string option

  (* Replace messages by code, for translation: an error whose `code` is
     SOME c and for which the function answers SOME m gets message m. *)
  val withMessages : (string -> string option) -> 'a validation -> 'a validation

  (* A problem-details object (RFC 9457 section 3.1 members "type", "title"
     and "status") with an extension member "errors": an array, in the
     order given, of objects with "field", "detail" (the message) and,
     where `code` knows one, "code". Serialize with `JsonPretty`; the media
     type is application/problem+json.

     Field names are copied as they are. One taken from the input (as
     `rejectUnknown` does) may hold bytes that are not UTF-8, and
     `JsonPretty.toString` then writes text that is not valid JSON; with
     `asciiOnly = true`, `JsonPretty.toStringWith` replaces such bytes by
     `\ufffd`. The same goes for `errorsToJson`. *)
  val toProblemJson : { typeUri : string, title : string, status : int }
                      -> error list -> Json.json
end
