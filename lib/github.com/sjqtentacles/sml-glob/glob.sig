(* glob.sig

   Shell-style glob pattern matching for Standard ML.

   A glob pattern is compiled once into an abstract `pattern`, then matched
   against whole strings (matching is anchored: the entire string must match,
   as with filename globbing). Supported syntax:

     *        matches any run of characters, including the empty run
     ?        matches exactly one character
     [abc]    a character class: matches any one of a, b, c
     [a-z]    a range inside a class
     [!...]   a negated class (also [^...]); matches one char NOT listed
     \c       an escape: matches the literal character c (so \* matches '*')

   Inside a class, a `]` right after the opening (and any negation) and a `-`
   at the ends are treated as literals in the usual shell way, and a backslash
   escapes the next character (so [\]] matches ']'). Any other character matches
   itself. *)

signature GLOB =
sig
  type pattern

  (* Compile a glob pattern. Always succeeds: a trailing backslash matches a
     literal backslash, and an unterminated `[` is treated as a literal `[`. *)
  val compile : string -> pattern

  (* Strict compilation: rejects malformed patterns (currently an unterminated
     character class). compileOpt returns NONE; validate returns an error
     message (SOME msg) or NONE if the pattern is well-formed. *)
  val compileOpt : string -> pattern option
  val validate   : string -> string option

  (* Does the pattern match the whole string? *)
  val matches : pattern -> string -> bool

  (* compile + match in one step. *)
  val matchString : string -> string -> bool

  (* Compile a pattern that matches case-insensitively. *)
  val caseInsensitive : string -> pattern

  (* Keep / split a list of strings by whether they match the pattern.
     partition returns (matching, non-matching), order preserved. *)
  val filter    : pattern -> string list -> string list
  val partition : pattern -> string list -> string list * string list

  (* Brace expansion. expand "{a,b}c" = ["ac","bc"]; nested braces and the
     cartesian product of multiple groups are supported. A string with no
     braces expands to itself. compileBrace compiles each expansion to a
     pattern (so a single brace pattern becomes several globs). *)
  val expand       : string -> string list
  val compileBrace : string -> pattern list

  (* Path-aware matching: '/' is a path separator that a single '*' or '?' will
     NOT cross, and '**' matches across separators (any number of segments,
     including zero). A "**/" at the start of a segment stands for whole
     segments: "**/foo" matches "foo" and "a/b/foo" but not "xfoo". Any other
     '**' is any run of characters, so "a**b" matches "a/x/b". matchPath
     compiles and matches in one step. *)
  val matchPath : string -> string -> bool

  (* Introspection. literalPrefix returns the leading run of literal characters
     before the first wildcard (useful to prune a directory walk). isLiteral is
     true when the pattern has no wildcards at all. In a case-insensitive
     pattern a letter matches two characters and so counts as a wildcard for
     both. toRegexString renders an anchored POSIX-ish regular expression
     equivalent to the glob, spelling out both cases ("[aA]") if needed. *)
  val literalPrefix : pattern -> string
  val isLiteral     : pattern -> bool
  val toRegexString : pattern -> string

  (* ================= additions: options, linear-time matching ============

     Everything above keeps its behaviour. The functions below are new.

     compileWith builds a pattern from an option record. A pattern built this
     way is matched by a position-set simulation that takes time
     O(size pattern * size subject) on every input, and `matches`, `filter`,
     `partition`, `isLiteral`, `literalPrefix`, `toRegexString` all accept it.

       pathname  '/' in the subject is matched only by a '/' in the pattern:
                 `*`, `?` and classes never match it (fnmatch FNM_PATHNAME).
       period    a '.' that starts the subject (or, with pathname, follows a
                 '/') is matched only by a literal '.' that is the first
                 character of the pattern or directly follows a '/' (fnmatch
                 FNM_PERIOD), never by `*`, `?`, a class, `**` or `**/`. So
                 "*.c" does not match ".c" although `*` can be empty, and
                 "**/.x" does match ".x".
       nocase    ASCII letters match in either case.
       noescape  backslash is an ordinary character (fnmatch FNM_NOESCAPE).
       globstar  only with pathname: `**` as in matchPath ("**/" at a segment
                 start is zero or more whole segments, any other `**` is any
                 run of characters including '/'). Without it `**` is `*`.
       classes   POSIX bracket items inside [...]: the twelve ASCII classes
                 [:alnum:] [:alpha:] [:blank:] [:cntrl:] [:digit:] [:graph:]
                 [:lower:] [:print:] [:punct:] [:space:] [:upper:] [:xdigit:]
                 and the one-character forms [.x.] and [=x=] (which may be
                 range endpoints). An unknown class name, a multi-character
                 [.ab.], or a class used as a range endpoint makes the whole
                 bracket invalid; compileWith then treats its '[' as a
                 literal, exactly as it does for an unterminated class.

     `defaults` has every field false: compileWith defaults accepts the same
     language as `compile`. `pathOptions` is pathname + globstar:
     matches (compileWith pathOptions p) s = matchPath p s for all p, s. *)
  type options = { pathname : bool, period : bool, nocase : bool,
                   noescape : bool, globstar : bool, classes : bool }
  val defaults    : options
  val pathOptions : options
  val compileWith : options -> string -> pattern
  (* compilePath = compileWith pathOptions *)
  val compilePath : string -> pattern
  (* The options a pattern was compiled with (for `compile` and
     `caseInsensitive` patterns: defaults, with nocase as appropriate). *)
  val optionsOf   : pattern -> options

  (* Same answer as `matches` for every pattern and subject, but always in
     time O(size pattern * size subject): `matches` on a pattern from
     `compile`/`caseInsensitive` backtracks, and can take time exponential in
     the number of stars. For compileWith patterns the two are the same
     function. *)
  val matchesLinear : pattern -> string -> bool

  (* The source text the pattern was compiled from. *)
  val toString : pattern -> string

  (* literalPrefix cut back to just after its last '/' ("" if it has none):
     the directory a walk has to start from. literalDir of "src/lib/a*.sml"
     is "src/lib/", of "a/b/c" is "a/b/", of "*.sml" is "". *)
  val literalDir : pattern -> string

  (* An anchored POSIX extended regular expression (C locale) for the
     pattern, written so that Perl-style engines read it the same way:
     inside brackets there are no backslash escapes except a doubled
     backslash, ']' comes first, '-' last, and '[' is never followed by
     '.', ':' or '='. Classes are rendered from their member set (so named
     classes, case folding, reversed ranges and the pathname rule are already
     applied); a class with one member becomes a literal, and one with no
     members becomes ".^", which matches nothing. The string never contains
     a NUL byte (a set that has byte 0 is written negated), so it can be
     given to regcomp as a C string. `.` must match every
     character including newline, and `^`/`$` only the ends of the subject.
     All options are honoured, including period and globstar.
     For compileWith patterns toRegexString returns this same string. *)
  val toEreString : pattern -> string

  (* ---- positioned errors ----

     check reports the first malformed construct, with the byte offset where
     it starts: a '[' that no ']' closes, a backslash that ends the pattern,
     a range whose end is below its start (offset where the start item
     begins: the '\' of an escaped character, the '[' of a [.x.]),
     and, with the `classes` option only, a bad [:name:] / [.x.] / [=x=]
     (offset of its '['). check = checkWith defaults. The lenient compilers
     accept all of these (see compile / compileWith); validate and compileOpt
     are unchanged and still reject only the unterminated class, so
       isSome (validate s)
         = (case check s of SOME (UnterminatedClass _) => true | _ => false)
     whenever an unterminated class is the first problem check meets. *)
  datatype error =
      UnterminatedClass of int
    | TrailingBackslash of int
    | ReversedRange of int
    | BadClassName of int
  val check         : string -> error option
  val checkWith     : options -> string -> error option
  val errorOffset   : error -> int
  val errorToString : error -> string

  (* Backslash-quote the characters that are special to compile, matchPath
     or expand: * ? [ \ { } . For every s, matchString (escape s) s is true,
     matchPath (escape s) s is true, and expand (escape s) = [escape s].
     Not for patterns compiled with `noescape`, where a backslash quotes
     nothing. *)
  val escape : string -> string

  (* ---- shell-style brace expansion ----

     expandBraces follows the rules of the bash manual ("Brace Expansion"),
     which differ from `expand` above in three ways:
       - a group needs a top-level comma or a sequence: "{x}" and "{}" are
         left unchanged, braces included;
       - a '{' with no matching '}' is an ordinary character and scanning
         goes on after it, so "{a{b,c}" gives ["{ab", "{ac"];
       - sequences: "{1..5}", "{5..1}", "{-2..2}", "{a..e}", an increment
         "{1..10..3}" (its sign is ignored, 0 means 1), and zero padding to a
         common width when either bound has a leading zero: "{08..10}" gives
         ["08", "09", "10"].
     Also as in bash, "${" is not a group: the text from "${" to the next
     '}' is copied unchanged. A backslash quotes the next character (both
     are kept in the output, as in `expand`).
     Sequence bounds and increments are limited to nine significant digits
     on every compiler; a longer number leaves the group literal. Character
     sequences need two ASCII letters and step through character codes.
     A leading '+' is not accepted in a number.

     The result can be exponentially long ("{a,b}" n times gives 2^n
     strings). expandBracesAtMost n s returns NONE, without building
     anything, when s expands to more than n strings. Both run in time
     linear in the input plus the output. The limit is on the number of
     strings, not on memory: each string can be as long as s (a long suffix,
     or zero padding as in "{000...01..999}"), so the result can hold up to
     n * size s characters. For untrusted text limit size s as well. *)
  val expandBraces       : string -> string list
  val expandBracesAtMost : int -> string -> string list option
end
