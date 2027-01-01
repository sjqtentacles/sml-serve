(* datetime.sig

   Civil (proleptic Gregorian) date arithmetic for Standard ML: leap years,
   day counting, epoch-day conversion, day-of-week, and ISO-8601 (YYYY-MM-DD)
   parsing/formatting.

   This is timezone-free, I/O-free, and deterministic: a `date` is a plain
   year/month/day record. Months are 1-12 and days are 1-31 (validated against
   the month). The epoch is 1970-01-01 (epoch day 0); dates before it have
   negative epoch days, and the algorithm is valid for any year in
   minYear..maxYear (including negative / pre-1 years in the proleptic
   calendar). A date outside that range is invalid, and an operation whose
   result falls outside it raises Invalid.

   Conversions use Howard Hinnant's branch-free days-from-civil algorithm, so
   there is no dependency on the host's `Date`/`Time` structures at runtime. *)

signature DATETIME =
sig
  type date = { year : int, month : int, day : int }   (* month 1-12 *)
  exception Invalid of string

  (* The supported years, ~999999 and 999999. *)
  val minYear : int
  val maxYear : int

  val isLeapYear  : int -> bool
  val daysInMonth : int * int -> int        (* (year, month) -> days; raises Invalid on bad month *)
  val isValid     : date -> bool

  (* Days since 1970-01-01 (epoch day 0). Inverse: fromEpochDay. *)
  val toEpochDay   : date -> int             (* raises Invalid on an invalid date *)
  val fromEpochDay : int -> date             (* raises Invalid outside minYear..maxYear *)

  val addDays  : date -> int -> date         (* may be negative *)
  val diffDays : date * date -> int          (* a - b in days *)

  val dayOfWeek : date -> int                (* 0 = Sunday .. 6 = Saturday *)

  val parseISO  : string -> date option      (* strict YYYY-MM-DD; year within
                                                minYear..maxYear, else NONE *)
  val formatISO : date -> string             (* zero-padded YYYY-MM-DD *)

  (* ---- Time of day -------------------------------------------------------
     A wall-clock time with nanosecond resolution. Like `date`, a `time` is a
     plain record: hour 0-23, minute 0-59, second 0-59 (no leap seconds), and
     nano 0-999999999. Sub-day totals (nanoOfDay) and instant/duration values
     use LargeInt.int so they stay exact even where the default int is 32-bit
     (e.g. MLton); the small record fields remain plain int. *)
  type time = { hour : int, minute : int, second : int, nano : int }

  val midnight    : time                      (* 00:00:00.000000000 *)
  val isValidTime : time -> bool

  val secondOfDay : time -> int               (* whole seconds since midnight; raises Invalid if invalid *)
  val nanoOfDay   : time -> LargeInt.int      (* nanoseconds since midnight; raises Invalid if invalid *)
  val timeFromNanoOfDay : LargeInt.int -> time  (* inverse of nanoOfDay; 0 <= n < 86400 * 1e9 *)

  (* ---- Datetime / instant (UTC) ------------------------------------------
     A `datetime` pairs a civil `date` with a wall-clock `time`, interpreted as
     an instant in UTC. There is no timezone database; ISO offsets are folded
     into UTC at parse time (see parseDateTimeISO). *)
  type datetime = { date : date, time : time }

  val isValidDateTime : datetime -> bool

  (* Seconds since 1970-01-01T00:00:00Z. toEpochSecond drops sub-second
     precision; fromEpochSecond yields nano = 0. *)
  val toEpochSecond   : datetime -> LargeInt.int  (* raises Invalid on an invalid datetime *)
  val fromEpochSecond : LargeInt.int -> datetime  (* raises Invalid outside minYear..maxYear *)

  (* ---- Durations ---------------------------------------------------------
     A signed elapsed time, normalized so that 0 <= nanos < 1e9 (the seconds
     field carries the sign). E.g. -0.5s is { seconds = ~1, nanos = 500000000 }. *)
  type duration = { seconds : LargeInt.int, nanos : int }

  val durationFromSeconds : LargeInt.int -> duration
  val durationToSeconds   : duration -> LargeInt.int  (* whole seconds, floored toward negative infinity *)
  val normalizeDuration   : LargeInt.int * LargeInt.int -> duration  (* (seconds, nanos), any nanos -> normalized *)

  val negateDuration : duration -> duration
  val addDurations   : duration * duration -> duration
  val subDurations   : duration * duration -> duration  (* a - b *)
  val scaleDuration  : duration * int -> duration

  val addDuration : datetime * duration -> datetime
  val subDuration : datetime * duration -> datetime
  val diff        : datetime * datetime -> duration     (* a - b *)

  (* ---- ISO 8601 datetime -------------------------------------------------
     parseDateTimeISO accepts YYYY-MM-DDThh:mm:ss[.fff][Z|+hh:mm|-hh:mm].
     A trailing offset is subtracted to normalize the instant to UTC; a missing
     offset is treated as UTC. Fractional seconds may have 1-9 digits.
     formatDateTimeISO always emits UTC with a trailing 'Z', printing a
     fractional part only when nano <> 0 (trailing zeros trimmed). *)
  val parseDateTimeISO  : string -> datetime option
  val formatDateTimeISO : datetime -> string

  (* ====================================================================
     Everything below was added after 1.0 and is purely additive.
     ==================================================================== *)

  (* ---- Validity, ordering, checked constructors -------------------------
     The compare functions order records field by field (year, month, day;
     hour, minute, second, nano; seconds, nanos). They do not validate, so
     they are total; on valid values the order is chronological. *)
  val isValidDuration : duration -> bool      (* 0 <= nanos < 1e9 *)

  val compareDate     : date * date -> order
  val compareTime     : time * time -> order
  val compareDateTime : datetime * datetime -> order
  val compareDuration : duration * duration -> order

  val mkDate     : int * int * int -> date option        (* (year, month, day) *)
  val mkTime     : int * int * int * int -> time option  (* (hour, minute, second, nano) *)
  val mkDateTime : date * time -> datetime option

  (* ---- Weekdays ---------------------------------------------------------
     weekdayToInt uses the numbering of dayOfWeek (Sun = 0 .. Sat = 6);
     isoWeekdayNumber uses ISO 8601's (Mon = 1 .. Sun = 7). *)
  datatype weekday = Sun | Mon | Tue | Wed | Thu | Fri | Sat

  val weekday          : date -> weekday      (* raises Invalid on an invalid date *)
  val weekdayToInt     : weekday -> int
  val weekdayFromInt   : int -> weekday option
  val isoWeekdayNumber : date -> int          (* raises Invalid on an invalid date *)

  (* ---- Calendar arithmetic ----------------------------------------------
     Month and year steps keep the day of the month where it exists and clamp
     it to the last day of the target month otherwise (2024-01-31 plus one
     month is 2024-02-29; 2024-02-29 plus one year is 2025-02-28). All of
     these raise Invalid on an invalid date, or when the result (or, for
     addPeriod, the intermediate date after the month step) leaves
     minYear..maxYear. *)
  val addMonths : date * int -> date
  val addYears  : date * int -> date

  (* A calendar period. addPeriod first steps years * 12 + months months
     (clamping once), then adds the days. *)
  type period = { years : int, months : int, days : int }
  val addPeriod : date * period -> date

  (* monthsBetween (a, b) is the largest-magnitude whole number k of months,
     with the sign of a - b, such that addMonths (b, k) does not pass a.
     periodBetween (a, b) splits k into years and months (both carrying the
     sign of k) and adds the remaining days, so that
       addPeriod (b, periodBetween (a, b)) = a
     for every pair of valid dates, and the three fields never have mixed
     signs. Because the month step clamps, 2023-02-28 is exactly one month
     after 2023-01-31. *)
  val monthsBetween : date * date -> int
  val periodBetween : date * date -> period

  val daysInYear  : int -> int                 (* 365 or 366 *)
  val dayOfYear   : date -> int                (* 1 .. 366 *)
  val fromYearDay : int * int -> date option   (* (year, day of year) *)
  val quarter     : date -> int                (* 1 .. 4 *)

  val startOfMonth : date -> date
  val endOfMonth   : date -> date
  val startOfYear  : date -> date
  val endOfYear    : date -> date

  (* startOfWeek w d is the latest date on or before d that falls on w (the
     start of d's week when weeks begin on w). nextWeekday and previousWeekday
     are strictly after and strictly before d. *)
  val startOfWeek     : weekday -> date -> date
  val nextWeekday     : weekday -> date -> date
  val previousWeekday : weekday -> date -> date

  (* nthWeekdayOfMonth (year, month, w, n) is the n-th (n >= 1) w of the
     month, or NONE when the month has no such day or year/month are out of
     range. lastWeekdayOfMonth (year, month, w) raises Invalid on a bad
     year or month. *)
  val nthWeekdayOfMonth  : int * int * weekday * int -> date option
  val lastWeekdayOfMonth : int * int * weekday -> date

  (* ---- Sub-second instants and duration units ---------------------------
     Milliseconds / nanoseconds since 1970-01-01T00:00:00Z. toEpochMilli
     floors; the from* functions raise Invalid outside minYear..maxYear. *)
  val toEpochMilli   : datetime -> LargeInt.int
  val toEpochNano    : datetime -> LargeInt.int
  val fromEpochMilli : LargeInt.int -> datetime
  val fromEpochNano  : LargeInt.int -> datetime

  val zeroDuration        : duration
  val durationFromMillis  : LargeInt.int -> duration
  val durationFromMicros  : LargeInt.int -> duration
  val durationFromNanos   : LargeInt.int -> duration
  (* Any field may be negative or exceed its usual range; one day is 86400 s. *)
  val durationOf : { days : int, hours : int, minutes : int,
                     seconds : int, nanos : int } -> duration
  val durationToMillis    : duration -> LargeInt.int   (* floored *)
  val durationToNanos     : duration -> LargeInt.int   (* exact *)
  (* Both go by the exact value (durationToNanos), so they are also right
     for a hand-built record whose nanos lie outside [0, 1e9). The result of
     absDuration is always normalized. *)
  val isNegativeDuration  : duration -> bool   (* value < 0 *)
  val absDuration         : duration -> duration
  val divDuration         : duration * int -> duration (* floored to a nanosecond; raises Div on 0 *)

  (* ---- Time of day ------------------------------------------------------ *)
  val noon : time                              (* 12:00:00 *)
  val timeFromSecondOfDay : int -> time        (* inverse of secondOfDay; raises Invalid outside 0..86399 *)

  (* hh:mm:ss[.f], 1-9 fraction digits. formatTimeISO trims trailing fraction
     zeros (as formatDateTimeISO does) and raises Invalid on an invalid time. *)
  val parseTimeISO  : string -> time option
  val formatTimeISO : time -> string

  (* addToTime wraps at midnight and also returns the number of days carried
     (negative when the result falls on an earlier day). Raises Invalid on an
     invalid time or when the carry does not fit in 32 bits. *)
  val addToTime : time * duration -> time * int
  val diffTime  : time * time -> duration      (* a - b *)
  val truncateToSeconds : time -> time         (* raise Invalid on an invalid time *)
  val truncateToMinutes : time -> time

  (* ---- Retained UTC offsets ---------------------------------------------
     A `zoned` value keeps the local wall-clock reading together with its
     offset from UTC in seconds east of Greenwich (so UTC = wall - offset). The
     field is called `wall` because `local` is a reserved word in SML.
     A valid offset is strictly between ~86400 and 86400. There is still no
     time zone database here: atZone takes the rule as a function from a UTC
     instant to an offset, which is the shape a tz database lookup has. *)
  type zoned = { wall : datetime, offset : int }

  val isValidZoned : zoned -> bool
  val toUtc    : zoned -> datetime             (* raises Invalid if invalid or out of range *)
  val atOffset : int -> datetime -> zoned      (* offset, UTC instant *)
  val atZone   : (datetime -> int) -> datetime -> zoned

  (* Offsets are written "Z" (zero) or +hh:mm / -hh:mm. An offset that is not
     a whole number of minutes (local mean time, say) is written +hh:mm:ss, a
     common extension that ISO 8601 itself does not define; the parsers below
     accept it. parseOffsetISO also accepts "z", "+00:00" and "-00:00". *)
  val parseOffsetISO  : string -> int option
  val formatOffsetISO : int -> string          (* raises Invalid on an invalid offset *)

  (* parseZonedISO reads what parseDateTimeISO reads but keeps the local time
     as written and reports the offset: SOME for "Z" or a numeric offset,
     NONE when the string has none. formatZonedISO raises Invalid on an
     invalid value. *)
  val parseZonedISO  : string -> { wall : datetime, offset : int option } option
  val formatZonedISO : zoned -> string

  (* ---- RFC 3339 ---------------------------------------------------------
     The Internet timestamp profile of RFC 3339 section 5.6: a four-digit
     year (0000-9999), "T" and "Z" in either case, a mandatory offset
     (Z or +hh:mm / -hh:mm; "-00:00" reads as offset 0), and any number of
     fraction digits (digits past the ninth are dropped).

     A seconds value of 60 is accepted only when leapSecond is true and the
     reading is 23:59:60 UTC (section 5.7). A `time` cannot hold second 60, so
     the result is the last nanosecond of second 59 (nano = 999999999).

     formatRfc3339 prints exactly `digits` (0-9) fraction digits, dropping
     the rest, so equal-offset timestamps sort as strings. It raises Invalid
     on an invalid value, a year outside 0..9999, a digits value outside
     0..9, or an offset that is not a whole number of minutes. *)
  val parseRfc3339  : { leapSecond : bool } -> string -> zoned option
  val formatRfc3339 : { digits : int } -> zoned -> string

  (* ---- ISO 8601 week dates and ordinal dates ----------------------------
     ISO weeks start on Monday (weekday 1) and week 1 is the week holding the
     year's first Thursday, so the week-year can differ from the calendar
     year near 1 January (2021-01-03 is 2020-W53-7). isoWeek raises Invalid
     on an invalid date; fromIsoWeek returns NONE for a week the week-year
     does not have or a date outside minYear..maxYear.

     Week dates are written YYYY-Www-D and ordinal dates YYYY-DDD, with the
     year written as formatISO writes it. *)
  val weeksInIsoYear : int -> int              (* 52 or 53 *)
  val isoWeek     : date -> { weekYear : int, week : int, weekday : int }
  val fromIsoWeek : { weekYear : int, week : int, weekday : int } -> date option

  val parseWeekISO     : string -> date option
  val formatWeekISO    : date -> string
  val parseOrdinalISO  : string -> date option
  val formatOrdinalISO : date -> string
end
