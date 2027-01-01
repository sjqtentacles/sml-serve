(* datetime.sml

   Implementation of DATETIME via Howard Hinnant's days-from-civil algorithm.

   days_from_civil(y, m, d) returns the number of days since 1970-01-01. It is
   exact for the proleptic Gregorian calendar. Years are limited to
   minYear..maxYear, which keeps every day count (and the difference of any two)
   inside a 32-bit int, so MLton and Poly/ML agree on every input.
   The inverse, civil_from_days, recovers (y, m, d). Day-of-week is derived
   from the epoch day (1970-01-01 was a Thursday). *)

structure DateTime :> DATETIME =
struct
  type date = { year : int, month : int, day : int }
  exception Invalid of string

  val minYear = ~999999
  val maxYear = 999999

  fun isLeapYear y =
      (y mod 4 = 0 andalso y mod 100 <> 0) orelse (y mod 400 = 0)

  fun daysInMonth (y, m) =
      case m of
          1 => 31 | 2 => (if isLeapYear y then 29 else 28)
        | 3 => 31 | 4 => 30 | 5 => 31 | 6 => 30
        | 7 => 31 | 8 => 31 | 9 => 30 | 10 => 31 | 11 => 30 | 12 => 31
        | _ => raise Invalid ("month out of range: " ^ Int.toString m)

  fun isValid {year, month, day} =
      year >= minYear andalso year <= maxYear
      andalso month >= 1 andalso month <= 12
      andalso day >= 1
      andalso day <= daysInMonth (year, month)

  (* Hinnant: days from 1970-01-01.  Valid for m in [1,12], d in [1, dim]. *)
  fun daysFromCivil (y, m, d) =
      let
        val y' = if m <= 2 then y - 1 else y
        (* era: 400-year cycle; `div` floors, so negative years need no
           adjustment (C's truncating `/` does) *)
        val era = y' div 400
        val yoe = y' - era * 400                              (* [0, 399] *)
        val doy = (153 * (if m > 2 then m - 3 else m + 9) + 2) div 5 + d - 1  (* [0,365] *)
        val doe = yoe * 365 + yoe div 4 - yoe div 100 + doy   (* [0, 146096] *)
      in
        era * 146097 + doe - 719468
      end

  fun civilFromDays z0 =
      let
        val z = z0 + 719468
        val era = z div 146097
        val doe = z - era * 146097                            (* [0, 146096] *)
        val yoe = (doe - doe div 1460 + doe div 36524 - doe div 146096) div 365  (* [0,399] *)
        val y = yoe + era * 400
        val doy = doe - (365 * yoe + yoe div 4 - yoe div 100)  (* [0, 365] *)
        val mp = (5 * doy + 2) div 153                         (* [0, 11] *)
        val d = doy - (153 * mp + 2) div 5 + 1                 (* [1, 31] *)
        val m = if mp < 10 then mp + 3 else mp - 9             (* [1, 12] *)
        val year = if m <= 2 then y + 1 else y
      in
        {year = year, month = m, day = d}
      end

  fun toEpochDay (date as {year, month, day}) =
      if isValid date then daysFromCivil (year, month, day)
      else raise Invalid (formatBad date)
  and formatBad {year, month, day} =
      "invalid date: " ^ Int.toString year ^ "-"
      ^ Int.toString month ^ "-" ^ Int.toString day

  val minEpochDay = daysFromCivil (minYear, 1, 1)
  val maxEpochDay = daysFromCivil (maxYear, 12, 31)

  (* Range-checked before narrowing, so no day count reaches the default `int`
     arithmetic unless it is known to fit. *)
  fun fromEpochDayL z =
      if z >= LargeInt.fromInt minEpochDay andalso z <= LargeInt.fromInt maxEpochDay
      then civilFromDays (LargeInt.toInt z)
      else raise Invalid ("epoch day out of range: " ^ LargeInt.toString z)

  fun fromEpochDay z = fromEpochDayL (LargeInt.fromInt z)

  fun addDays date n =
      fromEpochDayL (LargeInt.fromInt (toEpochDay date) + LargeInt.fromInt n)

  fun diffDays (a, b) = toEpochDay a - toEpochDay b

  fun dayOfWeek date =
      let
        (* 1970-01-01 is a Thursday = 4 (with 0=Sunday). *)
        val e = toEpochDay date
      in
        (e + 4) mod 7      (* `mod` floors, so this is never negative *)
      end

  (* ---- ISO 8601 (YYYY-MM-DD) ---- *)

  fun pad4 n =
      let val s = Int.toString (Int.abs n)
          val s' = if String.size s >= 4 then s
                   else StringCvt.padLeft #"0" 4 s
      in if n < 0 then "-" ^ s' else s' end

  fun pad2 n = StringCvt.padLeft #"0" 2 (Int.toString n)

  fun formatISO {year, month, day} =
      pad4 year ^ "-" ^ pad2 month ^ "-" ^ pad2 day

  (* Parse exactly `count` digits starting at index i; return (value, nextIndex). *)
  fun takeDigits (s, i, count) =
      let
        fun loop (j, acc, taken) =
            if taken = count then SOME (acc, j)
            else if j < String.size s andalso Char.isDigit (String.sub (s, j))
            then loop (j + 1, acc * 10 + (Char.ord (String.sub (s, j)) - Char.ord #"0"), taken + 1)
            else NONE
      in
        loop (i, 0, 0)
      end

  (* strict: optional leading '-', then 4+ year digits, '-', 2 month, '-', 2 day.
     Leading zeros of the year are skipped and at most 6 digits converted
     (maxYear has 6), so no input can overflow a 32-bit `int`. *)
  fun parseISO s =
      let
        val n = String.size s
        val neg = n > 0 andalso String.sub (s, 0) = #"-"
        val start = if neg then 1 else 0
        fun skip p i = if i < n andalso p (String.sub (s, i)) then skip p (i + 1) else i
        val yearEnd = skip Char.isDigit start
        val sigStart = Int.min (skip (fn c => c = #"0") start, yearEnd)
        fun hyphenAt i = String.sub (s, i) = #"-"
      in
        if yearEnd - start < 4 orelse yearEnd - sigStart > 6
           orelse n <> yearEnd + 6
           orelse not (hyphenAt yearEnd andalso hyphenAt (yearEnd + 3))
        then NONE
        else
          case (takeDigits (s, sigStart, yearEnd - sigStart),
                takeDigits (s, yearEnd + 1, 2), takeDigits (s, yearEnd + 4, 2)) of
              (SOME (y, _), SOME (m, _), SOME (d, _)) =>
                let val date = {year = if neg then ~y else y, month = m, day = d}
                in if isValid date then SOME date else NONE end
            | _ => NONE
      end

  (* ===================================================================== *)
  (* Time of day                                                           *)
  (* ===================================================================== *)

  type time = { hour : int, minute : int, second : int, nano : int }

  (* Small bound that fits the default 32-bit int (e.g. MLton). *)
  val nanosPerSecond = 1000000000

  (* Wide constants for sub-day / instant arithmetic. LargeInt is arbitrary
     precision (IntInf) on both MLton and Poly/ML, so these stay exact even
     though the default `int` is fixed-width (32-bit MLton, 63-bit Poly/ML). *)
  val billion        : LargeInt.int = 1000000000
  val secondsPerDayL : LargeInt.int = 86400

  val midnight : time = { hour = 0, minute = 0, second = 0, nano = 0 }

  fun isValidTime {hour, minute, second, nano} =
      hour   >= 0 andalso hour   <= 23
      andalso minute >= 0 andalso minute <= 59
      andalso second >= 0 andalso second <= 59
      andalso nano   >= 0 andalso nano   <  nanosPerSecond

  fun formatBadTime {hour, minute, second, nano} =
      "invalid time: " ^ Int.toString hour ^ ":" ^ Int.toString minute
      ^ ":" ^ Int.toString second ^ "." ^ Int.toString nano

  fun secondOfDay (t as {hour, minute, second, ...}) =
      if isValidTime t then hour * 3600 + minute * 60 + second
      else raise Invalid (formatBadTime t)

  fun nanoOfDay (t as {nano, ...}) =
      LargeInt.fromInt (secondOfDay t) * billion + LargeInt.fromInt nano

  fun timeFromNanoOfDay n =
      let
        val nano   = n mod billion
        val totSec = n div billion
        val second = totSec mod 60
        val totMin = totSec div 60
        val minute = totMin mod 60
        val hour   = totMin div 60
      in
        { hour   = LargeInt.toInt hour,
          minute = LargeInt.toInt minute,
          second = LargeInt.toInt second,
          nano   = LargeInt.toInt nano }
      end

  (* ===================================================================== *)
  (* Datetime / instant (UTC)                                              *)
  (* ===================================================================== *)

  type datetime = { date : date, time : time }

  fun isValidDateTime {date, time} = isValid date andalso isValidTime time

  fun toEpochSecond {date, time} =
      (* toEpochDay validates the date; secondOfDay validates the time. *)
      LargeInt.fromInt (toEpochDay date) * secondsPerDayL
      + LargeInt.fromInt (secondOfDay time)

  fun fromEpochSecond s =
      let
        (* SML div/mod floor toward negative infinity, so sod is in [0,86399]. *)
        val day = s div secondsPerDayL
        val sod = s mod secondsPerDayL
      in
        { date = fromEpochDayL day,
          time = timeFromNanoOfDay (sod * billion) }
      end

  (* ===================================================================== *)
  (* Durations                                                             *)
  (* ===================================================================== *)

  type duration = { seconds : LargeInt.int, nanos : int }

  fun normalizeDuration (s, n) =
      let
        val carry = n div billion     (* floors toward -inf *)
        val nanos = n mod billion      (* [0, 1e9) *)
      in
        { seconds = s + carry, nanos = LargeInt.toInt nanos }
      end

  fun durationFromSeconds s = { seconds = s, nanos = 0 }

  (* nanos is always >= 0, so the floored whole-seconds value is #seconds. *)
  fun durationToSeconds ({seconds, ...} : duration) = seconds

  fun negateDuration ({seconds, nanos} : duration) =
      normalizeDuration (~seconds, ~ (LargeInt.fromInt nanos))

  fun addDurations (a : duration, b : duration) =
      normalizeDuration (#seconds a + #seconds b,
                         LargeInt.fromInt (#nanos a) + LargeInt.fromInt (#nanos b))

  fun subDurations (a : duration, b : duration) =
      normalizeDuration (#seconds a - #seconds b,
                         LargeInt.fromInt (#nanos a) - LargeInt.fromInt (#nanos b))

  fun scaleDuration ({seconds, nanos} : duration, k) =
      let val kL = LargeInt.fromInt k
      in normalizeDuration (seconds * kL, LargeInt.fromInt nanos * kL) end

  fun addDuration (dt as {time, ...} : datetime, dur : duration) =
      let
        val {seconds, nanos} =
            normalizeDuration (toEpochSecond dt + #seconds dur,
                               LargeInt.fromInt (#nano time)
                               + LargeInt.fromInt (#nanos dur))
        val {date = d', time = t'} = fromEpochSecond seconds
      in
        { date = d',
          time = { hour = #hour t', minute = #minute t',
                   second = #second t', nano = nanos } }
      end

  fun subDuration (dt, dur) = addDuration (dt, negateDuration dur)

  fun diff (a : datetime, b : datetime) =
      normalizeDuration (toEpochSecond a - toEpochSecond b,
                         LargeInt.fromInt (#nano (#time a))
                         - LargeInt.fromInt (#nano (#time b)))

  (* ===================================================================== *)
  (* ISO 8601 datetime                                                     *)
  (* ===================================================================== *)

  fun formatFraction 0 = ""
    | formatFraction n =
      let
        val s = StringCvt.padLeft #"0" 9 (Int.toString n)
        fun lastNonZero i =
            if i < 0 then 0
            else if String.sub (s, i) <> #"0" then i + 1
            else lastNonZero (i - 1)
        val keep = lastNonZero (String.size s - 1)
      in
        "." ^ String.substring (s, 0, keep)
      end

  fun formatDateTimeISO {date, time = {hour, minute, second, nano}} =
      formatISO date ^ "T" ^ pad2 hour ^ ":" ^ pad2 minute ^ ":" ^ pad2 second
      ^ formatFraction nano ^ "Z"

  fun fracToNanos digits =
      let
        val n = String.size digits
      in
        if n = 0 orelse n > 9 orelse not (CharVector.all Char.isDigit digits)
        then NONE
        else
          (case Int.fromString (StringCvt.padRight #"0" 9 digits) of
               SOME v => SOME v
             | NONE => NONE)
      end

  (* Parse "+hh:mm" / "-hh:mm" into a signed offset in seconds. *)
  fun parseOffset s =
      if String.size s <> 6 then NONE
      else
        let
          val sign = String.sub (s, 0)
        in
          if (sign <> #"+" andalso sign <> #"-") orelse String.sub (s, 3) <> #":"
          then NONE
          else
            let
              val hh = String.substring (s, 1, 2)
              val mm = String.substring (s, 4, 2)
            in
              if CharVector.all Char.isDigit hh andalso CharVector.all Char.isDigit mm
              then
                (case (Int.fromString hh, Int.fromString mm) of
                     (SOME h, SOME m) =>
                       if h <= 23 andalso m <= 59
                       then SOME ((if sign = #"-" then ~1 else 1) * (h * 3600 + m * 60))
                       else NONE
                   | _ => NONE)
              else NONE
            end
        end

  fun parseDateTimeISO s =
      let
        fun findT i =
            if i >= String.size s then NONE
            else if String.sub (s, i) = #"T" then SOME i
            else findT (i + 1)
      in
        case findT 0 of
            NONE => NONE
          | SOME ti =>
              (case parseISO (String.substring (s, 0, ti)) of
                   NONE => NONE
                 | SOME date =>
                     let
                       val tp = String.extract (s, ti + 1, NONE)
                       (* Peel a trailing offset (Z or +/-hh:mm) off the time. *)
                       val (core, offset) =
                           if String.size tp > 0
                              andalso (String.sub (tp, String.size tp - 1) = #"Z"
                                       orelse String.sub (tp, String.size tp - 1) = #"z")
                           then (String.substring (tp, 0, String.size tp - 1), SOME 0)
                           else if String.size tp >= 6
                                   andalso (String.sub (tp, String.size tp - 6) = #"+"
                                            orelse String.sub (tp, String.size tp - 6) = #"-")
                           then (String.substring (tp, 0, String.size tp - 6),
                                 parseOffset (String.extract (tp, String.size tp - 6, NONE)))
                           else (tp, SOME 0)
                     in
                       case offset of
                           NONE => NONE
                         | SOME offSecs => parseTimeCore (date, core, offSecs)
                     end)
      end
  and parseTimeCore (date, core, offSecs) =
      (* core is "hh:mm:ss" or "hh:mm:ss.fff" *)
      (case takeDigits (core, 0, 2) of
           SOME (hh, i1) =>
             if i1 < String.size core andalso String.sub (core, i1) = #":"
             then
               (case takeDigits (core, i1 + 1, 2) of
                    SOME (mm, i2) =>
                      if i2 < String.size core andalso String.sub (core, i2) = #":"
                      then
                        (case takeDigits (core, i2 + 1, 2) of
                             SOME (ss, i3) =>
                               let
                                 val fracRes =
                                     if i3 = String.size core then SOME 0
                                     else if String.sub (core, i3) = #"."
                                     then fracToNanos (String.extract (core, i3 + 1, NONE))
                                     else NONE
                               in
                                 case fracRes of
                                     NONE => NONE
                                   | SOME nano =>
                                       let
                                         val time = {hour = hh, minute = mm,
                                                     second = ss, nano = nano}
                                       in
                                         if isValidTime time
                                         then
                                           let
                                             val utcSec =
                                                 LargeInt.fromInt (toEpochDay date)
                                                 * secondsPerDayL
                                                 + LargeInt.fromInt (secondOfDay time)
                                                 - LargeInt.fromInt offSecs
                                             val {date = d', time = t'} =
                                                 fromEpochSecond utcSec
                                           in
                                             SOME { date = d',
                                                    time = { hour = #hour t',
                                                             minute = #minute t',
                                                             second = #second t',
                                                             nano = nano } }
                                           end
                                           (* the offset can push the instant
                                              past minYear or maxYear *)
                                           handle Invalid _ => NONE
                                         else NONE
                                       end
                               end
                           | NONE => NONE)
                      else NONE
                  | NONE => NONE)
             else NONE
         | NONE => NONE)

  (* ===================================================================== *)
  (* Validity, ordering, checked constructors                              *)
  (* ===================================================================== *)

  fun isValidDuration ({nanos, ...} : duration) =
      nanos >= 0 andalso nanos < nanosPerSecond

  fun compareDate (a : date, b : date) =
      case Int.compare (#year a, #year b) of
          EQUAL => (case Int.compare (#month a, #month b) of
                        EQUAL => Int.compare (#day a, #day b)
                      | other => other)
        | other => other

  fun compareTime (a : time, b : time) =
      case Int.compare (#hour a, #hour b) of
          EQUAL =>
            (case Int.compare (#minute a, #minute b) of
                 EQUAL => (case Int.compare (#second a, #second b) of
                               EQUAL => Int.compare (#nano a, #nano b)
                             | other => other)
               | other => other)
        | other => other

  fun compareDateTime (a : datetime, b : datetime) =
      case compareDate (#date a, #date b) of
          EQUAL => compareTime (#time a, #time b)
        | other => other

  fun compareDuration (a : duration, b : duration) =
      case LargeInt.compare (#seconds a, #seconds b) of
          EQUAL => Int.compare (#nanos a, #nanos b)
        | other => other

  fun mkDate (y, m, d) =
      let val date = {year = y, month = m, day = d}
      in if isValid date then SOME date else NONE end

  fun mkTime (h, mi, s, n) =
      let val time = {hour = h, minute = mi, second = s, nano = n}
      in if isValidTime time then SOME time else NONE end

  fun mkDateTime (date, time) =
      if isValid date andalso isValidTime time
      then SOME {date = date, time = time} else NONE

  (* ===================================================================== *)
  (* Weekdays                                                              *)
  (* ===================================================================== *)

  datatype weekday = Sun | Mon | Tue | Wed | Thu | Fri | Sat

  fun weekdayToInt Sun = 0 | weekdayToInt Mon = 1 | weekdayToInt Tue = 2
    | weekdayToInt Wed = 3 | weekdayToInt Thu = 4 | weekdayToInt Fri = 5
    | weekdayToInt Sat = 6

  fun weekdayFromInt 0 = SOME Sun | weekdayFromInt 1 = SOME Mon
    | weekdayFromInt 2 = SOME Tue | weekdayFromInt 3 = SOME Wed
    | weekdayFromInt 4 = SOME Thu | weekdayFromInt 5 = SOME Fri
    | weekdayFromInt 6 = SOME Sat | weekdayFromInt _ = NONE

  fun weekday date =
      case dayOfWeek date of
          0 => Sun | 1 => Mon | 2 => Tue | 3 => Wed | 4 => Thu | 5 => Fri
        | _ => Sat

  fun isoWeekdayNumber date =
      let val w = dayOfWeek date in if w = 0 then 7 else w end

  (* ===================================================================== *)
  (* Calendar arithmetic                                                   *)
  (* ===================================================================== *)

  fun requireDate (date : date) =
      if isValid date then () else raise Invalid (formatBad date)

  (* Step n months, clamping the day. The month count is formed in LargeInt
     so that no n can overflow the default int. *)
  fun shiftMonths (date as {year, month, day} : date, n : LargeInt.int) =
      let
        val () = requireDate date
        val total = LargeInt.fromInt year * 12 + LargeInt.fromInt (month - 1) + n
        val y = total div 12
        val m = LargeInt.toInt (total mod 12) + 1
      in
        if y < LargeInt.fromInt minYear orelse y > LargeInt.fromInt maxYear
        then raise Invalid ("year out of range: " ^ LargeInt.toString y)
        else
          let val y' = LargeInt.toInt y
          in {year = y', month = m, day = Int.min (day, daysInMonth (y', m))} end
      end

  fun addMonths (date, n) = shiftMonths (date, LargeInt.fromInt n)
  fun addYears (date, n) = shiftMonths (date, LargeInt.fromInt n * 12)

  type period = { years : int, months : int, days : int }

  fun addPeriod (date, {years, months, days} : period) =
      addDays (shiftMonths (date, LargeInt.fromInt years * 12
                                  + LargeInt.fromInt months)) days

  fun monthsBetween (a : date, b : date) =
      let
        val () = requireDate a
        val () = requireDate b
        (* |k| < 24,000,000, well inside a 32-bit int *)
        val k = (#year a - #year b) * 12 + (#month a - #month b)
        (* the day addMonths (b, k) lands on, in a's year and month *)
        val landed = Int.min (#day b, daysInMonth (#year a, #month a))
      in
        case compareDate (a, b) of
            LESS => if landed < #day a then k + 1 else k
          | _ => if landed > #day a then k - 1 else k
      end

  fun periodBetween (a, b) =
      let
        val k = monthsBetween (a, b)
        val stepped = addMonths (b, k)
      in
        { years = Int.quot (k, 12), months = Int.rem (k, 12),
          days = diffDays (a, stepped) }
      end

  fun daysInYear y = if isLeapYear y then 366 else 365

  fun dayOfYear (date as {year, month, day} : date) =
      (requireDate date;
       daysFromCivil (year, month, day) - daysFromCivil (year, 1, 1) + 1)

  fun fromYearDay (y, n) =
      if y < minYear orelse y > maxYear orelse n < 1 orelse n > daysInYear y
      then NONE
      else SOME (civilFromDays (daysFromCivil (y, 1, 1) + n - 1))

  fun quarter (date as {month, ...} : date) =
      (requireDate date; (month - 1) div 3 + 1)

  fun startOfMonth (date as {year, month, ...} : date) =
      (requireDate date; {year = year, month = month, day = 1})

  fun endOfMonth (date as {year, month, ...} : date) =
      (requireDate date;
       {year = year, month = month, day = daysInMonth (year, month)})

  fun startOfYear (date as {year, ...} : date) =
      (requireDate date; {year = year, month = 1, day = 1})

  fun endOfYear (date as {year, ...} : date) =
      (requireDate date; {year = year, month = 12, day = 31})

  fun startOfWeek w date =
      addDays date (~ ((dayOfWeek date - weekdayToInt w) mod 7))

  fun nextWeekday w date =
      let val n = (weekdayToInt w - dayOfWeek date) mod 7
      in addDays date (if n = 0 then 7 else n) end

  fun previousWeekday w date =
      let val n = (dayOfWeek date - weekdayToInt w) mod 7
      in addDays date (~ (if n = 0 then 7 else n)) end

  fun nthWeekdayOfMonth (y, m, w, n) =
      if y < minYear orelse y > maxYear orelse m < 1 orelse m > 12
         orelse n < 1 orelse n > 5
      then NONE
      else
        let
          val first = {year = y, month = m, day = 1}
          val day = 1 + (weekdayToInt w - dayOfWeek first) mod 7 + (n - 1) * 7
        in
          if day <= daysInMonth (y, m)
          then SOME {year = y, month = m, day = day} else NONE
        end

  fun lastWeekdayOfMonth (y, m, w) =
      let
        val last = endOfMonth {year = y, month = m, day = 1}
        val back = (dayOfWeek last - weekdayToInt w) mod 7
      in
        {year = y, month = m, day = #day last - back}
      end

  (* ===================================================================== *)
  (* Sub-second instants and duration units                                *)
  (* ===================================================================== *)

  val millionL : LargeInt.int = 1000000

  fun toEpochNano (dt as {time, ...} : datetime) =
      toEpochSecond dt * billion + LargeInt.fromInt (#nano time)

  (* nano >= 0, so flooring the nanosecond count floors the instant. *)
  fun toEpochMilli dt = toEpochNano dt div millionL

  fun fromEpochNano n =
      let
        val {date, time = {hour, minute, second, ...}} =
            fromEpochSecond (n div billion)
      in
        { date = date,
          time = { hour = hour, minute = minute, second = second,
                   nano = LargeInt.toInt (n mod billion) } }
      end

  fun fromEpochMilli ms = fromEpochNano (ms * millionL)

  val zeroDuration : duration = { seconds = 0, nanos = 0 }

  fun durationFromNanos n = normalizeDuration (0, n)
  fun durationFromMicros u = normalizeDuration (0, u * 1000)
  fun durationFromMillis ms = normalizeDuration (0, ms * millionL)

  fun durationOf {days, hours, minutes, seconds, nanos} =
      normalizeDuration
        (LargeInt.fromInt days * secondsPerDayL
         + LargeInt.fromInt hours * 3600
         + LargeInt.fromInt minutes * 60
         + LargeInt.fromInt seconds,
         LargeInt.fromInt nanos)

  fun durationToNanos ({seconds, nanos} : duration) =
      seconds * billion + LargeInt.fromInt nanos

  fun durationToMillis d = durationToNanos d div millionL

  (* Both go through the exact total, so a record that is not normalized
     (nanos outside [0, 1e9), built by hand) is read by its value, like
     durationToNanos and divDuration do. On a normalized duration this is
     the sign of #seconds, and absDuration returns its argument unchanged
     when it is not negative. *)
  fun isNegativeDuration d = durationToNanos d < 0

  fun absDuration d = durationFromNanos (LargeInt.abs (durationToNanos d))

  fun divDuration (d, k) =
      if k = 0 then raise Div
      else durationFromNanos (durationToNanos d div LargeInt.fromInt k)

  (* ===================================================================== *)
  (* Time of day                                                           *)
  (* ===================================================================== *)

  val noon : time = { hour = 12, minute = 0, second = 0, nano = 0 }

  fun timeFromSecondOfDay s =
      if s < 0 orelse s >= 86400
      then raise Invalid ("second of day out of range: " ^ Int.toString s)
      else { hour = s div 3600, minute = s mod 3600 div 60,
             second = s mod 60, nano = 0 }

  (* ---- shared positional scanners (no String.tokens: every separator is
     checked where it must stand) ---- *)

  fun charAt (s, i, c) = i < String.size s andalso String.sub (s, i) = c

  (* "hh:mm:ss" at index i -> (hh, mm, ss, next); fields are not range-checked. *)
  fun scanHMS (s, i) =
      case takeDigits (s, i, 2) of
          NONE => NONE
        | SOME (hh, i1) =>
            if not (charAt (s, i1, #":")) then NONE
            else
              (case takeDigits (s, i1 + 1, 2) of
                   NONE => NONE
                 | SOME (mm, i2) =>
                     if not (charAt (s, i2, #":")) then NONE
                     else
                       (case takeDigits (s, i2 + 1, 2) of
                            NONE => NONE
                          | SOME (ss, i3) => SOME (hh, mm, ss, i3)))

  (* An optional ".digits" at index i -> (nanoseconds from the first nine
     digits, number of digits, next). A "." with no digit after it is NONE. *)
  fun scanFraction (s, i) =
      if not (charAt (s, i, #".")) then SOME (0, 0, i)
      else
        let
          val n = String.size s
          fun loop (j, acc, count) =
              if j < n andalso Char.isDigit (String.sub (s, j))
              then loop (j + 1,
                         if count < 9
                         then acc * 10 + (Char.ord (String.sub (s, j)) - Char.ord #"0")
                         else acc,
                         count + 1)
              else (j, acc, count)
          val (j, acc, count) = loop (i + 1, 0, 0)
          fun scale (v, c) = if c >= 9 then v else scale (v * 10, c + 1)
        in
          if count = 0 then NONE else SOME (scale (acc, count), count, j)
        end

  (* "Z", "z", "+hh:mm" or "-hh:mm" at index i, and "+hh:mm:ss" when
     `seconds` is true -> (seconds east of UTC, next). *)
  fun scanOffset seconds (s, i) =
      if charAt (s, i, #"Z") orelse charAt (s, i, #"z") then SOME (0, i + 1)
      else if not (charAt (s, i, #"+") orelse charAt (s, i, #"-")) then NONE
      else
        case takeDigits (s, i + 1, 2) of
            NONE => NONE
          | SOME (hh, i1) =>
              if not (charAt (s, i1, #":")) then NONE
              else
                (case takeDigits (s, i1 + 1, 2) of
                     NONE => NONE
                   | SOME (mm, i2) =>
                       let
                         val sign = if String.sub (s, i) = #"-" then ~1 else 1
                         val tail =
                             if seconds andalso charAt (s, i2, #":")
                             then takeDigits (s, i2 + 1, 2)
                             else SOME (0, i2)
                       in
                         case tail of
                             NONE => NONE
                           | SOME (ss, i3) =>
                               if hh <= 23 andalso mm <= 59 andalso ss <= 59
                               then SOME (sign * (hh * 3600 + mm * 60 + ss), i3)
                               else NONE
                       end)

  (* A year as formatISO writes it: optional "-", then four or more digits.
     At most seven significant digits are converted (one more than maxYear
     has, for the week-year after maxYear), so nothing can overflow. *)
  fun scanYear s =
      let
        val n = String.size s
        val neg = charAt (s, 0, #"-")
        val start = if neg then 1 else 0
        fun skip p i = if i < n andalso p (String.sub (s, i)) then skip p (i + 1) else i
        val yearEnd = skip Char.isDigit start
        val sigStart = Int.min (skip (fn c => c = #"0") start, yearEnd)
      in
        if yearEnd - start < 4 orelse yearEnd - sigStart > 7 then NONE
        else
          case takeDigits (s, sigStart, yearEnd - sigStart) of
              SOME (y, _) => SOME (if neg then ~y else y, yearEnd)
            | NONE => NONE
      end

  fun parseTimeISO s =
      case scanHMS (s, 0) of
          NONE => NONE
        | SOME (hh, mm, ss, i) =>
            (case scanFraction (s, i) of
                 NONE => NONE
               | SOME (nano, digits, j) =>
                   if j = String.size s andalso digits <= 9
                   then mkTime (hh, mm, ss, nano) else NONE)

  fun formatTimeISO (t as {hour, minute, second, nano} : time) =
      if isValidTime t
      then pad2 hour ^ ":" ^ pad2 minute ^ ":" ^ pad2 second ^ formatFraction nano
      else raise Invalid (formatBadTime t)

  val nanosPerDayL : LargeInt.int = 86400000000000
  val minInt32L : LargeInt.int = ~2147483648
  val maxInt32L : LargeInt.int = 2147483647

  fun addToTime (t, d) =
      let
        val total = nanoOfDay t + durationToNanos d
        val carry = total div nanosPerDayL
      in
        if carry < minInt32L orelse carry > maxInt32L
        then raise Invalid ("day carry out of range: " ^ LargeInt.toString carry)
        else (timeFromNanoOfDay (total mod nanosPerDayL), LargeInt.toInt carry)
      end

  fun diffTime (a, b) = durationFromNanos (nanoOfDay a - nanoOfDay b)

  fun truncateToSeconds (t as {hour, minute, second, ...} : time) =
      if isValidTime t
      then {hour = hour, minute = minute, second = second, nano = 0}
      else raise Invalid (formatBadTime t)

  fun truncateToMinutes (t as {hour, minute, ...} : time) =
      if isValidTime t
      then {hour = hour, minute = minute, second = 0, nano = 0}
      else raise Invalid (formatBadTime t)

  (* ===================================================================== *)
  (* Retained UTC offsets                                                  *)
  (* ===================================================================== *)

  type zoned = { wall : datetime, offset : int }

  fun isValidOffset off = off > ~86400 andalso off < 86400

  fun requireOffset off =
      if isValidOffset off then ()
      else raise Invalid ("offset out of range: " ^ Int.toString off)

  fun isValidZoned ({wall, offset} : zoned) =
      isValidDateTime wall andalso isValidOffset offset

  fun shiftSeconds (dt, secs) =
      addDuration (dt, durationFromSeconds (LargeInt.fromInt secs))

  fun toUtc ({wall, offset} : zoned) =
      (requireOffset offset; shiftSeconds (wall, ~offset))

  fun atOffset offset utc : zoned =
      (requireOffset offset;
       {wall = shiftSeconds (utc, offset), offset = offset})

  fun atZone rule utc = atOffset (rule utc) utc

  fun parseOffsetISO s =
      case scanOffset true (s, 0) of
          SOME (off, i) => if i = String.size s then SOME off else NONE
        | NONE => NONE

  fun formatOffsetISO off =
      let
        val () = requireOffset off
        val a = Int.abs off
        val secs = a mod 60
      in
        if off = 0 then "Z"
        else (if off < 0 then "-" else "+")
             ^ pad2 (a div 3600) ^ ":" ^ pad2 (a mod 3600 div 60)
             ^ (if secs = 0 then "" else ":" ^ pad2 secs)
      end

  fun indexOf (s, c) =
      let
        fun loop i =
            if i >= String.size s then NONE
            else if String.sub (s, i) = c then SOME i
            else loop (i + 1)
      in
        loop 0
      end

  fun parseZonedISO s =
      case indexOf (s, #"T") of
          NONE => NONE
        | SOME ti =>
            (case (parseISO (String.substring (s, 0, ti)), scanHMS (s, ti + 1)) of
                 (SOME date, SOME (hh, mm, ss, i)) =>
                   (case scanFraction (s, i) of
                        NONE => NONE
                      | SOME (nano, digits, j) =>
                          let
                            val offset =
                                if j = String.size s then SOME NONE
                                else
                                  case scanOffset true (s, j) of
                                      SOME (off, k) =>
                                        if k = String.size s then SOME (SOME off)
                                        else NONE
                                    | NONE => NONE
                          in
                            case (offset, mkTime (hh, mm, ss, nano)) of
                                (SOME off, SOME time) =>
                                  if digits <= 9
                                  then SOME { wall = {date = date, time = time},
                                              offset = off }
                                  else NONE
                              | _ => NONE
                          end)
               | _ => NONE)

  fun formatBadZoned () = "invalid zoned datetime"

  fun formatZonedISO (z as {wall = {date, time}, offset} : zoned) =
      if isValidZoned z
      then formatISO date ^ "T" ^ formatTimeISO time ^ formatOffsetISO offset
      else raise Invalid (formatBadZoned ())

  (* ===================================================================== *)
  (* RFC 3339 (Klyne & Newman, "Date and Time on the Internet: Timestamps", *)
  (* July 2002), section 5.6 grammar                                       *)
  (* ===================================================================== *)

  fun parseRfc3339 {leapSecond} s =
      let
        val tOk = charAt (s, 10, #"T") orelse charAt (s, 10, #"t")
      in
        if not (tOk andalso charAt (s, 4, #"-") andalso charAt (s, 7, #"-"))
        then NONE
        else
          case (takeDigits (s, 0, 4), takeDigits (s, 5, 2), takeDigits (s, 8, 2),
                scanHMS (s, 11)) of
              (SOME (y, _), SOME (mo, _), SOME (d, _), SOME (hh, mm, ss, i)) =>
                (case scanFraction (s, i) of
                     NONE => NONE
                   | SOME (nano, _, j) =>
                       (case scanOffset false (s, j) of
                            NONE => NONE
                          | SOME (off, k) =>
                              if k <> String.size s then NONE
                              else rfc3339Value leapSecond (y, mo, d, hh, mm, ss, nano, off)))
            | _ => NONE
      end
  and rfc3339Value leapSecond (y, mo, d, hh, mm, ss, nano, off) =
      let
        (* section 5.7: a leap second is 23:59:60 UTC, whatever the offset *)
        val leap = ss = 60
        val leapOk = leapSecond andalso hh <= 23 andalso mm <= 59
                     andalso (hh * 3600 + mm * 60 - off) mod 86400 = 86340
        val time = if leap then mkTime (hh, mm, 59, 999999999)
                   else mkTime (hh, mm, ss, nano)
      in
        case (mkDate (y, mo, d), time) of
            (SOME date, SOME t) =>
              if leap andalso not leapOk then NONE
              else SOME {wall = {date = date, time = t}, offset = off}
          | _ => NONE
      end

  fun formatRfc3339 {digits} (z as {wall = {date, time}, offset} : zoned) =
      let
        val {hour, minute, second, nano} = time
      in
        (* Validate before any arithmetic on the fields: Int.abs and mod on
           an unchecked offset can raise Overflow (Int.minInt). *)
        if not (isValidZoned z) then raise Invalid (formatBadZoned ())
        else if #year date < 0 orelse #year date > 9999
        then raise Invalid ("RFC 3339 year out of range: " ^ Int.toString (#year date))
        else if digits < 0 orelse digits > 9
        then raise Invalid ("fraction digits out of range: " ^ Int.toString digits)
        else if offset mod 60 <> 0
        then raise Invalid ("RFC 3339 offset not in whole minutes: " ^ Int.toString offset)
        else
          formatISO date ^ "T" ^ pad2 hour ^ ":" ^ pad2 minute ^ ":" ^ pad2 second
          ^ (if digits = 0 then ""
             else "." ^ String.substring
                          (StringCvt.padLeft #"0" 9 (Int.toString nano), 0, digits))
          ^ formatOffsetISO offset
      end

  (* ===================================================================== *)
  (* ISO 8601 week dates and ordinal dates                                 *)
  (* ===================================================================== *)

  (* A year has 53 ISO weeks when 1 January is a Thursday, or a Wednesday in
     a leap year; equivalently when 31 December of that year is a Thursday or
     31 December of the year before is a Wednesday. p r is the weekday
     (0 = Sunday) of 31 December of year r; it repeats every 400 years
     (146097 days = 20871 weeks), so the year is reduced first and no input
     can overflow. *)
  fun weeksInIsoYear y =
      let
        fun p r = (r + r div 4 - r div 100 + r div 400) mod 7
        val r = y mod 400
      in
        if p r = 4 orelse p ((r + 399) mod 400) = 3 then 53 else 52
      end

  fun isoWeek (date as {year, ...} : date) =
      let
        val wd = isoWeekdayNumber date          (* validates *)
        val w = (dayOfYear date - wd + 10) div 7
      in
        if w < 1
        then {weekYear = year - 1, week = weeksInIsoYear (year - 1), weekday = wd}
        else if w > weeksInIsoYear year
        then {weekYear = year + 1, week = 1, weekday = wd}
        else {weekYear = year, week = w, weekday = wd}
      end

  fun fromIsoWeek {weekYear, week, weekday} =
      if weekYear < minYear - 1 orelse weekYear > maxYear + 1
         orelse week < 1 orelse weekday < 1 orelse weekday > 7
         orelse week > weeksInIsoYear weekYear
      then NONE
      else
        let
          (* 4 January is always in week 1; epoch day 0 was a Thursday *)
          val jan4 = daysFromCivil (weekYear, 1, 4)
          val monday1 = jan4 - (jan4 + 3) mod 7
          val e = monday1 + (week - 1) * 7 + weekday - 1
        in
          if e < minEpochDay orelse e > maxEpochDay then NONE
          else SOME (civilFromDays e)
        end

  fun formatWeekISO date =
      let val {weekYear, week, weekday} = isoWeek date
      in pad4 weekYear ^ "-W" ^ pad2 week ^ "-" ^ Int.toString weekday end

  fun parseWeekISO s =
      case scanYear s of
          NONE => NONE
        | SOME (y, i) =>
            if not (charAt (s, i, #"-") andalso charAt (s, i + 1, #"W")
                    andalso charAt (s, i + 4, #"-") andalso String.size s = i + 6)
            then NONE
            else
              (case (takeDigits (s, i + 2, 2), takeDigits (s, i + 5, 1)) of
                   (SOME (w, _), SOME (d, _)) =>
                     fromIsoWeek {weekYear = y, week = w, weekday = d}
                 | _ => NONE)

  fun formatOrdinalISO (date as {year, ...} : date) =
      let val n = dayOfYear date    (* validates; must run before pad4 *)
      in pad4 year ^ "-" ^ StringCvt.padLeft #"0" 3 (Int.toString n) end

  fun parseOrdinalISO s =
      case scanYear s of
          NONE => NONE
        | SOME (y, i) =>
            if not (charAt (s, i, #"-") andalso String.size s = i + 4) then NONE
            else
              (case takeDigits (s, i + 1, 3) of
                   SOME (n, _) => fromYearDay (y, n)
                 | NONE => NONE)
end
