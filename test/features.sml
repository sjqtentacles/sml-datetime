(* Tests for the additive API (ordering, weekdays, calendar arithmetic,
   sub-second instants, time of day, retained offsets, RFC 3339, ISO week and
   ordinal dates) plus known-answer and oracle tests for the original API.

   Each group is its own function so that no single function grows large.
   Expected values that are not derivable by hand were checked against
   CPython's `datetime` (toordinal, isocalendar, timestamp); the RFC 3339
   strings are the examples of RFC 3339 section 5.8. *)

structure FeatureTests =
struct
  open Harness

  structure D = DateTime

  fun raisesInvalid (thunk : unit -> 'a) : bool =
      (ignore (thunk ()); false)
      handle D.Invalid _ => true | _ => false

  fun d (y, m, dd) : D.date = {year = y, month = m, day = dd}
  fun tm (h, mi, s, n) : D.time = {hour = h, minute = mi, second = s, nano = n}
  fun dt (y, mo, da, h, mi, s, n) : D.datetime =
      {date = d (y, mo, da), time = tm (h, mi, s, n)}
  fun dur (s, n) : D.duration = {seconds = s, nanos = n}
  fun zn (x, off) : D.zoned = {wall = x, offset = off}

  val iso = D.formatISO
  fun isoOpt NONE = "NONE"
    | isoOpt (SOME x) = iso x
  fun dtOpt NONE = "NONE"
    | dtOpt (SOME x) = D.formatDateTimeISO x
  fun durStr ({seconds, nanos} : D.duration) =
      LargeInt.toString seconds ^ "s+" ^ Int.toString nanos ^ "ns"
  fun ordStr LESS = "LESS" | ordStr EQUAL = "EQUAL" | ordStr GREATER = "GREATER"
  fun timeOpt NONE = "NONE"
    | timeOpt (SOME t) = D.formatTimeISO t
  fun periodStr ({years, months, days} : D.period) =
      Int.toString years ^ "y" ^ Int.toString months ^ "m" ^ Int.toString days ^ "d"
  fun intOpt NONE = "NONE"
    | intOpt (SOME n) = Int.toString n
  fun largeStr n = LargeInt.toString n
  fun zonedStr z = D.formatZonedISO z
  fun zonedOpt NONE = "NONE"
    | zonedOpt (SOME z) = zonedStr z

  fun checkDate name (expected, actual) = checkString name (iso expected, iso actual)
  fun checkDateOpt name (expected, actual) =
      checkString name (isoOpt expected, isoOpt actual)
  fun checkDT name (expected, actual) =
      checkString name (D.formatDateTimeISO expected, D.formatDateTimeISO actual)
  fun checkDur name (expected, actual) = checkString name (durStr expected, durStr actual)
  fun checkOrd name (expected, actual) = checkString name (ordStr expected, ordStr actual)
  fun checkLarge name (expected : LargeInt.int, actual) =
      checkString name (largeStr expected, largeStr actual)
  fun checkInvalid name thunk = check name (raisesInvalid thunk)

  (* Extreme ints, read through refs so no compiler folds them into the
     call sites. Where the default int has no bounds the 32-bit ones stand in. *)
  val minInt32Ref = ref (~2147483647 - 1)
  val minIntRef = ref (case Int.minInt of SOME m => m | NONE => ~2147483647 - 1)
  val maxIntRef = ref (case Int.maxInt of SOME m => m | NONE => 2147483647)

  fun prop name p =
      check name (case Check.quickCheck p of
                      Check.Passed _ => true
                    | Check.Failed _ => false)

  (* ---- generators ---- *)

  (* about -3500 .. +6077, both sides of year 0 *)
  val dayGen = Check.choose (~2000000, 1500000)
  val dateGen = Check.map D.fromEpochDay dayGen
  val timeGen =
      Check.map2 (fn s => fn n =>
                     let val {hour, minute, second, ...} = D.timeFromSecondOfDay s
                     in tm (hour, minute, second, n) end)
                 (Check.choose (0, 86399)) (Check.choose (0, 999999999))
  val datetimeGen =
      Check.map2 (fn date => fn time => {date = date, time = time} : D.datetime)
                 dateGen timeGen
  val durGen =
      Check.map2 (fn s => fn n => dur (Int.toLarge s, n))
                 (Check.choose (~1000000000, 1000000000))
                 (Check.choose (0, 999999999))
  val weekdayGen = Check.elements [D.Sun, D.Mon, D.Tue, D.Wed, D.Thu, D.Fri, D.Sat]
  (* whole-minute offsets within +/-18:00 *)
  val offsetGen = Check.map (fn m => m * 60) (Check.choose (~1080, 1080))

  val dtStr = D.formatDateTimeISO
  fun weekdayName w = Int.toString (D.weekdayToInt w)

  (* ====================================================================== *)
  (* Known answers and oracles for the original API                         *)
  (* ====================================================================== *)

  fun epochDayTable () =
      let
        val () = section "DateTime: epoch-day known answers"
        val table =
            [ ((0, 3, 1), ~719468), ((0, 1, 1), ~719528), ((~1, 2, 28), ~719835)
            , ((~4713, 11, 24), ~2440588)   (* Julian Day 0 *)
            , ((1, 1, 1), ~719162), ((1582, 10, 15), ~141427)
            , ((1858, 11, 17), ~40587)      (* Modified Julian Day 0 *)
            , ((1970, 1, 1), 0), ((2000, 3, 1), 11017)
            , ((2400, 12, 31), 157419), ((9999, 12, 31), 2932896) ]
        fun one (ymd, e) =
            let val date = d ymd
            in checkInt ("toEpochDay " ^ iso date) (e, D.toEpochDay date);
               checkDate ("fromEpochDay " ^ Int.toString e) (date, D.fromEpochDay e)
            end
      in
        List.app one table
      end

  (* Step a (y, m, d) counter with nothing but daysInMonth, and a weekday
     counter by hand, from -0800-01-01 (epoch day ~1011722, a Saturday: two
     whole 400-year cycles before 0000-01-01) to 2400-12-31. *)
  fun dayWalk () =
      let
        val () = section "DateTime: day-by-day walk"
        fun loop (y, m, dd, e, w, n) =
            if y > 2400 then (n, e - 1)
            else
              let
                val date = d (y, m, dd)
                val ok = D.fromEpochDay e = date andalso D.toEpochDay date = e
                         andalso D.dayOfWeek date = w
                val w' = if w = 6 then 0 else w + 1
              in
                if not ok then (~1, e)
                else if dd < D.daysInMonth (y, m) then loop (y, m, dd + 1, e + 1, w', n + 1)
                else if m < 12 then loop (y, m + 1, 1, e + 1, w', n + 1)
                else loop (y + 1, 1, 1, e + 1, w', n + 1)
              end
        val (count, last) = loop (~800, 1, 1, ~1011722, 6, 0)
      in
        checkInt "walk -0800-01-01 .. 2400-12-31 visits every day" (1169142, count);
        checkInt "walk ends on epoch day 157419" (157419, last)
      end

  fun weekdayKnown () =
      let
        val () = section "DateTime: every dayOfWeek value"
        (* 2024-09-01 was a Sunday *)
        fun one i =
            checkInt ("dayOfWeek 2024-09-0" ^ Int.toString (i + 1))
                     (i, D.dayOfWeek (d (2024, 9, i + 1)))
      in
        List.app one [0, 1, 2, 3, 4, 5, 6];
        checkInt "dayOfWeek 0000-01-01 (Saturday)" (6, D.dayOfWeek (d (0, 1, 1)));
        checkInt "dayOfWeek -4713-11-24 (Monday)" (1, D.dayOfWeek (d (~4713, 11, 24)));
        checkInt "dayOfWeek 1969-07-20 (Sunday)" (0, D.dayOfWeek (d (1969, 7, 20)));
        checkInt "dayOfWeek 2000-02-29 (Tuesday)" (2, D.dayOfWeek (d (2000, 2, 29)));
        checkInt "dayOfWeek 2038-01-19 (Tuesday)" (2, D.dayOfWeek (d (2038, 1, 19)))
      end

  fun malformedInputs () =
      let
        val () = section "DateTime: malformed input tables"
        val badDates =
            [ "", "2024", "2024-01", "20240102", "2024--01-02", "2024-01-02-"
            , "--2024-01-02", "2024-1-02", "2024-01-2", "24-01-02", "2024/01/02"
            , "2024-01-02 ", " 2024-01-02", "2024-13-01", "2024-00-10"
            , "2024-01-00", "2024-01-32", "+2024-01-02", "2024-01-0x"
            , "2024-0x-01", "1000000-01-01", "-1000000-01-01", "2023-02-29"
            , "2024-01-02T", "2024-01-02Z", "2024-01-002" ]
        val badDateTimes =
            [ "2024-01-02t03:04:05Z", "2024-01-02T03:04:05+0530"
            , "2024-01-02T03:04:05.Z", "2024-01-02T03:04:05."
            , "2024-01-02T03:04:05.1234567890Z", "2024-01-02T03:04:60Z"
            , "2024-01-02T03:60:05Z", "2024-01-02T03:04:05+24:00"
            , "2024-01-02T03:04:05+05:60", "2024-01-02T03:04:05Z "
            , "2024-01-02T03:04Z", "2024-01-02T3:04:05Z", "2024-01-02T03:04:05ZZ"
            , "2024-01-02T03:04:05+05:30Z", "2024-01-02TT03:04:05Z"
            , "2024-01-02T03-04-05Z", "2024-01-02T03:04:05,5Z"
            , "2024-01-02T03:04:05.5.5Z", "2024-01-02T03:04:05+05", "2024-01-02T"
            , "T03:04:05Z", "2024-01-02T03:04:05 +05:30", "2024-01-02T03:04:05.-5Z" ]
        fun badDate s = checkDateOpt ("parseISO rejects \"" ^ s ^ "\"") (NONE, D.parseISO s)
        fun badDT s =
            checkString ("parseDateTimeISO rejects \"" ^ s ^ "\"")
                        ("NONE", dtOpt (D.parseDateTimeISO s))
        fun badZoned s =
            check ("parseZonedISO rejects \"" ^ s ^ "\"")
                  (not (isSome (D.parseZonedISO s)))
      in
        List.app badDate badDates;
        List.app badDT badDateTimes;
        List.app badZoned badDateTimes
      end

  fun invalidRecords () =
      let
        val () = section "DateTime: Invalid on invalid records"
        val badDate = d (2023, 2, 29)
        val badDate2 = d (2023, 13, 1)
        val good = d (2023, 2, 28)
        val badTime = tm (24, 0, 0, 0)
        val badNano = tm (0, 0, 0, 1000000000)
        val badDT1 : D.datetime = {date = badDate, time = D.midnight}
        val badDT2 : D.datetime = {date = good, time = badTime}
        val goodDT : D.datetime = {date = good, time = D.midnight}
        val oneSec = D.durationFromSeconds 1
      in
        checkInvalid "addDays on Feb 29 of a common year" (fn () => D.addDays badDate 1);
        checkInvalid "addDays on month 13" (fn () => D.addDays badDate2 0);
        checkInvalid "diffDays invalid left" (fn () => D.diffDays (badDate, good));
        checkInvalid "diffDays invalid right" (fn () => D.diffDays (good, badDate));
        checkInvalid "dayOfWeek invalid" (fn () => D.dayOfWeek badDate);
        checkInvalid "dayOfWeek year past maxYear" (fn () => D.dayOfWeek (d (1000000, 1, 1)));
        checkInvalid "secondOfDay hour 24" (fn () => D.secondOfDay badTime);
        checkInvalid "secondOfDay nano 1e9" (fn () => D.secondOfDay badNano);
        checkInvalid "secondOfDay negative minute" (fn () => D.secondOfDay (tm (1, ~1, 0, 0)));
        checkInvalid "nanoOfDay second 60" (fn () => D.nanoOfDay (tm (23, 59, 60, 0)));
        checkInvalid "toEpochSecond invalid date" (fn () => D.toEpochSecond badDT1);
        checkInvalid "toEpochSecond invalid time" (fn () => D.toEpochSecond badDT2);
        checkInvalid "addDuration invalid date" (fn () => D.addDuration (badDT1, oneSec));
        checkInvalid "addDuration invalid time" (fn () => D.addDuration (badDT2, oneSec));
        checkInvalid "subDuration invalid date" (fn () => D.subDuration (badDT1, oneSec));
        checkInvalid "diff invalid left" (fn () => D.diff (badDT1, goodDT));
        checkInvalid "diff invalid right" (fn () => D.diff (goodDT, badDT2))
      end

  fun durationLaws () =
      let
        val () = section "DateTime: duration laws (sml-check)"
        val g = (durGen, durStr)
      in
        prop "prop: addDurations is commutative"
             (Check.forAll2 g g (fn (a, b) => D.addDurations (a, b) = D.addDurations (b, a)));
        prop "prop: addDurations is associative"
             (Check.forAll3 g g g
                (fn (a, b, c) =>
                    D.addDurations (D.addDurations (a, b), c)
                    = D.addDurations (a, D.addDurations (b, c))));
        prop "prop: negateDuration is an involution"
             (Check.forAll durGen durStr
                (fn a => D.negateDuration (D.negateDuration a) = a));
        prop "prop: a + (-a) = 0"
             (Check.forAll durGen durStr
                (fn a => D.addDurations (a, D.negateDuration a) = D.zeroDuration));
        prop "prop: subDurations (a, b) = addDurations (a, negate b)"
             (Check.forAll2 g g
                (fn (a, b) =>
                    D.subDurations (a, b) = D.addDurations (a, D.negateDuration b)));
        prop "prop: results stay normalized"
             (Check.forAll2 g g
                (fn (a, b) =>
                    D.isValidDuration (D.addDurations (a, b))
                    andalso D.isValidDuration (D.subDurations (a, b))
                    andalso D.isValidDuration (D.negateDuration a)
                    andalso D.isValidDuration (D.scaleDuration (a, ~7))));
        prop "prop: scaleDuration by k is k-fold addition (k in -4..4)"
             (Check.forAll2 g (Check.choose (~4, 4), Int.toString)
                (fn (a, k) =>
                    let
                      fun rep (0, acc) = acc
                        | rep (i, acc) = rep (i - 1, D.addDurations (acc, a))
                      val pos = rep (Int.abs k, D.zeroDuration)
                    in
                      D.scaleDuration (a, k)
                      = (if k < 0 then D.negateDuration pos else pos)
                    end));
        prop "prop: addDuration (b, diff (a, b)) = a with nanos"
             (Check.forAll2 (datetimeGen, dtStr) (datetimeGen, dtStr)
                (fn (a, b) => D.addDuration (b, D.diff (a, b)) = a));
        prop "prop: diff (a, b) = negate (diff (b, a))"
             (Check.forAll2 (datetimeGen, dtStr) (datetimeGen, dtStr)
                (fn (a, b) => D.diff (a, b) = D.negateDuration (D.diff (b, a))));
        prop "prop: subDuration undoes addDuration"
             (Check.forAll2 (datetimeGen, dtStr) g
                (fn (a, x) => D.subDuration (D.addDuration (a, x), x) = a));
        checkDur "scaleDuration by ~1 of 0.5s" (dur (~1, 500000000),
                                               D.scaleDuration (dur (0, 500000000), ~1));
        checkDur "scaleDuration by ~3 of 1.25s" (dur (~4, 250000000),
                                                D.scaleDuration (dur (1, 250000000), ~3));
        checkDur "scaleDuration by 0" (dur (0, 0), D.scaleDuration (dur (~9, 999999999), 0));
        checkDur "negate of 0" (dur (0, 0), D.negateDuration (dur (0, 0)));
        checkDur "negate of 1ns" (dur (~1, 999999999), D.negateDuration (dur (0, 1)))
      end

  fun epochSecondKnown () =
      let
        val () = section "DateTime: epoch-second known answers"
      in
        checkDT "fromEpochSecond 2147483647" (dt (2038, 1, 19, 3, 14, 7, 0),
                                             D.fromEpochSecond 2147483647);
        checkDT "fromEpochSecond 2147483648" (dt (2038, 1, 19, 3, 14, 8, 0),
                                             D.fromEpochSecond 2147483648);
        checkLarge "toEpochSecond 2038-01-19T03:14:08Z"
                   (2147483648, D.toEpochSecond (dt (2038, 1, 19, 3, 14, 8, 0)));
        checkDT "fromEpochSecond ~2147483649" (dt (1901, 12, 13, 20, 45, 51, 0),
                                              D.fromEpochSecond ~2147483649);
        checkDT "fromEpochSecond ~1" (dt (1969, 12, 31, 23, 59, 59, 0), D.fromEpochSecond ~1);
        checkLarge "toEpochSecond 0000-01-01" (~62167219200,
                                               D.toEpochSecond (dt (0, 1, 1, 0, 0, 0, 0)));
        checkLarge "toEpochSecond 9999-12-31T23:59:59" (253402300799,
                       D.toEpochSecond (dt (9999, 12, 31, 23, 59, 59, 0)));
        checkDT "fromEpochSecond 1e9" (dt (2001, 9, 9, 1, 46, 40, 0),
                                       D.fromEpochSecond 1000000000);
        prop "prop: epoch day round-trips on both sides of year 0"
             (Check.forAll dayGen Int.toString
                (fn n => D.toEpochDay (D.fromEpochDay n) = n
                         andalso D.isValid (D.fromEpochDay n)));
        prop "prop: consecutive epoch days are consecutive dates and weekdays"
             (Check.forAll dayGen Int.toString
                (fn n =>
                    let val a = D.fromEpochDay n and b = D.fromEpochDay (n + 1)
                    in D.addDays a 1 = b andalso D.diffDays (b, a) = 1
                       andalso D.dayOfWeek b = (D.dayOfWeek a + 1) mod 7
                       andalso D.compareDate (a, b) = LESS
                    end));
        prop "prop: formatISO/parseISO round-trip incl. negative years"
             (Check.forAll dayGen Int.toString
                (fn n => D.parseISO (iso (D.fromEpochDay n)) = SOME (D.fromEpochDay n)))
      end

  (* ====================================================================== *)
  (* Ordering, constructors, weekdays                                       *)
  (* ====================================================================== *)

  fun orderingTests () =
      let
        val () = section "DateTime: ordering and checked constructors"
        val a = d (2024, 2, 29)
      in
        checkOrd "compareDate equal" (EQUAL, D.compareDate (a, a));
        checkOrd "compareDate by day" (LESS, D.compareDate (d (2024, 2, 28), a));
        checkOrd "compareDate by month" (GREATER, D.compareDate (d (2024, 3, 1), a));
        checkOrd "compareDate by year" (LESS, D.compareDate (d (2023, 12, 31), a));
        checkOrd "compareDate year beats month" (GREATER, D.compareDate (d (2025, 1, 1), d (2024, 12, 31)));
        checkOrd "compareDate negative years" (LESS, D.compareDate (d (~5, 1, 1), d (~4, 1, 1)));
        checkOrd "compareTime equal" (EQUAL, D.compareTime (D.noon, D.noon));
        checkOrd "compareTime by hour" (LESS, D.compareTime (D.midnight, D.noon));
        checkOrd "compareTime by minute" (GREATER, D.compareTime (tm (1, 2, 0, 0), tm (1, 1, 59, 999)));
        checkOrd "compareTime by second" (LESS, D.compareTime (tm (1, 1, 1, 5), tm (1, 1, 2, 0)));
        checkOrd "compareTime by nano" (GREATER, D.compareTime (tm (1, 1, 1, 5), tm (1, 1, 1, 4)));
        checkOrd "compareDateTime date first"
                 (LESS, D.compareDateTime (dt (2024, 1, 1, 23, 0, 0, 0), dt (2024, 1, 2, 0, 0, 0, 0)));
        checkOrd "compareDateTime then time"
                 (GREATER, D.compareDateTime (dt (2024, 1, 1, 0, 0, 0, 1), dt (2024, 1, 1, 0, 0, 0, 0)));
        checkOrd "compareDateTime equal"
                 (EQUAL, D.compareDateTime (dt (2024, 1, 1, 0, 0, 0, 1), dt (2024, 1, 1, 0, 0, 0, 1)));
        checkOrd "compareDuration -0.5s < 0" (LESS, D.compareDuration (dur (~1, 500000000), dur (0, 0)));
        checkOrd "compareDuration -0.5s > -1s" (GREATER, D.compareDuration (dur (~1, 500000000), dur (~1, 0)));
        checkOrd "compareDuration nanos" (LESS, D.compareDuration (dur (3, 1), dur (3, 2)));
        checkOrd "compareDuration equal" (EQUAL, D.compareDuration (dur (3, 1), dur (3, 1)));
        prop "prop: compareDate agrees with epoch-day order"
             (Check.forAll2 (dayGen, Int.toString) (dayGen, Int.toString)
                (fn (x, y) =>
                    D.compareDate (D.fromEpochDay x, D.fromEpochDay y) = Int.compare (x, y)));
        prop "prop: compareDateTime agrees with epoch-nanosecond order"
             (Check.forAll2 (datetimeGen, dtStr) (datetimeGen, dtStr)
                (fn (x, y) =>
                    D.compareDateTime (x, y)
                    = LargeInt.compare (D.toEpochNano x, D.toEpochNano y)));
        prop "prop: compareTime agrees with nanoOfDay order"
             (Check.forAll2 (timeGen, D.formatTimeISO) (timeGen, D.formatTimeISO)
                (fn (x, y) =>
                    D.compareTime (x, y) = LargeInt.compare (D.nanoOfDay x, D.nanoOfDay y)));
        prop "prop: compareDuration agrees with total nanoseconds"
             (Check.forAll2 (durGen, durStr) (durGen, durStr)
                (fn (x, y) =>
                    D.compareDuration (x, y)
                    = LargeInt.compare (D.durationToNanos x, D.durationToNanos y)));

        checkDateOpt "mkDate valid" (SOME a, D.mkDate (2024, 2, 29));
        checkDateOpt "mkDate Feb 29 common year" (NONE, D.mkDate (2023, 2, 29));
        checkDateOpt "mkDate month 0" (NONE, D.mkDate (2023, 0, 1));
        checkDateOpt "mkDate month 13" (NONE, D.mkDate (2023, 13, 1));
        checkDateOpt "mkDate day 0" (NONE, D.mkDate (2023, 1, 0));
        checkDateOpt "mkDate year past maxYear" (NONE, D.mkDate (1000000, 1, 1));
        checkDateOpt "mkDate maxYear" (SOME (d (999999, 12, 31)), D.mkDate (999999, 12, 31));
        checkDateOpt "mkDate minYear" (SOME (d (~999999, 1, 1)), D.mkDate (~999999, 1, 1));
        checkString "mkTime valid" ("23:59:59.999999999", timeOpt (D.mkTime (23, 59, 59, 999999999)));
        checkString "mkTime hour 24" ("NONE", timeOpt (D.mkTime (24, 0, 0, 0)));
        checkString "mkTime minute 60" ("NONE", timeOpt (D.mkTime (0, 60, 0, 0)));
        checkString "mkTime second 60" ("NONE", timeOpt (D.mkTime (0, 0, 60, 0)));
        checkString "mkTime nano 1e9" ("NONE", timeOpt (D.mkTime (0, 0, 0, 1000000000)));
        checkString "mkTime negative" ("NONE", timeOpt (D.mkTime (~1, 0, 0, 0)));
        checkString "mkDateTime valid" ("2024-02-29T12:00:00Z", dtOpt (D.mkDateTime (a, D.noon)));
        checkString "mkDateTime bad date" ("NONE", dtOpt (D.mkDateTime (d (2023, 2, 29), D.noon)));
        checkString "mkDateTime bad time" ("NONE", dtOpt (D.mkDateTime (a, tm (0, 0, 0, ~1))));

        check "isValidDuration normalized" (D.isValidDuration (dur (~5, 999999999)));
        check "isValidDuration zero" (D.isValidDuration D.zeroDuration);
        check "isValidDuration rejects negative nanos" (not (D.isValidDuration (dur (0, ~1))));
        check "isValidDuration rejects nanos = 1e9" (not (D.isValidDuration (dur (0, 1000000000))))
      end

  fun weekdayTests () =
      let
        val () = section "DateTime: weekdays"
        val all = [D.Sun, D.Mon, D.Tue, D.Wed, D.Thu, D.Fri, D.Sat]
      in
        checkIntList "weekdayToInt" ([0, 1, 2, 3, 4, 5, 6], List.map D.weekdayToInt all);
        check "weekdayFromInt inverts weekdayToInt"
              (List.all (fn w => D.weekdayFromInt (D.weekdayToInt w) = SOME w) all);
        check "weekdayFromInt 7" (D.weekdayFromInt 7 = NONE);
        check "weekdayFromInt ~1" (D.weekdayFromInt ~1 = NONE);
        check "weekday 1970-01-01 = Thu" (D.weekday (d (1970, 1, 1)) = D.Thu);
        check "weekday 2024-09-01 = Sun" (D.weekday (d (2024, 9, 1)) = D.Sun);
        check "weekday 2024-09-07 = Sat" (D.weekday (d (2024, 9, 7)) = D.Sat);
        check "weekday 2026-12-31 = Thu" (D.weekday (d (2026, 12, 31)) = D.Thu);
        checkIntList "isoWeekdayNumber over a week from Sunday 2024-09-01"
                     ([7, 1, 2, 3, 4, 5, 6],
                      List.map (fn i => D.isoWeekdayNumber (d (2024, 9, i))) [1, 2, 3, 4, 5, 6, 7]);
        checkInvalid "weekday invalid date" (fn () => D.weekday (d (2024, 2, 30)));
        checkInvalid "isoWeekdayNumber invalid date" (fn () => D.isoWeekdayNumber (d (2024, 0, 1)));
        prop "prop: weekday matches dayOfWeek"
             (Check.forAll dayGen Int.toString
                (fn n =>
                    let val date = D.fromEpochDay n
                    in D.weekdayToInt (D.weekday date) = D.dayOfWeek date
                       andalso D.isoWeekdayNumber date mod 7 = D.dayOfWeek date
                    end))
      end

  (* ====================================================================== *)
  (* Calendar arithmetic                                                    *)
  (* ====================================================================== *)

  fun monthArithmetic () =
      let
        val () = section "DateTime: addMonths / addYears / periods"
        fun per (y, m, dd) : D.period = {years = y, months = m, days = dd}
      in
        checkDate "addMonths clamps Jan 31 + 1 (leap)" (d (2024, 2, 29), D.addMonths (d (2024, 1, 31), 1));
        checkDate "addMonths clamps Jan 31 + 1 (common)" (d (2023, 2, 28), D.addMonths (d (2023, 1, 31), 1));
        checkDate "addMonths Jan 31 + 2" (d (2024, 3, 31), D.addMonths (d (2024, 1, 31), 2));
        checkDate "addMonths Jan 31 + 3 clamps to Apr 30" (d (2024, 4, 30), D.addMonths (d (2024, 1, 31), 3));
        checkDate "addMonths 0" (d (2024, 1, 31), D.addMonths (d (2024, 1, 31), 0));
        checkDate "addMonths across year end" (d (2025, 1, 15), D.addMonths (d (2024, 11, 15), 2));
        checkDate "addMonths ~1 from January" (d (2023, 12, 15), D.addMonths (d (2024, 1, 15), ~1));
        checkDate "addMonths ~1 clamps Mar 31" (d (2024, 2, 29), D.addMonths (d (2024, 3, 31), ~1));
        checkDate "addMonths ~13" (d (2022, 12, 31), D.addMonths (d (2024, 1, 31), ~13));
        checkDate "addMonths 12 from leap day" (d (2025, 2, 28), D.addMonths (d (2024, 2, 29), 12));
        checkDate "addMonths 48 from leap day" (d (2028, 2, 29), D.addMonths (d (2024, 2, 29), 48));
        checkDate "addMonths across year 0" (d (~1, 12, 1), D.addMonths (d (0, 1, 1), ~1));
        checkDate "addMonths 25 from year -1" (d (1, 12, 30), D.addMonths (d (~1, 11, 30), 25));
        checkDate "addMonths to maxYear" (d (999999, 12, 1), D.addMonths (d (999999, 1, 1), 11));
        checkInvalid "addMonths past maxYear" (fn () => D.addMonths (d (999999, 12, 1), 1));
        checkInvalid "addMonths before minYear" (fn () => D.addMonths (d (~999999, 1, 31), ~1));
        checkInvalid "addMonths huge count" (fn () => D.addMonths (d (2024, 1, 1), 2000000000));
        checkInvalid "addMonths huge negative count" (fn () => D.addMonths (d (2024, 1, 1), ~2000000000));
        checkInvalid "addMonths invalid date" (fn () => D.addMonths (d (2023, 2, 29), 1));

        checkDate "addYears leap day + 1" (d (2025, 2, 28), D.addYears (d (2024, 2, 29), 1));
        checkDate "addYears leap day + 4" (d (2028, 2, 29), D.addYears (d (2024, 2, 29), 4));
        checkDate "addYears leap day - 124 (1900 is common)" (d (1900, 2, 28), D.addYears (d (2024, 2, 29), ~124));
        checkDate "addYears ordinary" (d (2034, 7, 4), D.addYears (d (2024, 7, 4), 10));
        checkDate "addYears to year 0" (d (0, 2, 29), D.addYears (d (2000, 2, 29), ~2000));
        checkInvalid "addYears past maxYear" (fn () => D.addYears (d (2024, 1, 1), 999999));
        checkInvalid "addYears huge count" (fn () => D.addYears (d (2024, 1, 1), 2000000000));
        checkInvalid "addYears invalid date" (fn () => D.addYears (d (2024, 4, 31), 1));

        checkDate "addPeriod 1y2m3d" (d (2025, 4, 18), D.addPeriod (d (2024, 2, 15), per (1, 2, 3)));
        checkDate "addPeriod clamps before adding days"
                  (d (2024, 3, 1), D.addPeriod (d (2024, 1, 31), per (0, 1, 1)));
        checkDate "addPeriod years and months clamp once"
                  (d (2025, 2, 28), D.addPeriod (d (2024, 1, 31), per (1, 1, 0)));
        checkDate "addPeriod negative" (d (2022, 11, 27), D.addPeriod (d (2024, 2, 29), per (~1, ~3, ~2)));
        checkDate "addPeriod zero" (d (2024, 2, 29), D.addPeriod (d (2024, 2, 29), per (0, 0, 0)));
        checkDate "addPeriod days only" (d (2024, 3, 1), D.addPeriod (d (2024, 2, 1), per (0, 0, 29)));
        checkInvalid "addPeriod out of range" (fn () => D.addPeriod (d (999999, 12, 31), per (0, 0, 1)));

        checkInt "monthsBetween whole" (14, D.monthsBetween (d (2025, 3, 15), d (2024, 1, 15)));
        checkInt "monthsBetween one day short" (13, D.monthsBetween (d (2025, 3, 14), d (2024, 1, 15)));
        checkInt "monthsBetween same date" (0, D.monthsBetween (d (2024, 1, 15), d (2024, 1, 15)));
        checkInt "monthsBetween negative whole" (~14, D.monthsBetween (d (2024, 1, 15), d (2025, 3, 15)));
        checkInt "monthsBetween negative, one day short" (~13, D.monthsBetween (d (2024, 1, 16), d (2025, 3, 15)));
        checkInt "monthsBetween Jan 31 -> Feb 28 is a month" (1, D.monthsBetween (d (2023, 2, 28), d (2023, 1, 31)));
        checkInt "monthsBetween Jan 31 -> Feb 27 is not" (0, D.monthsBetween (d (2023, 2, 27), d (2023, 1, 31)));
        checkInt "monthsBetween Mar 31 back to Feb 28" (~1, D.monthsBetween (d (2023, 2, 28), d (2023, 3, 31)));
        checkInt "monthsBetween Mar 31 back to Mar 1" (0, D.monthsBetween (d (2023, 3, 1), d (2023, 3, 31)));
        checkInt "monthsBetween across the whole range"
                 (23999987, D.monthsBetween (d (999999, 12, 31), d (~999999, 1, 1)));
        checkInvalid "monthsBetween invalid" (fn () => D.monthsBetween (d (2023, 2, 29), d (2023, 1, 1)));

        checkString "periodBetween 1y2m3d" ("1y2m3d", periodStr (D.periodBetween (d (2025, 4, 18), d (2024, 2, 15))));
        checkString "periodBetween same date" ("0y0m0d", periodStr (D.periodBetween (d (2024, 2, 15), d (2024, 2, 15))));
        checkString "periodBetween days only" ("0y0m20d", periodStr (D.periodBetween (d (2024, 3, 5), d (2024, 2, 14))));
        checkString "periodBetween borrows a month" ("0y1m28d", periodStr (D.periodBetween (d (2024, 3, 14), d (2024, 1, 15))));
        checkString "periodBetween end-of-month clamp" ("0y1m0d", periodStr (D.periodBetween (d (2023, 2, 28), d (2023, 1, 31))));
        checkString "periodBetween negative" ("-1y-2m-3d",
                    String.translate (fn #"~" => "-" | c => str c)
                      (periodStr (D.periodBetween (d (2024, 2, 15), d (2025, 4, 18)))));
        checkString "periodBetween birthday" ("54y5m11d", periodStr (D.periodBetween (d (2024, 6, 12), d (1970, 1, 1))));
        checkInvalid "periodBetween invalid" (fn () => D.periodBetween (d (2023, 1, 1), d (2023, 2, 30)));

        prop "prop: addPeriod (b, periodBetween (a, b)) = a"
             (Check.forAll2 (dateGen, iso) (dateGen, iso)
                (fn (a, b) => D.addPeriod (b, D.periodBetween (a, b)) = a));
        prop "prop: periodBetween fields share the sign of a - b"
             (Check.forAll2 (dateGen, iso) (dateGen, iso)
                (fn (a, b) =>
                    let
                      val {years, months, days} = D.periodBetween (a, b)
                      val sign = case D.compareDate (a, b) of LESS => ~1 | EQUAL => 0 | GREATER => 1
                      fun ok v = v = 0 orelse Int.sign v = sign
                    in
                      ok years andalso ok months andalso ok days
                      andalso Int.abs months < 12 andalso Int.abs days < 31
                    end));
        prop "prop: nearby dates also satisfy the period law"
             (Check.forAll2 (dateGen, iso) (Check.choose (~800, 800), Int.toString)
                (fn (b, n) =>
                    let val a = D.addDays b n
                        val p = D.periodBetween (a, b)
                    in D.addPeriod (b, p) = a
                       andalso #years p * 12 + #months p = D.monthsBetween (a, b)
                    end));
        prop "prop: monthsBetween is the furthest step that does not pass a"
             (Check.forAll2 (dateGen, iso) (Check.choose (~5000, 5000), Int.toString)
                (fn (b, n) =>
                    let
                      val a = D.addDays b n
                      val k = D.monthsBetween (a, b)
                      val here = D.compareDate (D.addMonths (b, k), a)
                    in
                      if n >= 0
                      then k >= 0 andalso here <> GREATER
                           andalso D.compareDate (D.addMonths (b, k + 1), a) = GREATER
                      else k <= 0 andalso here <> LESS
                           andalso D.compareDate (D.addMonths (b, k - 1), a) = LESS
                    end));
        prop "prop: addMonths keeps or clamps the day"
             (Check.forAll2 (dateGen, iso) (Check.choose (~3000, 3000), Int.toString)
                (fn (a, n) =>
                    let val b = D.addMonths (a, n)
                    in D.isValid b
                       andalso #day b = Int.min (#day a, D.daysInMonth (#year b, #month b))
                       andalso (#year b * 12 + #month b) - (#year a * 12 + #month a) = n
                    end));
        prop "prop: addYears (a, n) = addMonths (a, 12 n)"
             (Check.forAll2 (dateGen, iso) (Check.choose (~500, 500), Int.toString)
                (fn (a, n) => D.addYears (a, n) = D.addMonths (a, 12 * n)))
      end

  fun yearDayTests () =
      let
        val () = section "DateTime: day of year, quarters, month and year bounds"
      in
        checkInt "daysInYear 2024" (366, D.daysInYear 2024);
        checkInt "daysInYear 2023" (365, D.daysInYear 2023);
        checkInt "daysInYear 1900" (365, D.daysInYear 1900);
        checkInt "daysInYear 2000" (366, D.daysInYear 2000);
        checkInt "daysInYear 0" (366, D.daysInYear 0);
        checkInt "dayOfYear Jan 1" (1, D.dayOfYear (d (2024, 1, 1)));
        checkInt "dayOfYear Feb 29" (60, D.dayOfYear (d (2024, 2, 29)));
        checkInt "dayOfYear Mar 1 leap" (61, D.dayOfYear (d (2024, 3, 1)));
        checkInt "dayOfYear Mar 1 common" (60, D.dayOfYear (d (2023, 3, 1)));
        checkInt "dayOfYear Dec 31 leap" (366, D.dayOfYear (d (2024, 12, 31)));
        checkInt "dayOfYear Dec 31 common" (365, D.dayOfYear (d (2023, 12, 31)));
        checkInt "dayOfYear 2024-09-01" (245, D.dayOfYear (d (2024, 9, 1)));
        checkInt "dayOfYear in a negative year" (366, D.dayOfYear (d (~4, 12, 31)));
        checkInvalid "dayOfYear invalid" (fn () => D.dayOfYear (d (2023, 2, 29)));
        checkDateOpt "fromYearDay 1" (SOME (d (2024, 1, 1)), D.fromYearDay (2024, 1));
        checkDateOpt "fromYearDay 60 leap" (SOME (d (2024, 2, 29)), D.fromYearDay (2024, 60));
        checkDateOpt "fromYearDay 60 common" (SOME (d (2023, 3, 1)), D.fromYearDay (2023, 60));
        checkDateOpt "fromYearDay 366 leap" (SOME (d (2024, 12, 31)), D.fromYearDay (2024, 366));
        checkDateOpt "fromYearDay 366 common" (NONE, D.fromYearDay (2023, 366));
        checkDateOpt "fromYearDay 0" (NONE, D.fromYearDay (2024, 0));
        checkDateOpt "fromYearDay negative" (NONE, D.fromYearDay (2024, ~1));
        checkDateOpt "fromYearDay 367" (NONE, D.fromYearDay (2024, 367));
        checkDateOpt "fromYearDay year out of range" (NONE, D.fromYearDay (1000000, 1));
        checkDateOpt "fromYearDay minYear" (SOME (d (~999999, 1, 1)), D.fromYearDay (~999999, 1));
        checkIntList "quarter of each month"
                     ([1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4],
                      List.tabulate (12, fn i => D.quarter (d (2024, i + 1, 1))));
        checkInvalid "quarter invalid" (fn () => D.quarter (d (2024, 13, 1)));
        checkDate "startOfMonth" (d (2024, 2, 1), D.startOfMonth (d (2024, 2, 17)));
        checkDate "endOfMonth leap Feb" (d (2024, 2, 29), D.endOfMonth (d (2024, 2, 17)));
        checkDate "endOfMonth common Feb" (d (2023, 2, 28), D.endOfMonth (d (2023, 2, 1)));
        checkDate "endOfMonth April" (d (2024, 4, 30), D.endOfMonth (d (2024, 4, 30)));
        checkDate "startOfYear" (d (2024, 1, 1), D.startOfYear (d (2024, 2, 17)));
        checkDate "endOfYear" (d (2024, 12, 31), D.endOfYear (d (2024, 2, 17)));
        checkInvalid "startOfMonth invalid" (fn () => D.startOfMonth (d (2023, 2, 29)));
        checkInvalid "endOfMonth invalid" (fn () => D.endOfMonth (d (2023, 0, 1)));
        checkInvalid "startOfYear invalid" (fn () => D.startOfYear (d (2023, 2, 29)));
        checkInvalid "endOfYear invalid" (fn () => D.endOfYear (d (2023, 2, 29)));
        prop "prop: fromYearDay inverts dayOfYear"
             (Check.forAll dateGen iso
                (fn a => D.fromYearDay (#year a, D.dayOfYear a) = SOME a
                         andalso D.dayOfYear a = D.diffDays (a, D.startOfYear a) + 1
                         andalso D.dayOfYear (D.endOfYear a) = D.daysInYear (#year a)));
        prop "prop: endOfMonth is the day before the next month starts"
             (Check.forAll dateGen iso
                (fn a => D.addDays (D.endOfMonth a) 1 = D.addMonths (D.startOfMonth a, 1)))
      end

  fun weekdaySearch () =
      let
        val () = section "DateTime: weekday searches"
        val wed = d (2024, 9, 4)     (* a Wednesday *)
      in
        checkDate "startOfWeek Mon from Wednesday" (d (2024, 9, 2), D.startOfWeek D.Mon wed);
        checkDate "startOfWeek Sun from Wednesday" (d (2024, 9, 1), D.startOfWeek D.Sun wed);
        checkDate "startOfWeek Wed from Wednesday is itself" (wed, D.startOfWeek D.Wed wed);
        checkDate "startOfWeek Thu from Wednesday goes back six days" (d (2024, 8, 29), D.startOfWeek D.Thu wed);
        checkDate "startOfWeek Mon from Sunday" (d (2024, 8, 26), D.startOfWeek D.Mon (d (2024, 9, 1)));
        checkDate "nextWeekday Wed from Wednesday" (d (2024, 9, 11), D.nextWeekday D.Wed wed);
        checkDate "nextWeekday Thu from Wednesday" (d (2024, 9, 5), D.nextWeekday D.Thu wed);
        checkDate "nextWeekday Tue from Wednesday" (d (2024, 9, 10), D.nextWeekday D.Tue wed);
        checkDate "nextWeekday across a year end" (d (2025, 1, 6), D.nextWeekday D.Mon (d (2024, 12, 31)));
        checkDate "previousWeekday Wed from Wednesday" (d (2024, 8, 28), D.previousWeekday D.Wed wed);
        checkDate "previousWeekday Tue from Wednesday" (d (2024, 9, 3), D.previousWeekday D.Tue wed);
        checkDate "previousWeekday Thu from Wednesday" (d (2024, 8, 29), D.previousWeekday D.Thu wed);
        checkInvalid "startOfWeek invalid" (fn () => D.startOfWeek D.Mon (d (2024, 2, 30)));
        checkInvalid "nextWeekday out of range" (fn () => D.nextWeekday D.Mon (d (999999, 12, 31)));
        checkInvalid "previousWeekday out of range" (fn () => D.previousWeekday D.Mon (d (~999999, 1, 1)));

        (* US Thanksgiving: fourth Thursday of November *)
        checkDateOpt "4th Thu of Nov 2024" (SOME (d (2024, 11, 28)), D.nthWeekdayOfMonth (2024, 11, D.Thu, 4));
        checkDateOpt "4th Thu of Nov 2023" (SOME (d (2023, 11, 23)), D.nthWeekdayOfMonth (2023, 11, D.Thu, 4));
        checkDateOpt "1st Mon of Sep 2024" (SOME (d (2024, 9, 2)), D.nthWeekdayOfMonth (2024, 9, D.Mon, 1));
        checkDateOpt "1st Sun of Sep 2024 is the 1st" (SOME (d (2024, 9, 1)), D.nthWeekdayOfMonth (2024, 9, D.Sun, 1));
        checkDateOpt "5th Sun of Sep 2024" (SOME (d (2024, 9, 29)), D.nthWeekdayOfMonth (2024, 9, D.Sun, 5));
        checkDateOpt "5th Tue of Sep 2024 does not exist" (NONE, D.nthWeekdayOfMonth (2024, 9, D.Tue, 5));
        checkDateOpt "5th Thu of Feb 2024 (leap)" (SOME (d (2024, 2, 29)), D.nthWeekdayOfMonth (2024, 2, D.Thu, 5));
        checkDateOpt "5th of anything in Feb 2023" (NONE, D.nthWeekdayOfMonth (2023, 2, D.Wed, 5));
        checkDateOpt "n = 0" (NONE, D.nthWeekdayOfMonth (2024, 9, D.Mon, 0));
        checkDateOpt "n = 6" (NONE, D.nthWeekdayOfMonth (2024, 9, D.Mon, 6));
        checkDateOpt "n huge" (NONE, D.nthWeekdayOfMonth (2024, 9, D.Mon, 2000000000));
        checkDateOpt "month 13" (NONE, D.nthWeekdayOfMonth (2024, 13, D.Mon, 1));
        checkDateOpt "year out of range" (NONE, D.nthWeekdayOfMonth (1000000, 1, D.Mon, 1));
        (* UK late-summer bank holiday: last Monday of August *)
        checkDate "last Mon of Aug 2024" (d (2024, 8, 26), D.lastWeekdayOfMonth (2024, 8, D.Mon));
        checkDate "last Sat of Aug 2024 is the 31st" (d (2024, 8, 31), D.lastWeekdayOfMonth (2024, 8, D.Sat));
        checkDate "last Sun of Mar 2025 (EU clocks change)" (d (2025, 3, 30), D.lastWeekdayOfMonth (2025, 3, D.Sun));
        checkDate "last Thu of Feb 2024" (d (2024, 2, 29), D.lastWeekdayOfMonth (2024, 2, D.Thu));
        checkDate "last Fri of Feb 2024" (d (2024, 2, 23), D.lastWeekdayOfMonth (2024, 2, D.Fri));
        checkInvalid "lastWeekdayOfMonth month 0" (fn () => D.lastWeekdayOfMonth (2024, 0, D.Mon));
        checkInvalid "lastWeekdayOfMonth year out of range" (fn () => D.lastWeekdayOfMonth (~1000000, 1, D.Mon));

        prop "prop: startOfWeek lands on the weekday, 0-6 days back"
             (Check.forAll2 (dateGen, iso) (weekdayGen, weekdayName)
                (fn (a, w) =>
                    let val s = D.startOfWeek w a
                        val back = D.diffDays (a, s)
                    in D.weekday s = w andalso back >= 0 andalso back <= 6 end));
        prop "prop: next/previousWeekday land on the weekday, 1-7 days away"
             (Check.forAll2 (dateGen, iso) (weekdayGen, weekdayName)
                (fn (a, w) =>
                    let val n = D.diffDays (D.nextWeekday w a, a)
                        val p = D.diffDays (a, D.previousWeekday w a)
                    in D.weekday (D.nextWeekday w a) = w andalso n >= 1 andalso n <= 7
                       andalso D.weekday (D.previousWeekday w a) = w
                       andalso p >= 1 andalso p <= 7
                       andalso D.previousWeekday w (D.nextWeekday w a)
                               = D.startOfWeek w a
                    end));
        prop "prop: nth weekdays are a week apart and end at lastWeekdayOfMonth"
             (Check.forAll2 (dateGen, iso) (weekdayGen, weekdayName)
                (fn ({year, month, ...}, w) =>
                    let
                      fun nth n = D.nthWeekdayOfMonth (year, month, w, n)
                      val found = List.mapPartial nth [1, 2, 3, 4, 5]
                      val days = List.map #day found
                      fun weekly (x :: (rest as y :: _)) = y - x = 7 andalso weekly rest
                        | weekly _ = true
                    in
                      List.length found >= 4 andalso hd days <= 7 andalso weekly days
                      andalso List.all (fn x => D.weekday x = w) found
                      andalso List.last found = D.lastWeekdayOfMonth (year, month, w)
                    end))
      end

  (* ====================================================================== *)
  (* Sub-second instants and duration units                                 *)
  (* ====================================================================== *)

  fun subSecondTests () =
      let
        val () = section "DateTime: milli/nano instants and duration units"
        val x = dt (2024, 2, 29, 10, 30, 0, 123456789)
      in
        checkLarge "toEpochNano" (1709202600123456789, D.toEpochNano x);
        checkLarge "toEpochMilli floors" (1709202600123, D.toEpochMilli x);
        checkLarge "toEpochNano epoch" (0, D.toEpochNano (dt (1970, 1, 1, 0, 0, 0, 0)));
        checkLarge "toEpochNano one ns before the epoch"
                   (~1, D.toEpochNano (dt (1969, 12, 31, 23, 59, 59, 999999999)));
        checkLarge "toEpochMilli floors before the epoch"
                   (~1, D.toEpochMilli (dt (1969, 12, 31, 23, 59, 59, 999999999)));
        checkLarge "toEpochMilli exactly -1 ms"
                   (~1, D.toEpochMilli (dt (1969, 12, 31, 23, 59, 59, 999000000)));
        checkLarge "toEpochMilli just under -1 ms"
                   (~2, D.toEpochMilli (dt (1969, 12, 31, 23, 59, 59, 998999999)));
        checkDT "fromEpochNano" (x, D.fromEpochNano 1709202600123456789);
        checkDT "fromEpochMilli" (dt (2024, 2, 29, 10, 30, 0, 123000000), D.fromEpochMilli 1709202600123);
        checkDT "fromEpochNano ~1" (dt (1969, 12, 31, 23, 59, 59, 999999999), D.fromEpochNano ~1);
        checkDT "fromEpochMilli ~1" (dt (1969, 12, 31, 23, 59, 59, 999000000), D.fromEpochMilli ~1);
        checkDT "fromEpochMilli 2^31 * 1000" (dt (2038, 1, 19, 3, 14, 8, 0), D.fromEpochMilli 2147483648000);
        checkInvalid "fromEpochMilli out of range" (fn () => D.fromEpochMilli 100000000000000000);
        checkInvalid "fromEpochNano out of range" (fn () => D.fromEpochNano ~100000000000000000000000);
        checkInvalid "toEpochNano invalid" (fn () => D.toEpochNano (dt (2023, 2, 29, 0, 0, 0, 0)));
        checkInvalid "toEpochMilli invalid" (fn () => D.toEpochMilli (dt (2023, 2, 28, 0, 0, 0, ~1)));
        prop "prop: fromEpochNano inverts toEpochNano"
             (Check.forAll datetimeGen dtStr (fn a => D.fromEpochNano (D.toEpochNano a) = a));
        prop "prop: toEpochMilli = toEpochNano div 1e6, toEpochSecond = div 1e9"
             (Check.forAll datetimeGen dtStr
                (fn a => D.toEpochMilli a = D.toEpochNano a div 1000000
                         andalso D.toEpochSecond a = D.toEpochNano a div 1000000000
                         andalso D.toEpochMilli (D.fromEpochMilli (D.toEpochMilli a))
                                 = D.toEpochMilli a));

        checkDur "zeroDuration" (dur (0, 0), D.zeroDuration);
        checkDur "durationFromMillis 1500" (dur (1, 500000000), D.durationFromMillis 1500);
        checkDur "durationFromMillis ~1" (dur (~1, 999000000), D.durationFromMillis ~1);
        checkDur "durationFromMicros 1" (dur (0, 1000), D.durationFromMicros 1);
        checkDur "durationFromMicros ~2500000" (dur (~3, 500000000), D.durationFromMicros ~2500000);
        checkDur "durationFromNanos 1" (dur (0, 1), D.durationFromNanos 1);
        checkDur "durationFromNanos ~1" (dur (~1, 999999999), D.durationFromNanos ~1);
        checkDur "durationFromNanos 86400e9" (dur (86400, 0), D.durationFromNanos 86400000000000);
        checkDur "durationOf 1d2h3m4s5ns" (dur (93784, 5),
                 D.durationOf {days = 1, hours = 2, minutes = 3, seconds = 4, nanos = 5});
        checkDur "durationOf mixed signs" (dur (82800, 0),
                 D.durationOf {days = 1, hours = ~1, minutes = 0, seconds = 0, nanos = 0});
        checkDur "durationOf negative nanos" (dur (~1, 999999999),
                 D.durationOf {days = 0, hours = 0, minutes = 0, seconds = 0, nanos = ~1});
        checkDur "durationOf large fields" (dur (172800000000000 + 7200000000000, 0),
                 D.durationOf {days = 2000000000, hours = 2000000000, minutes = 0, seconds = 0, nanos = 0});
        checkDur "durationOf nanos over a second" (dur (2, 147483647),
                 D.durationOf {days = 0, hours = 0, minutes = 0, seconds = 0, nanos = 2147483647});
        checkLarge "durationToNanos 1.5s" (1500000000, D.durationToNanos (dur (1, 500000000)));
        checkLarge "durationToNanos -0.5s" (~500000000, D.durationToNanos (dur (~1, 500000000)));
        checkLarge "durationToMillis 1.5s" (1500, D.durationToMillis (dur (1, 500000000)));
        checkLarge "durationToMillis floors 1.9999s" (1999, D.durationToMillis (dur (1, 999900000)));
        checkLarge "durationToMillis floors -0.0005s" (~1, D.durationToMillis (dur (~1, 999500000)));
        check "isNegativeDuration -1ns" (D.isNegativeDuration (dur (~1, 999999999)));
        check "isNegativeDuration 0" (not (D.isNegativeDuration D.zeroDuration));
        check "isNegativeDuration 1ns" (not (D.isNegativeDuration (dur (0, 1))));
        checkDur "absDuration -0.5s" (dur (0, 500000000), D.absDuration (dur (~1, 500000000)));
        checkDur "absDuration 0.5s" (dur (0, 500000000), D.absDuration (dur (0, 500000000)));
        checkDur "absDuration 0" (dur (0, 0), D.absDuration D.zeroDuration);
        (* Review N1: records that are not normalized are read by value. *)
        check "isNegativeDuration (~1 s, 2e9 ns) = +1 s"
              (not (D.isNegativeDuration {seconds = ~1, nanos = 2000000000}));
        check "isNegativeDuration (0 s, -1e9 ns) = -1 s"
              (D.isNegativeDuration {seconds = 0, nanos = ~1000000000});
        check "isNegativeDuration (1 s, -1 ns)"
              (not (D.isNegativeDuration {seconds = 1, nanos = ~1}));
        check "isNegativeDuration (0 s, -1 ns)"
              (D.isNegativeDuration {seconds = 0, nanos = ~1});
        check "isNegativeDuration (1 s, -1e9 ns) = 0"
              (not (D.isNegativeDuration {seconds = 1, nanos = ~1000000000}));
        checkDur "absDuration (~1 s, 2e9 ns) = 1 s"
                 (dur (1, 0), D.absDuration {seconds = ~1, nanos = 2000000000});
        checkDur "absDuration (0 s, -1e9 ns) = 1 s"
                 (dur (1, 0), D.absDuration {seconds = 0, nanos = ~1000000000});
        checkDur "absDuration (0 s, -1 ns) = 1 ns"
                 (dur (0, 1), D.absDuration {seconds = 0, nanos = ~1});
        checkDur "absDuration (2 s, 1.5e9 ns) = 3.5 s"
                 (dur (3, 500000000), D.absDuration {seconds = 2, nanos = 1500000000});
        prop "prop: isNegativeDuration / absDuration on non-normalized records"
             (Check.forAll2 (Check.choose (~1000, 1000), Int.toString)
                            (Check.choose (~2000, 2000), Int.toString)
                (fn (s, k) =>
                    let
                      val n = k * 1000003      (* about -2e9 .. 2e9 *)
                      val r = {seconds = LargeInt.fromInt s, nanos = n}
                      val total = LargeInt.fromInt s * 1000000000 + LargeInt.fromInt n
                      val a = D.absDuration r
                    in
                      D.isNegativeDuration r = (total < 0)
                      andalso D.isValidDuration a
                      andalso D.durationToNanos a = LargeInt.abs total
                    end));
        checkDur "divDuration 1s / 3" (dur (0, 333333333), D.divDuration (dur (1, 0), 3));
        checkDur "divDuration -1s / 3 floors" (dur (~1, 666666666), D.divDuration (dur (~1, 0), 3));
        checkDur "divDuration 1s / -3 floors" (dur (~1, 666666666), D.divDuration (dur (1, 0), ~3));
        checkDur "divDuration 90min / 4" (dur (1350, 0), D.divDuration (dur (5400, 0), 4));
        checkDur "divDuration by 1" (dur (~7, 5), D.divDuration (dur (~7, 5), 1));
        check "divDuration by 0 raises Div"
              ((ignore (D.divDuration (dur (1, 0), 0)); false) handle Div => true | _ => false);
        prop "prop: durationFromNanos inverts durationToNanos"
             (Check.forAll durGen durStr
                (fn a => D.durationFromNanos (D.durationToNanos a) = a
                         andalso D.durationFromMillis (D.durationToMillis a)
                                 = dur (#seconds a, #nanos a - #nanos a mod 1000000)));
        prop "prop: divDuration undoes scaleDuration"
             (Check.forAll2 (durGen, durStr) (Check.choose (1, 1000), Int.toString)
                (fn (a, k) =>
                    D.divDuration (D.scaleDuration (a, k), k) = a
                    andalso D.divDuration (D.scaleDuration (a, ~k), ~k) = a));
        prop "prop: absDuration is non-negative and keeps magnitude"
             (Check.forAll durGen durStr
                (fn a => not (D.isNegativeDuration (D.absDuration a))
                         andalso D.durationToNanos (D.absDuration a)
                                 = LargeInt.abs (D.durationToNanos a)))
      end

  (* ====================================================================== *)
  (* Time of day                                                            *)
  (* ====================================================================== *)

  fun timeOfDayTests () =
      let
        val () = section "DateTime: time of day"
        fun addStr (t, x) =
            let val (t', carry) = D.addToTime (t, x)
            in D.formatTimeISO t' ^ " " ^ Int.toString carry end
      in
        checkString "noon" ("12:00:00", D.formatTimeISO D.noon);
        checkInt "secondOfDay noon" (43200, D.secondOfDay D.noon);
        checkString "timeFromSecondOfDay 0" ("00:00:00", D.formatTimeISO (D.timeFromSecondOfDay 0));
        checkString "timeFromSecondOfDay 45296" ("12:34:56", D.formatTimeISO (D.timeFromSecondOfDay 45296));
        checkString "timeFromSecondOfDay 86399" ("23:59:59", D.formatTimeISO (D.timeFromSecondOfDay 86399));
        checkInvalid "timeFromSecondOfDay 86400" (fn () => D.timeFromSecondOfDay 86400);
        checkInvalid "timeFromSecondOfDay ~1" (fn () => D.timeFromSecondOfDay ~1);

        checkString "formatTimeISO midnight" ("00:00:00", D.formatTimeISO D.midnight);
        checkString "formatTimeISO trims zeros" ("01:02:03.5", D.formatTimeISO (tm (1, 2, 3, 500000000)));
        checkString "formatTimeISO nine digits" ("01:02:03.000000001", D.formatTimeISO (tm (1, 2, 3, 1)));
        checkString "formatTimeISO millis" ("23:59:59.999", D.formatTimeISO (tm (23, 59, 59, 999000000)));
        checkInvalid "formatTimeISO hour 24" (fn () => D.formatTimeISO (tm (24, 0, 0, 0)));
        checkInvalid "formatTimeISO negative nano" (fn () => D.formatTimeISO (tm (0, 0, 0, ~1)));

        checkString "parseTimeISO plain" ("12:34:56", timeOpt (D.parseTimeISO "12:34:56"));
        checkString "parseTimeISO .5" ("12:34:56.5", timeOpt (D.parseTimeISO "12:34:56.5"));
        checkString "parseTimeISO .500 keeps value" ("12:34:56.5", timeOpt (D.parseTimeISO "12:34:56.500"));
        checkString "parseTimeISO nine digits" ("00:00:00.123456789", timeOpt (D.parseTimeISO "00:00:00.123456789"));
        checkString "parseTimeISO leading fraction zeros" ("00:00:00.000000001", timeOpt (D.parseTimeISO "00:00:00.000000001"));
        checkString "parseTimeISO last instant" ("23:59:59.999999999", timeOpt (D.parseTimeISO "23:59:59.999999999"));
        check "parseTimeISO value" (D.parseTimeISO "07:08:09.25" = SOME (tm (7, 8, 9, 250000000)));
        List.app (fn s => checkString ("parseTimeISO rejects \"" ^ s ^ "\"") ("NONE", timeOpt (D.parseTimeISO s)))
                 [ "", "12:34", "12:34:5", "1:34:56", "24:00:00", "12:60:00", "12:34:60"
                 , "12:34:56.", "12:34:56.1234567890", "12:34:56Z", "12:34:56+01:00"
                 , " 12:34:56", "12:34:56 ", "12-34-56", "12:34:56,5", "12:34:56.5x"
                 , "123456", "T12:34:56", "12:34:56.-1", "ab:cd:ef" ];

        checkString "addToTime within the day" ("13:30:00 0", addStr (D.noon, D.durationFromSeconds 5400));
        checkString "addToTime wraps forward" ("01:00:00 1", addStr (tm (23, 0, 0, 0), D.durationFromSeconds 7200));
        checkString "addToTime wraps backward" ("23:00:00 -1",
                    String.translate (fn #"~" => "-" | c => str c) (addStr (tm (1, 0, 0, 0), D.durationFromSeconds ~7200)));
        checkString "addToTime exactly one day" ("12:00:00 1", addStr (D.noon, D.durationFromSeconds 86400));
        checkString "addToTime three and a half days" ("00:00:00 4", addStr (D.noon, D.durationFromSeconds 302400));
        checkString "addToTime nanosecond carry" ("00:00:00 1", addStr (tm (23, 59, 59, 999999999), dur (0, 1)));
        checkString "addToTime one ns before midnight" ("23:59:59.999999999 -1",
                    String.translate (fn #"~" => "-" | c => str c) (addStr (D.midnight, dur (~1, 999999999))));
        checkString "addToTime zero" ("12:00:00 0", addStr (D.noon, D.zeroDuration));
        checkInvalid "addToTime invalid time" (fn () => D.addToTime (tm (25, 0, 0, 0), D.zeroDuration));
        checkInvalid "addToTime carry too large"
                     (fn () => D.addToTime (D.noon, D.durationFromSeconds 1000000000000000));
        checkDur "diffTime noon - midnight" (dur (43200, 0), D.diffTime (D.noon, D.midnight));
        checkDur "diffTime midnight - noon" (dur (~43200, 0), D.diffTime (D.midnight, D.noon));
        checkDur "diffTime sub-second" (dur (~1, 999999999), D.diffTime (tm (1, 0, 0, 0), tm (1, 0, 0, 1)));
        checkDur "diffTime same" (dur (0, 0), D.diffTime (D.noon, D.noon));
        checkInvalid "diffTime invalid" (fn () => D.diffTime (tm (0, 0, 60, 0), D.noon));
        checkString "truncateToSeconds" ("12:34:56", D.formatTimeISO (D.truncateToSeconds (tm (12, 34, 56, 999999999))));
        checkString "truncateToMinutes" ("12:34:00", D.formatTimeISO (D.truncateToMinutes (tm (12, 34, 56, 999999999))));
        checkInvalid "truncateToSeconds invalid" (fn () => D.truncateToSeconds (tm (12, 34, 60, 0)));
        checkInvalid "truncateToMinutes invalid" (fn () => D.truncateToMinutes (tm (12, 60, 0, 0)));

        prop "prop: parseTimeISO inverts formatTimeISO"
             (Check.forAll timeGen D.formatTimeISO
                (fn t => D.parseTimeISO (D.formatTimeISO t) = SOME t));
        prop "prop: timeFromSecondOfDay inverts secondOfDay"
             (Check.forAll timeGen D.formatTimeISO
                (fn t => D.timeFromSecondOfDay (D.secondOfDay t) = D.truncateToSeconds t
                         andalso D.timeFromNanoOfDay (D.nanoOfDay t) = t));
        prop "prop: addToTime agrees with addDuration on a datetime"
             (Check.forAll3 (dateGen, iso) (timeGen, D.formatTimeISO) (durGen, durStr)
                (fn (date, t, x) =>
                    let val (t', carry) = D.addToTime (t, x)
                    in D.addDuration ({date = date, time = t}, x)
                       = {date = D.addDays date carry, time = t'}
                    end));
        prop "prop: addToTime (b, diffTime (a, b)) = (a, 0)"
             (Check.forAll2 (timeGen, D.formatTimeISO) (timeGen, D.formatTimeISO)
                (fn (a, b) => D.addToTime (b, D.diffTime (a, b)) = (a, 0)))
      end

  (* ====================================================================== *)
  (* Retained offsets                                                       *)
  (* ====================================================================== *)

  fun zonedParseStr s =
      case D.parseZonedISO s of
          NONE => "NONE"
        | SOME {wall, offset} =>
            D.formatISO (#date wall) ^ " " ^ D.formatTimeISO (#time wall) ^ " "
            ^ (case offset of NONE => "none" | SOME off => Int.toString off)

  fun offsetTests () =
      let
        val () = section "DateTime: retained UTC offsets"
        val utc = dt (2024, 3, 15, 8, 30, 0, 500000000)
        val ist = zn (dt (2024, 3, 15, 14, 0, 0, 500000000), 19800)
      in
        checkString "parseOffsetISO Z" ("0", intOpt (D.parseOffsetISO "Z"));
        checkString "parseOffsetISO z" ("0", intOpt (D.parseOffsetISO "z"));
        checkString "parseOffsetISO +00:00" ("0", intOpt (D.parseOffsetISO "+00:00"));
        checkString "parseOffsetISO -00:00" ("0", intOpt (D.parseOffsetISO "-00:00"));
        checkString "parseOffsetISO +05:30" ("19800", intOpt (D.parseOffsetISO "+05:30"));
        checkString "parseOffsetISO -08:00" ("~28800", intOpt (D.parseOffsetISO "-08:00"));
        checkString "parseOffsetISO +14:00" ("50400", intOpt (D.parseOffsetISO "+14:00"));
        checkString "parseOffsetISO +23:59" ("86340", intOpt (D.parseOffsetISO "+23:59"));
        checkString "parseOffsetISO with seconds" ("~17762", intOpt (D.parseOffsetISO "-04:56:02"));
        List.app (fn s => checkString ("parseOffsetISO rejects \"" ^ s ^ "\"") ("NONE", intOpt (D.parseOffsetISO s)))
                 [ "", "+", "+05", "+0530", "05:30", "+5:30", "+24:00", "+05:60", "+05:30:60"
                 , "+05:30:", "+05:30:1", "ZZ", "+05:30Z", " +05:30", "+05:30 ", "UTC", "+0a:00" ];
        checkString "formatOffsetISO 0" ("Z", D.formatOffsetISO 0);
        checkString "formatOffsetISO 19800" ("+05:30", D.formatOffsetISO 19800);
        checkString "formatOffsetISO ~28800" ("-08:00", D.formatOffsetISO ~28800);
        checkString "formatOffsetISO ~60" ("-00:01", D.formatOffsetISO ~60);
        checkString "formatOffsetISO 86340" ("+23:59", D.formatOffsetISO 86340);
        checkString "formatOffsetISO with seconds" ("-04:56:02", D.formatOffsetISO ~17762);
        checkString "formatOffsetISO 1" ("+00:00:01", D.formatOffsetISO 1);
        checkInvalid "formatOffsetISO 86400" (fn () => D.formatOffsetISO 86400);
        checkInvalid "formatOffsetISO ~86400" (fn () => D.formatOffsetISO ~86400);
        prop "prop: parseOffsetISO inverts formatOffsetISO"
             (Check.forAll (Check.choose (~86399, 86399)) Int.toString
                (fn off => D.parseOffsetISO (D.formatOffsetISO off) = SOME off));

        check "isValidZoned" (D.isValidZoned ist);
        check "isValidZoned rejects offset 86400" (not (D.isValidZoned (zn (utc, 86400))));
        check "isValidZoned rejects a bad wall time"
              (not (D.isValidZoned (zn (dt (2024, 2, 30, 0, 0, 0, 0), 0))));
        checkDT "toUtc +05:30" (utc, D.toUtc ist);
        checkDT "toUtc -08:00 crosses midnight"
                (dt (2000, 1, 1, 0, 0, 0, 0), D.toUtc (zn (dt (1999, 12, 31, 16, 0, 0, 0), ~28800)));
        checkDT "toUtc offset 0" (utc, D.toUtc (zn (utc, 0)));
        checkInvalid "toUtc bad offset" (fn () => D.toUtc (zn (utc, 90000)));
        checkInvalid "toUtc bad wall time" (fn () => D.toUtc (zn (dt (2024, 2, 30, 0, 0, 0, 0), 0)));
        checkInvalid "toUtc past maxYear"
                     (fn () => D.toUtc (zn (dt (999999, 12, 31, 23, 59, 59, 0), ~60)));
        checkString "atOffset +05:30" ("2024-03-15T14:00:00.5+05:30", zonedStr (D.atOffset 19800 utc));
        checkString "atOffset 0" ("2024-03-15T08:30:00.5Z", zonedStr (D.atOffset 0 utc));
        checkString "atOffset -10:00 crosses midnight" ("2024-03-14T22:30:00.5-10:00", zonedStr (D.atOffset ~36000 utc));
        checkInvalid "atOffset bad offset" (fn () => D.atOffset ~86400 utc);
        (* a toy zone rule: +01:00 before 2024-03-31T01:00Z, +02:00 from then on *)
        let
          val switch = dt (2024, 3, 31, 1, 0, 0, 0)
          fun rule x = if D.compareDateTime (x, switch) = LESS then 3600 else 7200
        in
          checkString "atZone before the switch" ("2024-03-31T01:59:59+01:00",
                      zonedStr (D.atZone rule (dt (2024, 3, 31, 0, 59, 59, 0))));
          checkString "atZone at the switch" ("2024-03-31T03:00:00+02:00",
                      zonedStr (D.atZone rule switch));
          checkInvalid "atZone rule returning a bad offset"
                       (fn () => D.atZone (fn _ => 86400) switch)
        end;

        checkString "formatZonedISO" ("2024-03-15T14:00:00.5+05:30", zonedStr ist);
        checkString "formatZonedISO Z" ("1970-01-01T00:00:00Z", zonedStr (zn (dt (1970, 1, 1, 0, 0, 0, 0), 0)));
        checkString "formatZonedISO negative year" ("-0044-03-15T12:00:00+00:50",
                    zonedStr (zn (dt (~44, 3, 15, 12, 0, 0, 0), 3000)));
        checkInvalid "formatZonedISO bad offset" (fn () => D.formatZonedISO (zn (utc, 86400)));
        checkInvalid "formatZonedISO bad date" (fn () => D.formatZonedISO (zn (dt (2023, 2, 29, 0, 0, 0, 0), 0)));

        checkString "parseZonedISO keeps the wall time" ("2024-03-15 10:30:00.5 7200",
                    zonedParseStr "2024-03-15T10:30:00.5+02:00");
        checkString "parseZonedISO Z" ("2024-03-15 10:30:00 0", zonedParseStr "2024-03-15T10:30:00Z");
        checkString "parseZonedISO z" ("2024-03-15 10:30:00 0", zonedParseStr "2024-03-15T10:30:00z");
        checkString "parseZonedISO no offset" ("2024-03-15 10:30:00 none", zonedParseStr "2024-03-15T10:30:00");
        checkString "parseZonedISO no offset, fraction" ("2024-03-15 10:30:00.25 none",
                    zonedParseStr "2024-03-15T10:30:00.250");
        checkString "parseZonedISO negative offset" ("1999-12-31 16:00:00 ~28800",
                    zonedParseStr "1999-12-31T16:00:00-08:00");
        checkString "parseZonedISO -00:00" ("2024-03-15 10:30:00 0", zonedParseStr "2024-03-15T10:30:00-00:00");
        checkString "parseZonedISO offset with seconds" ("1883-11-18 12:00:00 ~17762",
                    zonedParseStr "1883-11-18T12:00:00-04:56:02");
        checkString "parseZonedISO keeps a wall time whose UTC is out of range"
                    ("999999-12-31 23:59:59 ~60", zonedParseStr "999999-12-31T23:59:59-00:01");
        checkString "parseZonedISO negative year" ("-0044-03-15 12:00:00 none", zonedParseStr "-0044-03-15T12:00:00");
        checkString "parseZonedISO rejects Feb 30" ("NONE", zonedParseStr "2024-02-30T10:30:00Z");
        checkString "parseZonedISO rejects 24:00" ("NONE", zonedParseStr "2024-02-28T24:00:00Z");

        prop "prop: toUtc inverts atOffset"
             (Check.forAll2 (datetimeGen, dtStr) (Check.choose (~86399, 86399), Int.toString)
                (fn (x, off) =>
                    D.toUtc (D.atOffset off x) = x andalso #offset (D.atOffset off x) = off
                    andalso D.isValidZoned (D.atOffset off x)));
        prop "prop: parseZonedISO inverts formatZonedISO"
             (Check.forAll2 (datetimeGen, dtStr) (Check.choose (~86399, 86399), Int.toString)
                (fn (x, off) =>
                    D.parseZonedISO (D.formatZonedISO (zn (x, off)))
                    = SOME {wall = x, offset = SOME off}));
        prop "prop: parseZonedISO then toUtc agrees with parseDateTimeISO"
             (Check.forAll2 (datetimeGen, dtStr) (offsetGen, Int.toString)
                (fn (x, off) =>
                    let val s = D.formatZonedISO (D.atOffset off x)
                    in case (D.parseZonedISO s, D.parseDateTimeISO s) of
                           (SOME {wall, offset = SOME o'}, SOME u) =>
                             u = x andalso D.toUtc {wall = wall, offset = o'} = u
                         | _ => false
                    end));
        prop "prop: without an offset both parsers read the same fields"
             (Check.forAll datetimeGen dtStr
                (fn x =>
                    let val s = D.formatISO (#date x) ^ "T" ^ D.formatTimeISO (#time x)
                    in D.parseZonedISO s = SOME {wall = x, offset = NONE}
                       andalso D.parseDateTimeISO s = SOME x
                    end))
      end

  (* ====================================================================== *)
  (* RFC 3339                                                               *)
  (* ====================================================================== *)

  fun rfcStr opts s =
      case D.parseRfc3339 opts s of
          NONE => "NONE"
        | SOME z => D.formatRfc3339 {digits = 9} z

  fun rfc3339Tests () =
      let
        val () = section "DateTime: RFC 3339"
        val strict = {leapSecond = false}
        val leapy = {leapSecond = true}
        fun utcOf opts s =
            case D.parseRfc3339 opts s of
                NONE => "NONE"
              | SOME z => D.formatDateTimeISO (D.toUtc z)
      in
        (* the five examples of RFC 3339 section 5.8 *)
        checkString "5.8 ex 1" ("1985-04-12T23:20:50.520000000Z", rfcStr strict "1985-04-12T23:20:50.52Z");
        checkLarge "5.8 ex 1 instant" (482196050520,
                   D.toEpochMilli (D.toUtc (valOf (D.parseRfc3339 strict "1985-04-12T23:20:50.52Z"))));
        checkString "5.8 ex 2" ("1996-12-19T16:39:57.000000000-08:00", rfcStr strict "1996-12-19T16:39:57-08:00");
        checkString "5.8 ex 2 is 1996-12-20T00:39:57Z" ("1996-12-20T00:39:57Z", utcOf strict "1996-12-19T16:39:57-08:00");
        checkString "5.8 ex 3 (leap second) refused by default" ("NONE", rfcStr strict "1990-12-31T23:59:60Z");
        checkString "5.8 ex 3 (leap second) when allowed" ("1990-12-31T23:59:59.999999999Z", rfcStr leapy "1990-12-31T23:59:60Z");
        checkString "5.8 ex 4 (leap second, Pacific)" ("1990-12-31T15:59:59.999999999-08:00",
                    rfcStr leapy "1990-12-31T15:59:60-08:00");
        checkString "5.8 ex 4 refused by default" ("NONE", rfcStr strict "1990-12-31T15:59:60-08:00");
        checkString "5.8 ex 5 (Netherlands time)" ("1937-01-01T12:00:27.870000000+00:20", rfcStr strict "1937-01-01T12:00:27.87+00:20");
        checkString "5.8 ex 5 is 11:40:27.87 UTC" ("1937-01-01T11:40:27.87Z", utcOf strict "1937-01-01T12:00:27.87+00:20");

        checkString "lowercase t and z" ("2024-03-15T10:30:00.000000000Z", rfcStr strict "2024-03-15t10:30:00z");
        checkString "-00:00 reads as offset 0" ("2024-03-15T10:30:00.000000000Z", rfcStr strict "2024-03-15T10:30:00-00:00");
        checkString "+00:00" ("2024-03-15T10:30:00.000000000Z", rfcStr strict "2024-03-15T10:30:00+00:00");
        checkString "fraction digits past the ninth are dropped"
                    ("2024-03-15T10:30:00.123456789Z", rfcStr strict "2024-03-15T10:30:00.1234567899999Z");
        checkString "a long all-zero fraction" ("2024-03-15T10:30:00.000000000Z",
                    rfcStr strict "2024-03-15T10:30:00.00000000000000000000Z");
        checkString "year 0000" ("0000-01-01T00:00:00.000000000Z", rfcStr strict "0000-01-01T00:00:00Z");
        checkString "year 9999" ("9999-12-31T23:59:59.000000000+23:59", rfcStr strict "9999-12-31T23:59:59+23:59");
        checkString "leap second with a fraction" ("2016-12-31T23:59:59.999999999Z", rfcStr leapy "2016-12-31T23:59:60.5Z");
        checkString "leap second east of Greenwich" ("2017-01-01T09:29:59.999999999+09:30",
                    rfcStr leapy "2017-01-01T09:29:60+09:30");
        checkString "second 60 away from 23:59 UTC" ("NONE", rfcStr leapy "2016-12-31T12:00:60Z");
        checkString "second 60 at 23:59 local but not UTC" ("NONE", rfcStr leapy "2016-12-31T23:59:60+01:00");
        checkString "second 61" ("NONE", rfcStr leapy "2016-12-31T23:59:61Z");
        List.app (fn s => checkString ("parseRfc3339 rejects \"" ^ s ^ "\"") ("NONE", rfcStr leapy s))
                 [ "", "2024-03-15", "2024-03-15T10:30:00", "2024-03-15 10:30:00Z"
                 , "2024-03-15T10:30Z", "2024-03-15T10:30:00.Z", "2024-03-15T10:30:00+0100"
                 , "2024-03-15T10:30:00+01", "2024-03-15T10:30:00+01:00:00"
                 , "2024-03-15T10:30:00+24:00", "2024-03-15T10:30:00+01:60"
                 , "12024-03-15T10:30:00Z", "024-03-15T10:30:00Z", "-2024-03-15T10:30:00Z"
                 , "2024-3-15T10:30:00Z", "2024-02-30T10:30:00Z", "2023-02-29T10:30:00Z"
                 , "2024-13-01T10:30:00Z", "2024-03-15T24:00:00Z", "2024-03-15T10:60:00Z"
                 , "2024-03-15T10:30:00Z ", " 2024-03-15T10:30:00Z", "2024-03-15T10:30:00ZZ"
                 , "2024-03-15T10:30:00,5Z", "2024/03/15T10:30:00Z", "2024-03-15T10-30-00Z" ];

        checkString "formatRfc3339 digits 0" ("2024-03-15T14:00:00+05:30",
                    D.formatRfc3339 {digits = 0} (zn (dt (2024, 3, 15, 14, 0, 0, 999999999), 19800)));
        checkString "formatRfc3339 digits 3 drops the rest" ("2024-03-15T14:00:00.999+05:30",
                    D.formatRfc3339 {digits = 3} (zn (dt (2024, 3, 15, 14, 0, 0, 999999999), 19800)));
        checkString "formatRfc3339 digits 6 pads" ("2024-03-15T14:00:00.500000Z",
                    D.formatRfc3339 {digits = 6} (zn (dt (2024, 3, 15, 14, 0, 0, 500000000), 0)));
        checkString "formatRfc3339 digits 9" ("2024-03-15T14:00:00.000000001-03:00",
                    D.formatRfc3339 {digits = 9} (zn (dt (2024, 3, 15, 14, 0, 0, 1), ~10800)));
        checkString "formatRfc3339 digits 1" ("2024-03-15T14:00:00.0Z",
                    D.formatRfc3339 {digits = 1} (zn (dt (2024, 3, 15, 14, 0, 0, 99999999), 0)));
        checkString "formatRfc3339 pads the year" ("0033-04-03T15:00:00Z",
                    D.formatRfc3339 {digits = 0} (zn (dt (33, 4, 3, 15, 0, 0, 0), 0)));
        checkInvalid "formatRfc3339 digits 10" (fn () => D.formatRfc3339 {digits = 10} (zn (dt (2024, 1, 1, 0, 0, 0, 0), 0)));
        checkInvalid "formatRfc3339 digits ~1" (fn () => D.formatRfc3339 {digits = ~1} (zn (dt (2024, 1, 1, 0, 0, 0, 0), 0)));
        checkInvalid "formatRfc3339 year 10000" (fn () => D.formatRfc3339 {digits = 0} (zn (dt (10000, 1, 1, 0, 0, 0, 0), 0)));
        checkInvalid "formatRfc3339 negative year" (fn () => D.formatRfc3339 {digits = 0} (zn (dt (~1, 1, 1, 0, 0, 0, 0), 0)));
        checkInvalid "formatRfc3339 offset with seconds" (fn () => D.formatRfc3339 {digits = 0} (zn (dt (2024, 1, 1, 0, 0, 0, 0), 90)));
        checkInvalid "formatRfc3339 offset out of range" (fn () => D.formatRfc3339 {digits = 0} (zn (dt (2024, 1, 1, 0, 0, 0, 0), 86400)));
        (* Review S1: Invalid, not Overflow, on the most negative int. The
           value is read through a ref (see the build notes on Poly/ML). *)
        checkInvalid "formatRfc3339 offset Int.minInt"
                     (fn () => D.formatRfc3339 {digits = 0} (zn (dt (2024, 1, 1, 0, 0, 0, 0), !minIntRef)));
        checkInvalid "formatRfc3339 offset -2^31"
                     (fn () => D.formatRfc3339 {digits = 0} (zn (dt (2024, 1, 1, 0, 0, 0, 0), !minInt32Ref)));
        checkInvalid "formatRfc3339 offset Int.maxInt"
                     (fn () => D.formatRfc3339 {digits = 0} (zn (dt (2024, 1, 1, 0, 0, 0, 0), !maxIntRef)));
        checkInvalid "formatRfc3339 year Int.minInt"
                     (fn () => D.formatRfc3339 {digits = 0} (zn (dt (!minIntRef, 1, 1, 0, 0, 0, 0), 0)));
        checkInvalid "formatRfc3339 digits Int.minInt"
                     (fn () => D.formatRfc3339 {digits = !minIntRef} (zn (dt (2024, 1, 1, 0, 0, 0, 0), 0)));
        checkInvalid "formatRfc3339 invalid time" (fn () => D.formatRfc3339 {digits = 0} (zn (dt (2024, 1, 1, 24, 0, 0, 0), 0)));
        check "fixed-width timestamps sort as strings"
              (let
                 val a = zn (dt (2024, 3, 15, 14, 0, 0, 500000000), 0)
                 val b = zn (dt (2024, 3, 15, 14, 0, 0, 500000001), 0)
                 val c = zn (dt (2024, 3, 15, 14, 0, 1, 0), 0)
                 val f = D.formatRfc3339 {digits = 9}
               in
                 String.compare (f a, f b) = LESS andalso String.compare (f b, f c) = LESS
                 (* the trimmed ISO form does not: ".5Z" sorts after ".500000001Z" *)
                 andalso String.compare (D.formatZonedISO a, D.formatZonedISO b) = GREATER
               end);
        let
          (* 0000-01-01 .. 9999-12-31 *)
          val rfcDT = Check.map2 (fn n => fn time => {date = D.fromEpochDay n, time = time} : D.datetime)
                                 (Check.choose (~719528, 2932896)) timeGen
        in
          prop "prop: parseRfc3339 inverts formatRfc3339 at 9 digits"
               (Check.forAll2 (rfcDT, dtStr) (offsetGen, Int.toString)
                  (fn (x, off) =>
                      D.parseRfc3339 strict (D.formatRfc3339 {digits = 9} (zn (x, off)))
                      = SOME (zn (x, off))));
          prop "prop: fewer digits truncate the nanoseconds"
               (Check.forAll2 (rfcDT, dtStr) (Check.elements [0, 3, 6], Int.toString)
                  (fn (x, digits) =>
                      let
                        val unit = case digits of 0 => 1000000000 | 3 => 1000000 | _ => 1000
                        val {hour, minute, second, nano} = #time x
                        val cut = {date = #date x,
                                   time = tm (hour, minute, second, nano - nano mod unit)}
                      in
                        D.parseRfc3339 strict (D.formatRfc3339 {digits = digits} (zn (x, 0)))
                        = SOME (zn (cut, 0))
                      end));
          prop "prop: every RFC 3339 string also parses as ISO, to the same instant"
               (Check.forAll2 (rfcDT, dtStr) (offsetGen, Int.toString)
                  (fn (x, off) =>
                      let val s = D.formatRfc3339 {digits = 9} (zn (x, off))
                      in case (D.parseRfc3339 strict s, D.parseDateTimeISO s) of
                             (SOME z, SOME u) => D.toUtc z = u
                           | (SOME _, NONE) => false
                           | _ => false
                      end))
        end
      end

  (* ====================================================================== *)
  (* ISO week dates and ordinal dates                                       *)
  (* ====================================================================== *)

  fun weekStr ({weekYear, week, weekday} : {weekYear : int, week : int, weekday : int}) =
      Int.toString weekYear ^ "/" ^ Int.toString week ^ "/" ^ Int.toString weekday

  (* ISO 8601 by definition: a week belongs to the year that holds its
     Thursday, and weeks are numbered from the year's first Thursday. *)
  fun isoWeekByDefinition date =
      let
        val wd = D.isoWeekdayNumber date
        val thursday = D.addDays date (4 - wd)
      in
        { weekYear = #year thursday, week = (D.dayOfYear thursday - 1) div 7 + 1,
          weekday = wd }
      end

  fun isoWeekTests () =
      let
        val () = section "DateTime: ISO week dates"
        val vectors =
            [ ((2005, 1, 1), "2004-W53-6"), ((2005, 1, 2), "2004-W53-7")
            , ((2005, 12, 31), "2005-W52-6"), ((2007, 1, 1), "2007-W01-1")
            , ((2007, 12, 30), "2007-W52-7"), ((2007, 12, 31), "2008-W01-1")
            , ((2008, 1, 1), "2008-W01-2"), ((2008, 12, 28), "2008-W52-7")
            , ((2008, 12, 29), "2009-W01-1"), ((2008, 12, 31), "2009-W01-3")
            , ((2009, 12, 31), "2009-W53-4"), ((2010, 1, 1), "2009-W53-5")
            , ((2010, 1, 3), "2009-W53-7"), ((2010, 1, 4), "2010-W01-1")
            , ((2020, 12, 31), "2020-W53-4"), ((2021, 1, 3), "2020-W53-7")
            , ((2021, 1, 4), "2021-W01-1"), ((2026, 12, 31), "2026-W53-4")
            , ((2024, 9, 1), "2024-W35-7"), ((1, 1, 1), "0001-W01-1")
            , ((9999, 12, 31), "9999-W52-5") ]
        fun one (ymd, s) =
            (checkString ("formatWeekISO " ^ iso (d ymd)) (s, D.formatWeekISO (d ymd));
             checkDateOpt ("parseWeekISO " ^ s) (SOME (d ymd), D.parseWeekISO s))
        val long = [1992, 1998, 2004, 2009, 2015, 2020, 2026, 2032, 2037, 2043, 2048, 2054]
        (* sum over 1900-01-01 .. 2100-12-31 of
           (weekYear - year + 2) * 1000 + week * 10 + weekday; the expected
           value comes from CPython's date.isocalendar *)
        fun checksum (e, last, acc) =
            if e > last then acc
            else
              let val date = D.fromEpochDay e
                  val {weekYear, week, weekday} = D.isoWeek date
              in checksum (e + 1, last,
                           acc + (weekYear - #year date + 2) * 1000 + week * 10 + weekday)
              end
        fun agree (e, last) =
            e > last
            orelse (let val date = D.fromEpochDay e
                        val w = D.isoWeek date
                    in w = isoWeekByDefinition date andalso D.fromIsoWeek w = SOME date end
                    andalso agree (e + 1, last))
      in
        List.app one vectors;
        checkString "isoWeek fields" ("2004/53/6", weekStr (D.isoWeek (d (2005, 1, 1))));
        checkIntList "53-week years 1990..2059"
                     (long, List.filter (fn y => D.weeksInIsoYear y = 53)
                                        (List.tabulate (70, fn i => 1990 + i)));
        checkInt "weeksInIsoYear 2023" (52, D.weeksInIsoYear 2023);
        checkInt "weeksInIsoYear repeats every 400 years" (D.weeksInIsoYear 2020, D.weeksInIsoYear (2020 - 4000));
        checkInt "71 long years per 400-year cycle"
                 (71, List.length (List.filter (fn y => D.weeksInIsoYear y = 53)
                                               (List.tabulate (400, fn i => 2000 + i))));
        checkInt "weeksInIsoYear of a huge year does not overflow"
                 (D.weeksInIsoYear (2000000000 mod 400), D.weeksInIsoYear 2000000000);
        checkInt "weeksInIsoYear of a huge negative year"
                 (D.weeksInIsoYear 0, D.weeksInIsoYear ~2000000000);
        checkInt "isocalendar checksum 1900..2100"
                 (166645631, checksum (D.toEpochDay (d (1900, 1, 1)), D.toEpochDay (d (2100, 12, 31)), 0));
        check "isoWeek matches its definition, -0500 .. 2500"
              (agree (D.toEpochDay (d (~500, 1, 1)), D.toEpochDay (d (2500, 12, 31))));

        checkDateOpt "fromIsoWeek 2004-W53-6" (SOME (d (2005, 1, 1)),
                     D.fromIsoWeek {weekYear = 2004, week = 53, weekday = 6});
        checkDateOpt "fromIsoWeek week 53 of a 52-week year" (NONE,
                     D.fromIsoWeek {weekYear = 2023, week = 53, weekday = 1});
        checkDateOpt "fromIsoWeek week 0" (NONE, D.fromIsoWeek {weekYear = 2023, week = 0, weekday = 1});
        checkDateOpt "fromIsoWeek week 54" (NONE, D.fromIsoWeek {weekYear = 2020, week = 54, weekday = 1});
        checkDateOpt "fromIsoWeek weekday 0" (NONE, D.fromIsoWeek {weekYear = 2023, week = 1, weekday = 0});
        checkDateOpt "fromIsoWeek weekday 8" (NONE, D.fromIsoWeek {weekYear = 2023, week = 1, weekday = 8});
        checkDateOpt "fromIsoWeek huge week" (NONE, D.fromIsoWeek {weekYear = 2023, week = 2000000000, weekday = 1});
        checkDateOpt "fromIsoWeek year out of range" (NONE, D.fromIsoWeek {weekYear = 2000000, week = 1, weekday = 1});
        checkInvalid "isoWeek invalid" (fn () => D.isoWeek (d (2023, 2, 29)));
        checkInvalid "formatWeekISO invalid" (fn () => D.formatWeekISO (d (2023, 2, 29)));
        (* the ends of the supported range *)
        check "isoWeek round-trips at maxYear-12-31"
              (D.fromIsoWeek (D.isoWeek (d (999999, 12, 31))) = SOME (d (999999, 12, 31)));
        check "isoWeek round-trips at minYear-01-01"
              (D.fromIsoWeek (D.isoWeek (d (~999999, 1, 1))) = SOME (d (~999999, 1, 1)));
        check "parseWeekISO round-trips at maxYear-12-31"
              (D.parseWeekISO (D.formatWeekISO (d (999999, 12, 31))) = SOME (d (999999, 12, 31)));
        check "parseWeekISO round-trips at minYear-01-01"
              (D.parseWeekISO (D.formatWeekISO (d (~999999, 1, 1))) = SOME (d (~999999, 1, 1)));
        checkString "formatWeekISO negative year" ("-0001-W52-5", D.formatWeekISO (d (~1, 12, 31)));
        List.app (fn s => checkDateOpt ("parseWeekISO rejects \"" ^ s ^ "\"") (NONE, D.parseWeekISO s))
                 [ "", "2024-W35", "2024-W35-", "2024-W35-0", "2024-W35-8", "2024-W00-1"
                 , "2024-W53-1", "2024-w35-7", "2024W357", "2024-W5-7", "2024-W35-07"
                 , "24-W35-7", "2024-W35-7 ", "2024-35-7", "2024-W3x-7", "2024-W35+7"
                 , "99999999-W01-1" ];

        prop "prop: fromIsoWeek inverts isoWeek"
             (Check.forAll dateGen iso
                (fn a => D.fromIsoWeek (D.isoWeek a) = SOME a
                         andalso D.isoWeek a = isoWeekByDefinition a
                         andalso #week (D.isoWeek a) <= D.weeksInIsoYear (#weekYear (D.isoWeek a))));
        prop "prop: parseWeekISO inverts formatWeekISO"
             (Check.forAll dateGen iso
                (fn a => D.parseWeekISO (D.formatWeekISO a) = SOME a))
      end

  fun ordinalTests () =
      let
        val () = section "DateTime: ISO ordinal dates"
      in
        checkString "formatOrdinalISO Jan 1" ("2024-001", D.formatOrdinalISO (d (2024, 1, 1)));
        checkString "formatOrdinalISO Feb 29" ("2024-060", D.formatOrdinalISO (d (2024, 2, 29)));
        checkString "formatOrdinalISO Dec 31 leap" ("2024-366", D.formatOrdinalISO (d (2024, 12, 31)));
        checkString "formatOrdinalISO Dec 31 common" ("2023-365", D.formatOrdinalISO (d (2023, 12, 31)));
        checkString "formatOrdinalISO pads the year" ("0099-032", D.formatOrdinalISO (d (99, 2, 1)));
        checkString "formatOrdinalISO negative year" ("-0044-075", D.formatOrdinalISO (d (~44, 3, 15)));
        checkInvalid "formatOrdinalISO invalid" (fn () => D.formatOrdinalISO (d (2023, 2, 29)));
        (* Review S1 *)
        checkInvalid "formatOrdinalISO year Int.minInt" (fn () => D.formatOrdinalISO (d (!minIntRef, 1, 1)));
        checkInvalid "formatOrdinalISO year -2^31" (fn () => D.formatOrdinalISO (d (!minInt32Ref, 1, 1)));
        checkInvalid "formatOrdinalISO year Int.maxInt" (fn () => D.formatOrdinalISO (d (!maxIntRef, 1, 1)));
        checkInvalid "formatWeekISO year Int.minInt" (fn () => D.formatWeekISO (d (!minIntRef, 1, 1)));
        checkInvalid "formatZonedISO offset Int.minInt"
                     (fn () => D.formatZonedISO (zn (dt (2024, 1, 1, 0, 0, 0, 0), !minIntRef)));
        checkInvalid "formatOffsetISO Int.minInt" (fn () => D.formatOffsetISO (!minIntRef));
        checkDateOpt "parseOrdinalISO 2024-060" (SOME (d (2024, 2, 29)), D.parseOrdinalISO "2024-060");
        checkDateOpt "parseOrdinalISO 2023-060" (SOME (d (2023, 3, 1)), D.parseOrdinalISO "2023-060");
        checkDateOpt "parseOrdinalISO 2024-366" (SOME (d (2024, 12, 31)), D.parseOrdinalISO "2024-366");
        checkDateOpt "parseOrdinalISO negative year" (SOME (d (~44, 3, 15)), D.parseOrdinalISO "-0044-075");
        checkDateOpt "parseOrdinalISO five-digit year" (SOME (d (12345, 1, 1)), D.parseOrdinalISO "12345-001");
        List.app (fn s => checkDateOpt ("parseOrdinalISO rejects \"" ^ s ^ "\"") (NONE, D.parseOrdinalISO s))
                 [ "", "2024", "2024-", "2024-1", "2024-01", "2024-000", "2023-366", "2024-367"
                 , "2024-0601", "2024060", "24-060", "2024-06x", "2024-060 ", "2024-01-01"
                 , "1000000-001", "2024--60" ];
        prop "prop: parseOrdinalISO inverts formatOrdinalISO"
             (Check.forAll dateGen iso
                (fn a => D.parseOrdinalISO (D.formatOrdinalISO a) = SOME a))
      end

  fun run () =
      ( epochDayTable (); dayWalk (); weekdayKnown (); malformedInputs ()
      ; invalidRecords (); durationLaws (); epochSecondKnown ()
      ; orderingTests (); weekdayTests (); monthArithmetic (); yearDayTests ()
      ; weekdaySearch (); subSecondTests (); timeOfDayTests (); offsetTests ()
      ; rfc3339Tests (); isoWeekTests (); ordinalTests () )
end
