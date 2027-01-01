(* demo.sml - civil date arithmetic, epoch-day/epoch-second round trips,
   ISO-8601 parsing/formatting, duration arithmetic over datetimes, calendar
   (month/year/weekday) arithmetic, ISO week and ordinal dates, times of day,
   and retained UTC offsets with RFC 3339.
   Deterministic: no wall-clock reads, identical output on every run and
   both compilers. *)

structure D = DateTime

val () = print "Date arithmetic:\n"
val d = {year = 2024, month = 2, day = 29}
val () = print ("  isLeapYear 2024       = " ^ Bool.toString (D.isLeapYear 2024) ^ "\n")
val () = print ("  daysInMonth(2024,2)   = " ^ Int.toString (D.daysInMonth (2024, 2)) ^ "\n")

val epoch = D.toEpochDay d
val () = print ("  toEpochDay " ^ D.formatISO d ^ "  = " ^ Int.toString epoch ^ "\n")
val () = print ("  fromEpochDay roundtrip  = " ^ D.formatISO (D.fromEpochDay epoch) ^ "\n")

val nextYear = D.addDays d 366
val () = print ("  addDays 366           = " ^ D.formatISO nextYear ^ "\n")
val () = print ("  diffDays              = " ^ Int.toString (D.diffDays (nextYear, d)) ^ "\n")
val () = print ("  dayOfWeek             = " ^ Int.toString (D.dayOfWeek d) ^ "\n")
val () = print ("  parseISO/formatISO    = " ^ D.formatISO (valOf (D.parseISO "2024-02-29")) ^ "\n")

val () = print "\nDatetimes, epoch seconds, and durations:\n"
val dt = {date = d, time = {hour = 10, minute = 30, second = 0, nano = 0}}
val secs = D.toEpochSecond dt
val () = print ("  toEpochSecond         = " ^ LargeInt.toString secs ^ "\n")
val () = print ("  fromEpochSecond       = " ^ D.formatDateTimeISO (D.fromEpochSecond secs) ^ "\n")

val later = D.addDuration (dt, D.durationFromSeconds 5400)
val () = print ("  addDuration +90min    = " ^ D.formatDateTimeISO later ^ "\n")
val gap = D.diff (later, dt)
val () = print ("  diff seconds          = " ^ LargeInt.toString (#seconds gap) ^ "\n")

val parsedDt = valOf (D.parseDateTimeISO "2024-03-15T10:30:00.5+02:00")
val () = print ("  parseDateTimeISO frac+offset -> UTC: " ^ D.formatDateTimeISO parsedDt ^ "\n")

val () = print "\nCalendar arithmetic:\n"
val jan31 = {year = 2024, month = 1, day = 31}
val () = print ("  addMonths 2024-01-31 +1 = " ^ D.formatISO (D.addMonths (jan31, 1)) ^ "\n")
val () = print ("  addYears  2024-02-29 +1 = " ^ D.formatISO (D.addYears (d, 1)) ^ "\n")
val born = {year = 1970, month = 1, day = 1}
val {years, months, days} = D.periodBetween ({year = 2024, month = 6, day = 12}, born)
val () = print ("  periodBetween           = " ^ Int.toString years ^ "y "
                ^ Int.toString months ^ "m " ^ Int.toString days ^ "d\n")
val () = print ("  dayOfYear / quarter     = " ^ Int.toString (D.dayOfYear d) ^ " / Q"
                ^ Int.toString (D.quarter d) ^ "\n")
val () = print ("  endOfMonth              = " ^ D.formatISO (D.endOfMonth d) ^ "\n")
val () = print ("  next Monday             = " ^ D.formatISO (D.nextWeekday D.Mon d) ^ "\n")
val () = print ("  4th Thursday, Nov 2024  = "
                ^ D.formatISO (valOf (D.nthWeekdayOfMonth (2024, 11, D.Thu, 4))) ^ "\n")
val () = print ("  last Sunday, Mar 2025   = "
                ^ D.formatISO (D.lastWeekdayOfMonth (2025, 3, D.Sun)) ^ "\n")
val () = print ("  ISO week date           = " ^ D.formatWeekISO {year = 2021, month = 1, day = 3} ^ "\n")
val () = print ("  ordinal date            = " ^ D.formatOrdinalISO d ^ "\n")
val () = print ("  parseWeekISO 2026-W53-4 = "
                ^ D.formatISO (valOf (D.parseWeekISO "2026-W53-4")) ^ "\n")

val () = print "\nTimes of day and sub-second instants:\n"
val t = valOf (D.parseTimeISO "23:30:00.25")
val (wrapped, carry) = D.addToTime (t, D.durationOf {days = 0, hours = 1, minutes = 45,
                                                     seconds = 0, nanos = 0})
val () = print ("  23:30:00.25 + 1h45m     = " ^ D.formatTimeISO wrapped
                ^ " (+" ^ Int.toString carry ^ " day)\n")
val stamp = D.fromEpochMilli 1709202600123
val () = print ("  fromEpochMilli          = " ^ D.formatDateTimeISO stamp ^ "\n")
val () = print ("  toEpochNano             = " ^ LargeInt.toString (D.toEpochNano stamp) ^ "\n")
val third = D.divDuration (D.durationFromMillis 1000, 3)
val () = print ("  1s / 3                  = " ^ LargeInt.toString (D.durationToNanos third) ^ " ns\n")

val () = print "\nOffsets and RFC 3339:\n"
val parsedZ = valOf (D.parseZonedISO "2024-03-15T10:30:00.5+02:00")
val z = {wall = #wall parsedZ, offset = valOf (#offset parsedZ)}
val () = print ("  parseZonedISO wall time = " ^ D.formatISO (#date (#wall z)) ^ " "
                ^ D.formatTimeISO (#time (#wall z)) ^ "\n")
val () = print ("  offset seconds          = " ^ Int.toString (#offset z) ^ "\n")
val () = print ("  formatZonedISO          = " ^ D.formatZonedISO z ^ "\n")
val () = print ("  toUtc                   = " ^ D.formatDateTimeISO (D.toUtc z) ^ "\n")
val () = print ("  atOffset -08:00         = "
                ^ D.formatZonedISO (D.atOffset (~8 * 3600) (D.toUtc z)) ^ "\n")
val rfc = valOf (D.parseRfc3339 {leapSecond = false} "1996-12-19t16:39:57-08:00")
val () = print ("  parseRfc3339 -> UTC     = " ^ D.formatDateTimeISO (D.toUtc rfc) ^ "\n")
val () = print ("  formatRfc3339 (3 digits)= " ^ D.formatRfc3339 {digits = 3} rfc ^ "\n")
