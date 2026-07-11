(* demo.sml - civil date arithmetic, epoch-day/epoch-second round trips,
   ISO-8601 parsing/formatting, and duration arithmetic over datetimes.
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
