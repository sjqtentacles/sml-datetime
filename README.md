# sml-datetime

[![CI](https://github.com/sjqtentacles/sml-datetime/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-datetime/actions/workflows/ci.yml)

Civil (proleptic Gregorian) date and time arithmetic for Standard ML: leap
years, day counting, epoch-day/epoch-second conversion, day-of-week, times of
day, UTC datetimes/instants, durations, and ISO-8601 parsing/formatting (dates
and datetimes). On top of that sit ordering and checked constructors,
month/year/weekday calendar arithmetic, millisecond and nanosecond instants,
ISO week and ordinal dates, datetimes that keep their UTC offset, and the
RFC 3339 timestamp profile.

`sml-datetime` is timezone-free, I/O-free, and deterministic -- it never reads
the wall clock. A `date` is a plain `{ year, month, day }` record, a `time` is
`{ hour, minute, second, nano }`, and a `datetime` pairs the two as an instant
in UTC. Conversions use Howard Hinnant's branch-free days-from-civil algorithm,
so there is no runtime dependency on the host's `Date`/`Time` structures, and
the arithmetic is exact for every year from -999999 to 999999 (`minYear` and
`maxYear`), including pre-1970 instants, which have negative epoch days/seconds.
Dates outside that range are invalid, and an operation whose result would fall
outside it raises `DateTime.Invalid`.

Sub-day totals (`nanoOfDay`), epoch seconds, and durations use `LargeInt.int`
so they stay exact even where the default `int` is 32-bit (e.g. MLton); the
small record fields (`hour`, `nano`, ...) remain plain `int`.

## Portability

Pure Standard ML using only the Basis library -- no FFI, no threads. Verified
on **MLton** and **Poly/ML**.

## Building and testing

```sh
make test        # build + run the suite under MLton (default)
make test-poly   # run the suite under Poly/ML
make all-tests   # run under both
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-datetime
smlpkg sync
```

Then reference the library basis from your own `.mlb`:

```
lib/github.com/sjqtentacles/sml-datetime/datetime.mlb
```

For Poly/ML, `use` the `datetime.sig` and `datetime.sml` sources in order.

## Usage

```sml
val leap = DateTime.isLeapYear 2024            (* true  *)
val dim  = DateTime.daysInMonth (2024, 2)      (* 29    *)

val day  = DateTime.toEpochDay {year=2000, month=1, day=1}   (* 10957 *)
val back = DateTime.fromEpochDay 0             (* {year=1970,month=1,day=1} *)

val nye  = DateTime.addDays {year=2023, month=12, day=31} 1  (* 2024-01-01 *)
val span = DateTime.diffDays ({year=2025,month=1,day=1},
                              {year=2024,month=1,day=1})     (* 366 *)

val dow  = DateTime.dayOfWeek {year=1970, month=1, day=1}    (* 4 = Thursday *)

val iso  = DateTime.formatISO {year=2024, month=2, day=29}   (* "2024-02-29" *)
val SOME dd = DateTime.parseISO "2024-02-29"
val NONE    = DateTime.parseISO "2023-02-29"   (* not a real date *)
```

`dayOfWeek` returns `0 = Sunday .. 6 = Saturday`. Invalid dates raise
`DateTime.Invalid` from `toEpochDay`/`daysInMonth` and yield `NONE`/`false`
from `parseISO`/`isValid`. `parseISO` bounds the year to `minYear..maxYear`,
so an oversized year (e.g. `"999999999999-01-01"`) yields `NONE`
identically on MLton and Poly/ML rather than overflowing the default `int`.

### Times, datetimes, and durations

```sml
(* A time is { hour, minute, second, nano }; a datetime pairs a date + time. *)
val t   = {hour=12, minute=34, second=56, nano=0}
val ok  = DateTime.isValidTime t                       (* true *)
val sod = DateTime.secondOfDay t                       (* 45296 *)

(* Datetimes are instants in UTC; convert to/from seconds since the epoch. *)
val noon = {date={year=2020,month=2,day=29}, time=t}
val secs = DateTime.toEpochSecond noon                 (* 1582979696 : LargeInt.int *)
val back = DateTime.fromEpochSecond 0
           (* {date={year=1970,month=1,day=1}, time=midnight} *)

(* Durations are signed { seconds, nanos } pairs, normalized to 0 <= nanos < 1e9. *)
val later = DateTime.addDuration (noon, DateTime.durationFromSeconds (90*60))
            (* 2020-02-29T14:04:56Z *)
val gap   = DateTime.diff (later, noon)                (* {seconds=5400, nanos=0} *)
val sum   = DateTime.addDurations (gap, DateTime.durationFromSeconds 600)
val tripled = DateTime.scaleDuration (gap, 3)

(* ISO-8601 datetimes: YYYY-MM-DDThh:mm:ss[.fff][Z|±hh:mm]. *)
val SOME a = DateTime.parseDateTimeISO "1970-01-01T00:00:00Z"   (* epoch 0 *)
val SOME b = DateTime.parseDateTimeISO "2020-01-01T05:30:00+05:30"
             (* normalized to 2020-01-01T00:00:00Z *)
val s      = DateTime.formatDateTimeISO noon           (* "2020-02-29T12:34:56Z" *)
```

`parseDateTimeISO` folds any trailing offset into UTC (a missing offset is
treated as UTC), and accepts 1-9 fractional-second digits.
`formatDateTimeISO` always emits UTC with a trailing `Z`, printing a fractional
part only when `nano <> 0` (trailing zeros trimmed). Both `toEpochSecond` and
`parseDateTimeISO` raise `DateTime.Invalid` / yield `NONE` on invalid inputs.

### Calendar arithmetic, weeks, and ordering

```sml
(* Month and year steps clamp to the end of the month. *)
val feb  = DateTime.addMonths ({year=2024, month=1, day=31}, 1)   (* 2024-02-29 *)
val next = DateTime.addYears  ({year=2024, month=2, day=29}, 1)   (* 2025-02-28 *)

(* A period is { years, months, days }; addPeriod (b, periodBetween (a, b)) = a. *)
val age  = DateTime.periodBetween ({year=2024, month=6, day=12},
                                   {year=1970, month=1, day=1})
           (* {years=54, months=5, days=11} *)

val doy  = DateTime.dayOfYear {year=2024, month=2, day=29}        (* 60 *)
val eom  = DateTime.endOfMonth {year=2024, month=2, day=10}       (* 2024-02-29 *)

(* Weekdays are a datatype: Sun | Mon | Tue | Wed | Thu | Fri | Sat. *)
val DateTime.Thu = DateTime.weekday {year=1970, month=1, day=1}
val mon  = DateTime.nextWeekday DateTime.Mon {year=2024, month=2, day=29}  (* 2024-03-04 *)
val SOME thanksgiving =
    DateTime.nthWeekdayOfMonth (2024, 11, DateTime.Thu, 4)        (* 2024-11-28 *)
val clocks = DateTime.lastWeekdayOfMonth (2025, 3, DateTime.Sun)  (* 2025-03-30 *)

(* ISO 8601 week dates and ordinal dates. *)
val wk   = DateTime.isoWeek {year=2021, month=1, day=3}
           (* {weekYear=2020, week=53, weekday=7} *)
val ws   = DateTime.formatWeekISO {year=2021, month=1, day=3}     (* "2020-W53-7" *)
val SOME nye = DateTime.parseWeekISO "2026-W53-4"                 (* 2026-12-31 *)
val os   = DateTime.formatOrdinalISO {year=2024, month=2, day=29} (* "2024-060" *)

val LESS = DateTime.compareDate ({year=2024, month=2, day=28},
                                 {year=2024, month=2, day=29})
val NONE = DateTime.mkDate (2023, 2, 29)       (* checked constructor *)
```

`monthsBetween (a, b)` counts whole months the way `addMonths` steps them, so
2023-02-28 is exactly one month after 2023-01-31 (some libraries report 28
days there). The three fields of a `period` never have mixed signs.

### Times of day, sub-second instants, and duration units

```sml
val SOME t = DateTime.parseTimeISO "23:30:00.25"
val s      = DateTime.formatTimeISO t                  (* "23:30:00.25" *)

(* addToTime wraps at midnight and reports the day carry. *)
val (t', carry) =
    DateTime.addToTime (t, DateTime.durationOf
                             {days=0, hours=1, minutes=45, seconds=0, nanos=0})
    (* 01:15:00.25, carry 1 *)

val stamp = DateTime.fromEpochMilli 1709202600123      (* 2024-02-29T10:30:00.123Z *)
val ns    = DateTime.toEpochNano stamp                 (* 1709202600123000000 *)
val third = DateTime.divDuration (DateTime.durationFromMillis 1000, 3)
            (* {seconds=0, nanos=333333333} *)
```

### Offsets and RFC 3339

A `zoned` value is `{ wall : datetime, offset : int }`: the wall-clock reading
plus its offset in seconds east of UTC (`UTC = wall - offset`). The field is
called `wall` because `local` is a reserved word in Standard ML.

```sml
(* parseZonedISO keeps what was written; offset is NONE when the string has none. *)
val SOME {wall, offset = SOME off} =
    DateTime.parseZonedISO "2024-03-15T10:30:00.5+02:00"   (* wall 10:30:00.5, off 7200 *)
val z    = {wall = wall, offset = off}
val utc  = DateTime.toUtc z                            (* 2024-03-15T08:30:00.5Z *)
val la   = DateTime.atOffset (~8 * 3600) utc           (* wall 00:30:00.5, -08:00 *)
val str  = DateTime.formatZonedISO la                  (* "2024-03-15T00:30:00.5-08:00" *)

(* atZone takes the zone rule as a function from a UTC instant to an offset,
   so a time zone database can be plugged in without this library depending
   on one. *)
val fixed = DateTime.atZone (fn _ => 3600) utc

(* RFC 3339: 4-digit year, mandatory offset, T/Z in either case. *)
val SOME r = DateTime.parseRfc3339 {leapSecond = false} "1996-12-19t16:39:57-08:00"
val out    = DateTime.formatRfc3339 {digits = 3} r     (* "1996-12-19T16:39:57.000-08:00" *)
```

`formatRfc3339` prints a fixed number of fraction digits (0-9, dropping the
rest), so timestamps with the same offset sort as strings; `formatDateTimeISO`
and `formatZonedISO` trim trailing zeros and do not. `parseRfc3339` drops
fraction digits past the ninth rather than failing. With `leapSecond = true`
it accepts `23:59:60` UTC (at any offset) and returns the last nanosecond of
second 59, because a `time` cannot hold second 60. Offsets that are not a
whole number of minutes are written `+hh:mm:ss` by `formatOffsetISO` /
`formatZonedISO` (an extension ISO 8601 does not define) and are refused by
`formatRfc3339`.

## API summary

### Dates

| Function | Description |
| --- | --- |
| `minYear, maxYear : int` | Supported years, -999999 and 999999. |
| `isLeapYear : int -> bool` | Gregorian leap-year test. |
| `daysInMonth : int * int -> int` | Days in `(year, month)`. |
| `isValid : date -> bool` | Whether a date is well-formed. |
| `toEpochDay : date -> int` | Days since 1970-01-01. |
| `fromEpochDay : int -> date` | Inverse of `toEpochDay`. |
| `addDays : date -> int -> date` | Shift by N days (may be negative). |
| `diffDays : date * date -> int` | Difference `a - b` in days. |
| `dayOfWeek : date -> int` | `0 = Sunday .. 6 = Saturday`. |
| `parseISO : string -> date option` | Strict `YYYY-MM-DD`. |
| `formatISO : date -> string` | Zero-padded `YYYY-MM-DD`. |

### Times, datetimes, durations

| Function | Description |
| --- | --- |
| `midnight : time` | `00:00:00.000000000`. |
| `isValidTime : time -> bool` | Whether a time is well-formed (`h 0-23`, `m/s 0-59`, `nano 0-999999999`). |
| `secondOfDay : time -> int` | Whole seconds since midnight. |
| `nanoOfDay : time -> LargeInt.int` | Nanoseconds since midnight. |
| `timeFromNanoOfDay : LargeInt.int -> time` | Inverse of `nanoOfDay`. |
| `isValidDateTime : datetime -> bool` | Date and time both well-formed. |
| `toEpochSecond : datetime -> LargeInt.int` | Seconds since 1970-01-01T00:00:00Z (drops sub-second). |
| `fromEpochSecond : LargeInt.int -> datetime` | Inverse (yields `nano = 0`). |
| `durationFromSeconds : LargeInt.int -> duration` | Whole-second duration. |
| `durationToSeconds : duration -> LargeInt.int` | Whole seconds, floored. |
| `normalizeDuration : LargeInt.int * LargeInt.int -> duration` | Normalize `(seconds, nanos)`. |
| `negateDuration : duration -> duration` | Negate. |
| `addDurations / subDurations : duration * duration -> duration` | Sum / difference. |
| `scaleDuration : duration * int -> duration` | Multiply by an integer factor. |
| `addDuration / subDuration : datetime * duration -> datetime` | Shift an instant. |
| `diff : datetime * datetime -> duration` | Difference `a - b`. |
| `parseDateTimeISO : string -> datetime option` | `YYYY-MM-DDThh:mm:ss[.fff][Z\|±hh:mm]`, normalized to UTC. |
| `formatDateTimeISO : datetime -> string` | UTC `YYYY-MM-DDThh:mm:ss[.fff]Z`. |

### Ordering, constructors, weekdays

| Function | Description |
| --- | --- |
| `compareDate / compareTime / compareDateTime / compareDuration` | Field-by-field `order`; chronological on valid values. |
| `mkDate : int * int * int -> date option` | Checked `(year, month, day)`. |
| `mkTime : int * int * int * int -> time option` | Checked `(hour, minute, second, nano)`. |
| `mkDateTime : date * time -> datetime option` | Checked pair. |
| `isValidDuration : duration -> bool` | `0 <= nanos < 1e9`. |
| `datatype weekday = Sun \| Mon \| Tue \| Wed \| Thu \| Fri \| Sat` | Day of the week. |
| `weekday : date -> weekday` | Weekday of a date. |
| `weekdayToInt : weekday -> int` | `Sun = 0 .. Sat = 6`, as `dayOfWeek`. |
| `weekdayFromInt : int -> weekday option` | Inverse of `weekdayToInt`. |
| `isoWeekdayNumber : date -> int` | ISO numbering, `Mon = 1 .. Sun = 7`. |

### Calendar arithmetic

| Function | Description |
| --- | --- |
| `addMonths / addYears : date * int -> date` | Step months or years, clamping the day to the month's end. |
| `type period = {years, months, days}` | A calendar period. |
| `addPeriod : date * period -> date` | Step `12 * years + months` months (clamping), then add the days. |
| `periodBetween : date * date -> period` | `a - b` as a period; `addPeriod (b, periodBetween (a, b)) = a`. |
| `monthsBetween : date * date -> int` | Whole months from `b` to `a`, truncated toward zero. |
| `daysInYear : int -> int` | 365 or 366. |
| `dayOfYear : date -> int` | 1 to 366. |
| `fromYearDay : int * int -> date option` | `(year, day of year)` to a date. |
| `quarter : date -> int` | 1 to 4. |
| `startOfMonth / endOfMonth / startOfYear / endOfYear : date -> date` | Bounds of the month or year. |
| `startOfWeek : weekday -> date -> date` | Latest date on or before the given one that falls on the weekday. |
| `nextWeekday / previousWeekday : weekday -> date -> date` | Strictly after / strictly before. |
| `nthWeekdayOfMonth : int * int * weekday * int -> date option` | `(year, month, weekday, n)`, `n >= 1`. |
| `lastWeekdayOfMonth : int * int * weekday -> date` | `(year, month, weekday)`. |

### ISO week dates and ordinal dates

| Function | Description |
| --- | --- |
| `weeksInIsoYear : int -> int` | 52 or 53. |
| `isoWeek : date -> {weekYear, week, weekday}` | ISO 8601 week date. |
| `fromIsoWeek : {weekYear, week, weekday} -> date option` | Inverse of `isoWeek`. |
| `parseWeekISO / formatWeekISO` | `YYYY-Www-D`. |
| `parseOrdinalISO / formatOrdinalISO` | `YYYY-DDD`. |

### Time of day, sub-second instants, duration units

| Function | Description |
| --- | --- |
| `noon : time` | `12:00:00`. |
| `timeFromSecondOfDay : int -> time` | Inverse of `secondOfDay`. |
| `parseTimeISO : string -> time option` | `hh:mm:ss[.f]`, 1-9 fraction digits. |
| `formatTimeISO : time -> string` | `hh:mm:ss[.f]`, trailing zeros trimmed. |
| `addToTime : time * duration -> time * int` | Wraps at midnight; also returns the day carry. |
| `diffTime : time * time -> duration` | Difference `a - b`. |
| `truncateToSeconds / truncateToMinutes : time -> time` | Zero the smaller fields. |
| `toEpochMilli / toEpochNano : datetime -> LargeInt.int` | Milliseconds (floored) / nanoseconds since the epoch. |
| `fromEpochMilli / fromEpochNano : LargeInt.int -> datetime` | Inverses. |
| `zeroDuration : duration` | `{seconds = 0, nanos = 0}`. |
| `durationFromMillis / durationFromMicros / durationFromNanos : LargeInt.int -> duration` | From a count of sub-second units. |
| `durationOf : {days, hours, minutes, seconds, nanos} -> duration` | From mixed `int` fields (one day = 86400 s). |
| `durationToMillis / durationToNanos : duration -> LargeInt.int` | Floored milliseconds / exact nanoseconds. |
| `isNegativeDuration : duration -> bool` | Whether its value is below zero (also right for a record that is not normalized). |
| `absDuration : duration -> duration` | Magnitude, always normalized. |
| `divDuration : duration * int -> duration` | Divide, floored to a nanosecond; raises `Div` on 0. |

### Offsets and RFC 3339

| Function | Description |
| --- | --- |
| `type zoned = {wall : datetime, offset : int}` | Wall-clock reading plus seconds east of UTC. |
| `isValidZoned : zoned -> bool` | Valid datetime and `-86400 < offset < 86400`. |
| `toUtc : zoned -> datetime` | The UTC instant. |
| `atOffset : int -> datetime -> zoned` | A UTC instant seen at a fixed offset. |
| `atZone : (datetime -> int) -> datetime -> zoned` | As `atOffset`, with the offset computed from the instant. |
| `parseOffsetISO : string -> int option` | `Z`, `+hh:mm`, `-hh:mm` (and `+hh:mm:ss`). |
| `formatOffsetISO : int -> string` | `Z` for 0, else `+hh:mm` / `-hh:mm`. |
| `parseZonedISO : string -> {wall : datetime, offset : int option} option` | As `parseDateTimeISO`, keeping the wall time and the offset. |
| `formatZonedISO : zoned -> string` | `YYYY-MM-DDThh:mm:ss[.f]` plus the offset. |
| `parseRfc3339 : {leapSecond : bool} -> string -> zoned option` | RFC 3339 section 5.6 timestamps. |
| `formatRfc3339 : {digits : int} -> zoned -> string` | Fixed-width fraction, so strings sort. |

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
exercises leap-year/epoch-day arithmetic, `addDays`/`diffDays`/`dayOfWeek`,
ISO-8601 date round trips, datetime/duration arithmetic including an
ISO-8601 parse with a fractional second and a UTC offset, calendar
arithmetic, ISO week and ordinal dates, times of day, and retained offsets
with RFC 3339 (output is byte-identical under MLton and Poly/ML):

```
Date arithmetic:
  isLeapYear 2024       = true
  daysInMonth(2024,2)   = 29
  toEpochDay 2024-02-29  = 19782
  fromEpochDay roundtrip  = 2024-02-29
  addDays 366           = 2025-03-01
  diffDays              = 366
  dayOfWeek             = 4
  parseISO/formatISO    = 2024-02-29

Datetimes, epoch seconds, and durations:
  toEpochSecond         = 1709202600
  fromEpochSecond       = 2024-02-29T10:30:00Z
  addDuration +90min    = 2024-02-29T12:00:00Z
  diff seconds          = 5400
  parseDateTimeISO frac+offset -> UTC: 2024-03-15T08:30:00.5Z

Calendar arithmetic:
  addMonths 2024-01-31 +1 = 2024-02-29
  addYears  2024-02-29 +1 = 2025-02-28
  periodBetween           = 54y 5m 11d
  dayOfYear / quarter     = 60 / Q1
  endOfMonth              = 2024-02-29
  next Monday             = 2024-03-04
  4th Thursday, Nov 2024  = 2024-11-28
  last Sunday, Mar 2025   = 2025-03-30
  ISO week date           = 2020-W53-7
  ordinal date            = 2024-060
  parseWeekISO 2026-W53-4 = 2026-12-31

Times of day and sub-second instants:
  23:30:00.25 + 1h45m     = 01:15:00.25 (+1 day)
  fromEpochMilli          = 2024-02-29T10:30:00.123Z
  toEpochNano             = 1709202600123000000
  1s / 3                  = 333333333 ns

Offsets and RFC 3339:
  parseZonedISO wall time = 2024-03-15 10:30:00.5
  offset seconds          = 7200
  formatZonedISO          = 2024-03-15T10:30:00.5+02:00
  toUtc                   = 2024-03-15T08:30:00.5Z
  atOffset -08:00         = 2024-03-15T00:30:00.5-08:00
  parseRfc3339 -> UTC     = 1996-12-20T00:39:57Z
  formatRfc3339 (3 digits)= 1996-12-19T16:39:57.000-08:00
```

## License

MIT. See [LICENSE](LICENSE).
