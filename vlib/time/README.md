## Description

V's `time` module, provides utilities for working with time and dates:

- parsing of time values expressed in one of the commonly used standard time/date formats
- formatting of time values
- arithmetic over times/durations
- converting between local time and UTC (timezone support)
- stop watches for accurately measuring time durations
- sleeping for a period of time

`Duration.debug()` breaks down the full signed duration range into units. Zero displays as
`Duration: 0s`.

`time.until(t)` returns `t - time.now()` as a `time.Duration`, complementing
`time.since(t)`. As with `Time` subtraction, the interval must fit in `Duration`;
representable intervals are positive for future times and negative for past times.
Both helpers use the wall clock; use a stopwatch to measure elapsed time independently
of system clock adjustments.

Dates before year 1 use the proleptic Gregorian calendar with astronomical year numbering: year
0 is 1 BC and is a leap year. Unix timestamp and day-offset conversions preserve dates at the
400-year cycle boundaries before year 0, including March 1 and 2 of years -400, -800 and -1200.
`days_from_unix_epoch`, `day_of_week` and `Time.week_of_year()` use the same calendar for
year zero and negative years. Weekdays remain 1 (Monday) through 7 (Sunday), and ISO week
numbers repeat every 400 years. The zero `Time` value has Unix timestamp `-62167219200`.

`time.ticks()` returns milliseconds since the UNIX epoch on Unix platforms. On Windows it
returns a 64-bit count of milliseconds since system startup, which does not wrap after
49.7 days. The Windows counter is resolved at runtime so it also works with bundled TCC
versions whose import library does not list `GetTickCount64`.

On Darwin, the `C.timeval` declarations in `time` and `os` follow the C ABI.
`tv_sec` is `i64` and `tv_usec` is `i32`.

`Time.strftime()` formats local times using their local calendar fields and UTC times in UTC.
On Windows, `Time.strftime()` converts calendar values without the C runtime's
`gmtime` year-3000 limit, so dates such as `3001-06-28` can be formatted. The
available format directives still depend on the platform's `strftime` implementation.

## Blocking contracts and safe HTTP-date writes

`sleep(duration)` waits for the given duration, which is bounded. `new_ticker` and
`new_timer` spawn a worker without blocking the caller; `Ticker.stop`, `Timer.stop`,
and `Timer.reset` wait on channels and a mutex without a timeout.

`write_http_header(dst &u8, dst_len)` and `update_http_header(dst &u8, dst_len, ...)`
are unsafe raw-pointer writes. `Time.write_http_header_bytes(dst []u8)` and
`update_http_header_bytes(dst []u8, ...)` are safe slice-backed wrappers that report
an error when the destination is shorter than 29 bytes.

## Examples

You can see the current time. [See](https://play.vlang.io/?query=c121a6dda7):

```v
import time

println(time.now())
```

`time.Time` values can be compared, [see](https://play.vlang.io/?query=133d1a0ce5):

```v
import time

const time_to_test = time.Time{
	year:       1980
	month:      7
	day:        11
	hour:       21
	minute:     23
	second:     42
	nanosecond: 123456789
}

println(time_to_test.format())

assert '1980-07-11 21:23' == time_to_test.format()
assert '1980-07-11 21:23:42' == time_to_test.format_ss()
assert '1980-07-11 21:23:42.123' == time_to_test.format_ss_milli()
assert '1980-07-11 21:23:42.123456' == time_to_test.format_ss_micro()
assert '1980-07-11 21:23:42.123456789' == time_to_test.format_ss_nano()
```

You can also parse strings to produce time.Time values,
[see](https://play.vlang.io/p/b02ca6027f):

```v
import time

s := '2018-01-27 12:48:34'
t := time.parse(s) or { panic('failing format: ${s} | err: ${err}') }
println(t)
println(t.unix())
```

V's time module also has these parse methods:

For numeric weekdays, `parse_format` accepts 0 through 6 for `d` and 1 through 7 for `c`.
Other digits return an error. The parser does not check whether the weekday matches the date.

Month and weekday names in `parse_format` may end the input. For example,
`time.parse_format('May', 'MMMM')!` and `time.parse_format('Jul', 'MMM')!`
return times in May and July, respectively; weekday tokens also accept a terminal name.

`parse_format(s, format)` requires the format to cover the entire input, including literals.
Unmatched trailing text or whitespace returns an error instead of parsing only a prefix.

Unpadded clock tokens `H`, `h`, `k`, `m`, and `s` accept one or two digits, including
leading zeros. Their doubled forms require exactly two digits. Thus layouts such as
`YYYY-MM-DD k:m:s` read back both `2024-07-15 3:4:5` and `2024-07-15 23:40:50`.

`parse_format` defaults an omitted month to January. Day-only layouts such as
`time.parse_format('31', 'DD')!` therefore accept January 31; an explicit month still
enforces its actual length.

`Time.custom_format('YYYY')` pads nonnegative years to at least four digits, so year `100`
is written as `0100`. For nonnegative years, `YY` writes the final two year digits
with leading zeros. Negative years retain their existing `YYYY` and `YY` representations.

`Time.custom_format('DDDo')` writes the day of the year as an English ordinal.
Days ending in 11, 12, or 13 always take `th`, as in `111th`, `212th`, and `313th`.

`parse_format` supports `A` for `AM`/`PM` and `a` for `am`/`pm`. Use these markers with
an hour from `1` to `12`, for example `time.parse_format('02:30:45PM', 'hh:mm:ssA')!`
returns hour `14`, while `12:00:00AM` returns hour `0`. Layouts without a marker retain
their existing 24-hour behavior.

```v ignore
fn parse(s string) !Time
fn parse_iso8601(s string) !Time
fn parse_rfc2822(s string) !Time
fn parse_rfc3339(s string) !Time
```

`time.new(...)` validates the provided fields before calculating the Unix timestamp.
Omitted `month` and `day` values default to `1`, and out-of-range values panic.
Use `t.is_zero()` to check whether a `time.Time` is still its zero value before formatting or
serializing it.

IANA time zone data can be loaded by name and used to convert Unix timestamps
or UTC `Time` values to that location's calendar time. `load_location` searches
`ZONEINFO`, system zoneinfo paths, and V's installed `zoneinfo.zip`. Programs
that need embedded time zone data (no system zoneinfo, portable binaries) can
import `time.tzdata`.

`load_location('Local')` uses the system time zone when `TZ` is unset. On POSIX,
setting `TZ` to an empty string selects UTC. On Windows, `os.setenv('TZ', '', true)`
removes `TZ`, so the local location uses the system time zone. To select UTC explicitly
on either platform, use `load_location('UTC')` or set `TZ` to the POSIX rule `UTC0`.

```v
import time
import time.tzdata as _

shanghai := time.load_location('Asia/Shanghai')!
local := time.unix(1_704_067_200).in(shanghai)!
assert local.format_ss() == '2024-01-01 08:00:00'
assert local.unix() == 1_704_067_200
assert (local.zone()!).offset == 28_800
```

IANA-zoned values keep `unix` as the absolute UTC epoch instant. Calendar
fields (`year`, `hour`, ...) are wall time in that location. Prefer
`t.location()` / `t.zone()` over the older `is_local` flag: `is_local` only
marks system-local wall time with a fixed process offset and is left `false`
on IANA-zoned `Time` values.

`parse_rfc3339`, `parse_iso8601` and `parse_rfc2822` keep a non-zero UTC offset
in the same way: the calendar fields stay as written, and `t.zone()` returns a
fixed zone with that offset (in seconds east of UTC). Inputs ending in `Z`,
`+00:00` or `-00:00` (or `+0000`, `-0000`, `UT` and `GMT` for `parse_rfc2822`)
give plain UTC values without a location.
`parse_iso8601` also accepts hour-only offsets such as `+05` and `-03`. They have the
same meaning as `+05:00` and `-03:00`. Both `+00` and `-00` denote UTC.

```v
import time

t := time.parse_rfc3339('2024-07-15T18:30:45-05:00')!
assert t.format_ss() == '2024-07-15 18:30:45'
assert (t.zone()!).offset == -18_000
assert t.format_rfc3339() == '2024-07-15T23:30:45.000Z'
```

The bundled `vlib/time/tzdata/zoneinfo.zip` is a store-only (uncompressed) zip
of IANA zoneinfo files for offline use via `import time.tzdata`. Refresh it
from a full IANA tzdb source archive with packrat data enabled, so named zones
retain their pre-1970 histories. For example, from an extracted tzdb source
archive:

```sh
make PACKRATDATA=backzone PACKRATLIST= ZFLAGS='-b slim' \
  DESTDIR=/tmp/tzdb-full TZDIR=/zoneinfo posix_only
cd /tmp/tzdb-full/zoneinfo
find . -type f -print | LC_ALL=C sort | sed 's#^./##' | \
  zip -0 -X /path/to/v/vlib/time/tzdata/zoneinfo.zip -@
```

`time.parse_duration(s)` parses a string such as `1h30m`, `-1.5s` or `300ms` into a
`time.Duration`. The format is the one of Go's `time.ParseDuration`: an optional sign,
followed by one or more decimal numbers, each with an optional fraction and a unit. The
units are `ns`, `us` (or `µs`), `ms`, `s`, `m` and `h`; only `0` can be written without one.
A string that is not a duration, a number without a unit, an unknown unit such as `d`, and
a duration that does not fit in the `i64` range of nanoseconds are reported as errors:

```v
import time

timeout := time.parse_duration('1h30m')!
assert timeout == 90 * time.minute
assert time.parse_duration('-1.5s')! == -1500 * time.millisecond
assert time.parse_duration('2h45m30.5s')!.seconds() == 9930.5

time.parse_duration('5') or { assert err.msg() == 'missing unit in duration: "5"' }
time.parse_duration('1d') or { assert err.msg() == 'unknown unit "d" in duration: "1d"' }
```

`Duration.str()` is meant for display. For a minute or more it writes forms such as
`1:30:00`, which are not duration strings, so `parse_duration` does not read them back.
Negative durations retain a single minus sign even at the minimum `i64` value:
`time.Duration(i64(-9223372036854775807) - 1).str()` returns `-2562047:47:16`.
It renders the maximum `i64` duration as `2562047:47:16`, including `time.infinite`.
The `time.infinite` constant still tells APIs that support it to wait forever; displaying it
uses the same duration format as other finite `i64` values.

Another very useful feature of the `time` module is the stop watch,
for when you want to measure short time periods, elapsed while you
executed other tasks. [See](https://play.vlang.io/?query=f6c008bc34):

```v
import time

fn do_something() {
	time.sleep(510 * time.millisecond)
}

fn main() {
	sw := time.new_stopwatch()
	do_something()
	println('Note: do_something() took: ${sw.elapsed().milliseconds()} ms')
}
```

A wait that needs to participate in a `select` uses `sync.new_timer`, which sends the
time on a channel: see the `sync` module.

`Time.from_json_string` accepts a quoted value returned by `to_json()` as well as the unquoted
value passed by json2. Unix timestamp strings contain decimal digits with an optional leading
minus and must fit in `i64`. Empty, malformed, and overflowing values return an error.
`clean12()` uses a single-digit hour when appropriate, followed by `a.m.` or `p.m.`.

`unix_milli`, `unix_micro` and `unix_nano` round the seconds component down for negative
timestamps, keeping `Time.nanosecond` in `0 .. 999_999_999`. `unix_nanosecond` and
`unix_microsecond` carry out-of-range subsecond arguments into the seconds component.
`Location.unix_nanosecond_to_local` applies the same normalization before choosing the zone.

## Timers

`time.new_timer(d)` sends the current time once on `timer.c` after at least `d`.
The channel has capacity one, and nonpositive durations expire immediately.
Call `timer.stop()` when abandoning a timer to release its waiting worker.

`stop()` cancels an active expiration, waits for its worker to finish, and removes any buffered
value. It returns `true` when it canceled an active worker and `false` after the timer had sent
its value or was already stopped. It leaves `timer.c` open.

`reset(d)` cancels the previous expiration, removes any buffered value, and starts a new wait.
It returns whether the previous timer was active, using the same definition as `stop()`.
Receives begun after `reset()` returns cannot receive a value from the previous expiration.
Calls to `stop()` and `reset()` on the same timer are safe from concurrent threads.

```v
import time

mut timer := time.new_timer(time.second)
defer { timer.stop() }
timer.reset(10 * time.millisecond)
println(<-timer.c)
```

## Calendar arithmetic and monotonic readings

`Time.weekday()` returns a `Weekday` enum using ISO numbering: Monday is 1 and Sunday is 7.
`Time.add_date(years, months, days)` normalizes the requested month, clamps the original day
to that month's last day, then applies the day offset. January 31 plus one month becomes
February 28 or 29. The method preserves nanoseconds and the associated location.

Ambiguous times prefer the original UTC offset when it remains valid. Nonexistent times use
the original offset and normalize to a nearby valid time: in New York, advancing March 9,
2024 at 02:30 by one day gives March 10 at 03:30; moving back from March 11 at 02:30 gives
March 10 at 01:30. A zero date adjustment preserves the original instant.

`time.clock()` returns monotonic milliseconds with a platform-dependent origin. Subtract two
readings to measure elapsed time; the value is not a Unix timestamp or a portable process age.

Darwin clock initialization retains its native function declarations in cached and uncached C
builds, preserving headerless output without adding a Mach SDK include to the module.

## Tickers

`time.new_ticker(d)` sends periodic time values on `ticker.c`. The duration must be positive;
zero and negative durations panic. The channel holds at most one tick. A slow receiver causes
ticks to be dropped, while later ticks continue on the original monotonic schedule.

Call `ticker.stop()` when finished to release its waiting worker, even for a long interval.
It waits for the worker to finish and removes any buffered tick. The channel stays open,
and repeated or concurrent calls to `stop()` are safe.

```v
import time

mut ticker := time.new_ticker(10 * time.millisecond)
defer { ticker.stop() }
for _ in 0 .. 3 {
	println(<-ticker.c)
}
```

Linux and AMD64 macOS C freestanding use the same TZif and POSIX timezone rule engine as
`load_location`, with kernel filesystem, environment, clock, and locking services.
`now()` and `Time.local()` retain their local calendar fields and epoch precision,
including both occurrences of a repeated DST hour. Unresolved local literals choose
the earlier occurrence of a repeated hour; nonexistent wall times normalize forward
by the clock jump. Elapsed additions cross transitions by their actual duration;
`add_date` preserves the calendar and its existing offset preference.

The local-clock configuration is a snapshot of the startup `TZ` and `ZONEINFO`
environment. Missing or invalid configured data falls back to UTC. Successful data
is cached only on stable heap storage; registering a timezone loader invalidates
that cache. Explicit `load_location('Local')` performs a fresh lookup. Local `Time`
values retain an offset snapshot rather than a location pointer, so they remain
valid after a scoped arena or preallocation scope is released. As elsewhere, an
explicit IANA-zoned `Time` retains its `Location` and shares that object's lifetime.
Fallback loaders run outside the registry lock. Use `utc()` for clocks inside a
loader; recursive local-clock loading is rejected rather than waiting on itself.

## Calendar systems

The Gregorian `Time` type is unchanged. A calendar-aware layer lives next to
it, modelled on Temporal: a date is stored as a day number since
1970-01-01, and a calendar only decides how that day is named and how months
and years are counted.

```v ignore
import time

d := time.plain_date(time.DateFields{
	year: 1403
	month: 1
	day: 1
}, .persian)!
println(d.fields()!.month_code) // M01
println(d.to_string())          // 2024-03-20[u-ca=persian]
```

`CalendarKind` uses the CLDR identifiers (`iso8601`, `gregory`, `julian`,
`buddhist`, `japanese`, `roc`, `persian`, `indian`, `coptic`, `ethiopic`,
`ethioaa`, `hebrew`, `islamic-civil`, `islamic-tbla`, `islamic-umalqura`,
`islamic-rgsa`, `chinese`, `dangi`). `calendar_from_id` resolves them.

`DateFields.month_code` is stable across years (`M05L` is a leap month),
while `month` is the position inside the year. `era` and `era_year` are
optional, because not every calendar uses eras.

`CalendarKind.in_leap_year` takes a year in that calendar. Buddhist year 2567 and
Republic of China year 113 both correspond to Gregorian 2024. Julian leap years
occur every four years, including 1900.

The main types are `PlainDate`, `PlainTime`, `PlainDateTime`, `Instant`,
`ZonedDateTime`, `CalendarDuration`, `PlainYearMonth` and `PlainMonthDay`.
`PlainDate`, `PlainDateTime` and `ZonedDateTime` carry a `CalendarKind`;
`Instant` does not. `ZonedDateTime` pairs an `Instant` with a
`time.Location` and a calendar.

```v ignore
z := time.parse_zoned_date_time(
	'2024-03-20T12:00:00+03:30[Asia/Tehran][u-ca=persian]'
)!
println(z.plain_date()!.to_string())
```

Conversions to and from the existing type are explicit:
`plain_date_from_time`, `plain_date_time_from_time`,
`zoned_date_time_from_time`, `instant_from_time`, and the corresponding
`to_time()` methods.

Calendar arithmetic uses `CalendarDuration` (years, months, weeks, days plus
exact time units), because a month is not a fixed number of days.
`PlainDate.add` applies calendar units in the calendar, then days. Time units
are rejected on a date-only value.

The ISO 8601 / RFC 9557 representation is used by `to_string()` and the
`parse_*` functions, including `[u-ca=...]` and `[Zone/Name]` annotations.

For ISO dates, `PlainMonthDay.to_json()` writes only `"MM-DD"`. Decoding
chooses the first valid reference year starting in 1970. For example,
March 20, 2024 becomes `"03-20"` and decodes with reference year 1970.
February 29 decodes with reference year 1972. Equality includes the reference
date, so the decoded value can compare unequal to the original even when
the month and day match.

`PlainDate` also provides `start_of_month`, `end_of_month`, `start_of_year`,
`end_of_year`, `start_of_week`, `end_of_week`, `weeks_in_month`,
`weeks_in_year`, `min`, `max`, `is_same_day`, `is_same_month`, `is_same_year`
and the projection helpers `to_plain_date_time`, `to_plain_year_month` and
`to_plain_month_day`. `Location` exposes `transition_at`, `next_transition`,
`previous_transition`, `offset_bounds` and `possible_instants`.

Locale-aware formatting lives in the `time.locale` submodule, with data for
`en`, `fa`, `ar`, `he`, `ja`, `zh`, `hi` and `th`, BCP 47 region/script
handling, `u-ca`, `u-nu` and `u-hc` extensions, `format_to_parts`,
`format_range`, `week_info` and relative time.
