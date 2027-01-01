# Calendar systems in `time`

This document describes the calendar-aware layer that sits next to the
existing Gregorian `time.Time` type.

## Goals

- Name the same day in many calendar systems, and convert between them
  without losing the day.
- Provide the Temporal value model: `PlainDate`, `PlainTime`,
  `PlainDateTime`, `Instant`, `ZonedDateTime`, `CalendarDuration`,
  `PlainYearMonth` and `PlainMonthDay`.
- Keep the existing `Time`, `Duration`, `Location` and formatting APIs
  source-compatible.
- Work on every V backend with pure V code and no C library dependency.

## Non-goals

- User-defined calendars. `CalendarKind` is a closed enum, like Temporal's
  built-in calendars.
- Historical observational calendars whose month starts depend on records
  that no algorithm can reproduce. The supported calendars are arithmetic or
  documented approximations.
- Replacing the Gregorian `Time` type. Conversions are explicit.

## Representation

`PlainDate` stores an ISO day number (`i64`, days since 1970-01-01) and a
`CalendarKind`. Every calendar implements two functions:

```v ignore
fn from_date(f DateFields) !i64
fn to_date(days i64) !DateFields
```

All cross-calendar conversions therefore pass through one canonical day
number. This is the same design as `EPOCH_DAY` in `java.time.chrono`, Rata Die
in ICU4X, and the ISO reference date in Temporal.

`DateFields` separates:

- `year`: the proleptic year of the calendar. For `japanese` and
  `chinese`/`dangi` this is the ISO year, matching Temporal.
- `month`: the 1-based position in the year.
- `month_code`: the stable CLDR month identity (`M05L` is a leap month).
- `day`: the day in the month.
- `era`, `era_year`: optional, for calendars that number years in eras.

`parse_month_code` accepts `M` followed by two ASCII digits from `01` through `13`
and an optional `L` for a leap month.

## Supported calendars

| CLDR id | Kind | Notes |
| --- | --- | --- |
| `iso8601` | solar | ISO week rules, no era |
| `gregory` | solar | CE/BCE eras |
| `julian` | solar | proleptic Julian |
| `buddhist` | solar | Gregorian months, BE = CE + 543 |
| `japanese` | solar | Gregorian months, eras from Meiji; ISO year |
| `roc` | solar | Gregorian months, Minguo year |
| `persian` | solar | Borkowski arithmetic leap years |
| `indian` | solar | Indian national (Saka) calendar |
| `coptic` | solar | 13 months, Coptic epoch |
| `ethiopic` | solar | 13 months, Amete Mihret |
| `ethioaa` | solar | Amete Alem = Amete Mihret + 5500 |
| `hebrew` | lunisolar | arithmetic molad + dehiyyot |
| `islamic-civil` | lunar | tabular, Friday epoch |
| `islamic-tbla` | lunar | tabular, Thursday epoch |
| `islamic-umalqura` | lunar | Umm al-Qura table, civil fallback |
| `islamic-rgsa` | lunar | documented approximation |
| `chinese` | lunisolar | table/astronomical, leap months |
| `dangi` | lunisolar | Korean variant |

`calendar_from_id` also accepts a few aliases (`iso`, `gregorian`, `saka`,
`minguo`, `ethiopic-amete-alem`, `islamicc`). The bare id `islamic` is
rejected because it does not select an algorithm; callers must choose.

## Ranges

The value types use the Temporal range of about +/-100,000,000 days around
1970-01-01. Individual calendars can be narrower:

- `islamic-umalqura`: the tabulated AH range, then a civil fallback.
- `chinese` / `dangi`: the range covered by the published tables.
- `japanese`: modern eras from Meiji; earlier dates use Gregorian eras.

Out-of-range input returns a `CalendarError`, never a silently different
date.

## Time zones

`ZonedDateTime` combines an `Instant`, a `time.Location` and a calendar.
`Location.resolve_local` resolves wall-clock times across DST gaps and
overlaps with the Temporal `compatible`, `earlier`, `later` and `reject`
options. `fixed_zone` provides offset-only zones without a new type.

## Formatting

CLDR formatting lives in the `time.locale` submodule so that `time` does not
need to import `json2` (which already imports `time`). The submodule provides
a pattern engine, skeleton lookup, month/era/day-period names and a small
embedded `en`/`fa` data set; additional locales can be loaded at runtime.

## Validation

A shared anchor, 2024-03-20 (ISO), as reported by `Intl.DateTimeFormat`:

| Calendar | Fields |
| --- | --- |
| `persian` | 1403-01-01 AP |
| `hebrew` | 5784 Adar II 10 |
| `islamic-umalqura` | 1445-09-10 AH |
| `chinese` | 2024, month 2, day 11 |
| `japanese` | Reiwa 6 |
| `buddhist` | 2567 BE |
| `roc` | 113 |
| `coptic` | 1740-07-11 |
| `ethiopic` | 2016-07-11 |
| `indian` | 1945-12-30 Saka |
| `islamic-civil` | 1445-09-10 AH |
| `islamic-tbla` | 1445-09-11 AH |

- Known Julian day anchors for every calendar.
- Round-trip and monotonicity properties over large day ranges.
- Differential golden data from ICU4X/ICU, the Temporal polyfill and
  `Intl.DateTimeFormat`.
- Persian dates compared with `jalaali-js` and `Intl`.
- DST matrices for zones with one-hour, thirty-minute and whole-day
  transitions.
- Parsing fuzzing: malformed input must return an error, not panic.

## Helpers

`PlainDate` has the usual query set: `start_of_month`, `end_of_month`,
`start_of_year`, `end_of_year`, `start_of_week`, `end_of_week`,
`weeks_in_month`, `weeks_in_year`, `week_of_year`, `year_of_week`,
`quarter`, `min`, `max`, `is_same_day`, `is_same_month`, `is_same_year`,
`is_equal_calendar`, `is_weekend`, `is_weekday`, `to_plain_date_time`,
`to_plain_year_month` and `to_plain_month_day`.

`CalendarKind` exposes `minimum_months_in_year`, `maximum_months_in_year`,
`minimum_days_in_month`, `maximum_days_in_month`, `days_in_week` and
`eras()`. `supported_calendars` lists every kind, and `is_solar`,
`is_lunar` and `is_lunisolar` classify them.

`PlainTime` and `PlainDateTime` have `with` and `round`; `PlainDateTime`
also has `start_of_day`, `end_of_day`, `to_plain_date` and `to_plain_time`.
`Instant` has `round` and `since`.

## Zone transitions

`Location` exposes `transition_at`, `next_transition`, `previous_transition`,
`offset_bounds` and `possible_instants`. `ZonedDateTime` adds `end_of_day`,
`start_of_week`, `start_of_month`, `start_of_year`, the matching end methods,
`next_transition`, `previous_transition`, `to_time_zone` and `round`.
`resolve_local` uses these transitions for gap and overlap resolution.

## Formatting

`time.locale` has data for `en`, `fa`, `ar`, `he`, `ja`, `zh`, `hi` and `th`.
It parses BCP 47 region/script subtags and the `u-ca`, `u-nu` and `u-hc`
extensions. Patterns support the LDML fields used by these locales, `latn`,
`arabext`, `arab`, `thai`, `deva` and `hanidec` digits, hour cycles,
`format_to_parts`, `format_range`, `resolved_options`, `week_info` and
relative time.
The `format_plain_*` and `format_zoned_date_time` methods convert a date to the
calendar of the format. `format_fields` expects fields in that calendar.

## Duration math and intervals

`CalendarDuration` has `round`, `total`, `balance` and `compare`, all of
which take an optional `relative_to` date when calendar units are involved.
`CalendarDuration.round` returns an out-of-range error if the magnitude of the
day and clock total, the rounding step or the rounded result exceeds
`max_i64` nanoseconds.

`DateInterval`, `TimeInterval` and `DateTimeInterval` provide `contains`,
`overlaps`, `intersect`, `union` and `duration`.

## References

- Temporal: https://tc39.es/proposal-temporal/ and
  https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Temporal
- RFC 9557: https://www.rfc-editor.org/rfc/rfc9557
- CLDR / UTS #35: https://unicode.org/reports/tr35/
- ICU4X `icu_calendar`: https://docs.rs/icu_calendar/
- Noda Time: https://nodatime.org/
- Calendrical Calculations, Dershowitz and Reingold.
