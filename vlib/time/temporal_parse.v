module time

// ISO 8601 / RFC 9557 parsing for the calendar-aware types.

enum OffsetKind {
	absent
	zulu
	numeric
}

struct ParsedOffset {
	kind    OffsetKind
	seconds int
}

struct ParsedAnnotations {
	zone     ?string
	calendar ?CalendarKind
}

struct ParsedExtended {
	date           DateFields
	time           PlainTime
	has_time       bool
	offset_kind    OffsetKind
	offset_seconds int
	zone           ?string
	calendar       ?CalendarKind
}

struct IsoScanner {
	s string
mut:
	pos int
}

fn (mut sc IsoScanner) peek(c u8) bool {
	return sc.pos < sc.s.len && sc.s[sc.pos] == c
}

fn (mut sc IsoScanner) skip(c u8) {
	if sc.peek(c) {
		sc.pos++
	}
}

fn (mut sc IsoScanner) read_digits(min int, max int) !int {
	start := sc.pos
	mut value := 0
	for sc.pos < sc.s.len && sc.s[sc.pos] >= `0` && sc.s[sc.pos] <= `9` && sc.pos - start < max {
		value = value * 10 + int(sc.s[sc.pos] - `0`)
		sc.pos++
	}
	if sc.pos - start < min {
		return calendar_error(.invalid_date, 'expected ${min} digit(s) at byte ${start}')
	}
	return value
}

fn (mut sc IsoScanner) read_date() !DateFields {
	if sc.peek(`+`) || sc.peek(`-`) {
		sign := if sc.peek(`-`) { -1 } else { 1 }
		sc.pos++
		year := sc.read_digits(6, 6)!
		sc.skip(`-`)
		month := sc.read_digits(2, 2)!
		sc.skip(`-`)
		day := sc.read_digits(2, 2)!
		return DateFields{
			year:       sign * year
			month:      month
			month_code: MonthCode{
				number: u8(month)
			}
			day:        day
		}
	}
	year := sc.read_digits(4, 4)!
	sc.skip(`-`)
	month := sc.read_digits(2, 2)!
	sc.skip(`-`)
	day := sc.read_digits(2, 2)!
	return DateFields{
		year:       year
		month:      month
		month_code: MonthCode{
			number: u8(month)
		}
		day:        day
	}
}

fn (mut sc IsoScanner) read_time() !PlainTime {
	hours := sc.read_digits(2, 2)!
	mut minutes := 0
	mut seconds := 0
	mut nanoseconds := 0
	if sc.peek(`:`) {
		sc.pos++
		minutes = sc.read_digits(2, 2)!
		if sc.peek(`:`) {
			sc.pos++
			seconds = sc.read_digits(2, 2)!
			if sc.peek(`.`) || sc.peek(`,`) {
				sc.pos++
				start := sc.pos
				mut frac := i64(0)
				for sc.pos < sc.s.len && sc.s[sc.pos] >= `0` && sc.s[sc.pos] <= `9`
					&& sc.pos - start < 9 {
					frac = frac * 10 + i64(sc.s[sc.pos] - `0`)
					sc.pos++
				}
				if sc.pos == start {
					return calendar_error(.invalid_date, 'empty fractional second')
				}
				for _ in 0 .. 9 - (sc.pos - start) {
					frac *= 10
				}
				nanoseconds = int(frac)
			}
		}
	} else if sc.pos + 2 <= sc.s.len && sc.s[sc.pos] >= `0` && sc.s[sc.pos] <= `9` {
		// basic form HHMM[SS]
		minutes = sc.read_digits(2, 2)!
		if sc.pos + 2 <= sc.s.len && sc.s[sc.pos] >= `0` && sc.s[sc.pos] <= `9` {
			seconds = sc.read_digits(2, 2)!
		}
	}
	return plain_time(hours, minutes, seconds, nanoseconds)!
}

fn (mut sc IsoScanner) read_offset() !ParsedOffset {
	if sc.peek(`Z`) || sc.peek(`z`) {
		sc.pos++
		return ParsedOffset{
			kind: OffsetKind.zulu
		}
	}
	if !sc.peek(`+`) && !sc.peek(`-`) {
		return ParsedOffset{
			kind: OffsetKind.absent
		}
	}
	sign := if sc.peek(`-`) { -1 } else { 1 }
	sc.pos++
	hours := sc.read_digits(2, 2)!
	mut minutes := 0
	mut seconds := 0
	if sc.peek(`:`) {
		sc.pos++
		minutes = sc.read_digits(2, 2)!
		if sc.peek(`:`) {
			sc.pos++
			seconds = sc.read_digits(2, 2)!
		}
	} else if sc.pos + 2 <= sc.s.len && sc.s[sc.pos] >= `0` && sc.s[sc.pos] <= `9` {
		minutes = sc.read_digits(2, 2)!
		if sc.pos + 2 <= sc.s.len && sc.s[sc.pos] >= `0` && sc.s[sc.pos] <= `9` {
			seconds = sc.read_digits(2, 2)!
		}
	}
	if hours > 23 || minutes > 59 || seconds > 59 {
		return calendar_error(.invalid_date, 'invalid UTC offset')
	}
	return ParsedOffset{
		kind:    OffsetKind.numeric
		seconds: sign * (hours * seconds_per_hour + minutes * seconds_per_minute + seconds)
	}
}

fn (mut sc IsoScanner) read_annotations() !ParsedAnnotations {
	mut zone := ?string(none)
	mut cal := ?CalendarKind(none)
	for sc.pos < sc.s.len {
		if sc.s[sc.pos] != `[` {
			return calendar_error(.invalid_date, 'unexpected character at byte ${sc.pos}')
		}
		rest := sc.s[sc.pos..]
		close := rest.index(']') or {
			return calendar_error(.invalid_date, 'unterminated annotation')
		}
		content := rest[1..close]
		critical := content.starts_with('!')
		body := if critical { content[1..] } else { content }
		if eq := body.index('=') {
			key := body[..eq]
			value := body[eq + 1..]
			if key == 'u-ca' {
				if cal == none {
					cal = calendar_from_id(value)!
				}
			} else if critical {
				return calendar_error(.unsupported, 'unsupported critical annotation: ${key}')
			}
		} else {
			if body.len == 0 {
				return calendar_error(.invalid_date, 'empty time zone annotation')
			}
			zone = body
		}
		sc.pos += close + 1
	}
	return ParsedAnnotations{
		zone:     zone
		calendar: cal
	}
}

fn parse_iso_extended(s string) !ParsedExtended {
	mut sc := IsoScanner{
		s: s
	}
	date := sc.read_date()!
	iso_from_date(date)! // rejects dates that do not exist
	mut tm := PlainTime{}
	mut has_time := false
	if sc.peek(`T`) || sc.peek(`t`) || sc.peek(` `) {
		sc.pos++
		tm = sc.read_time()!
		has_time = true
	}
	off := sc.read_offset()!
	ann := sc.read_annotations()!
	if sc.pos != s.len {
		return calendar_error(.invalid_date, 'trailing characters in "${s}"')
	}
	return ParsedExtended{
		date:           date
		time:           tm
		has_time:       has_time
		offset_kind:    off.kind
		offset_seconds: off.seconds
		zone:           ann.zone
		calendar:       ann.calendar
	}
}

fn calendar_or_default(cal ?CalendarKind) CalendarKind {
	return cal or { CalendarKind.iso8601 }
}

// parse_plain_date reads an ISO 8601 / RFC 9557 date.
pub fn parse_plain_date(s string) !PlainDate {
	ext := parse_iso_extended(s)!
	days := i64(days_from_civil(ext.date.year, ext.date.month, ext.date.day))
	return plain_date_from_iso_days(days, calendar_or_default(ext.calendar))
}

// parse_plain_time reads HH, HH:MM or HH:MM:SS[.fraction], optionally with
// annotations.
pub fn parse_plain_time(s string) !PlainTime {
	looks_like_date := (s.len >= 5 && s[4] == `-`) || (s.len > 0 && (s[0] == `+` || s[0] == `-`))
	if !looks_like_date {
		mut sc := IsoScanner{
			s: s
		}
		tm := sc.read_time()!
		sc.read_annotations()!
		if sc.pos != s.len {
			return calendar_error(.invalid_date, 'trailing characters in "${s}"')
		}
		return tm
	}
	ext := parse_iso_extended(s)!
	return ext.time
}

// parse_plain_date_time reads a date with an optional time.
pub fn parse_plain_date_time(s string) !PlainDateTime {
	ext := parse_iso_extended(s)!
	days := i64(days_from_civil(ext.date.year, ext.date.month, ext.date.day))
	date := plain_date_from_iso_days(days, calendar_or_default(ext.calendar))!
	return plain_date_time(date, ext.time)
}

// parse_instant reads a date-time with a UTC offset or Z.
pub fn parse_instant(s string) !Instant {
	ext := parse_iso_extended(s)!
	if !ext.has_time {
		return calendar_error(.invalid_date, 'instant requires a time')
	}
	if ext.offset_kind == .absent {
		return calendar_error(.invalid_date, 'instant requires a UTC offset')
	}
	off := if ext.offset_kind == .zulu { 0 } else { ext.offset_seconds }
	local := i64(days_from_civil(ext.date.year, ext.date.month, ext.date.day)) * seconds_per_day +
		ext.time.nanoseconds() / 1_000_000_000
	return instant_from_unix(local - off, ext.time.nanosecond())
}

fn parse_time_zone_id(zone_name string) !&Location {
	if zone_name.starts_with('+') || zone_name.starts_with('-') {
		mut zsc := IsoScanner{
			s: zone_name
		}
		off := zsc.read_offset()!
		if off.kind != .numeric || zsc.pos != zone_name.len {
			return calendar_error(.invalid_date, 'invalid offset time zone: ${zone_name}')
		}
		return fixed_zone(zone_name, off.seconds)
	}
	return load_location(zone_name)
}

// parse_zoned_date_time reads a date-time with a time zone annotation.
pub fn parse_zoned_date_time(s string) !ZonedDateTime {
	ext := parse_iso_extended(s)!
	if !ext.has_time {
		return calendar_error(.invalid_date, 'zoned date-time requires a time')
	}
	zone_name := ext.zone or {
		return calendar_error(.invalid_date, 'zoned date-time requires a time zone annotation')
	}
	loc := parse_time_zone_id(zone_name)!
	local := i64(days_from_civil(ext.date.year, ext.date.month, ext.date.day)) * seconds_per_day +
		ext.time.nanoseconds() / 1_000_000_000
	mut seconds := i64(0)
	match ext.offset_kind {
		.zulu {
			seconds = local
		}
		.numeric {
			seconds = local - ext.offset_seconds
			actual := loc.offset_at(seconds)!
			if actual != ext.offset_seconds {
				return calendar_error(.ambiguous, 'offset ${ext.offset_seconds} does not match ${zone_name} at that instant')
			}
		}
		.absent {
			seconds = loc.resolve_local(local, .compatible)!
		}
	}
	return ZonedDateTime{
		instant:  instant_from_unix(seconds, ext.time.nanosecond())!
		loc:      loc
		calendar: calendar_or_default(ext.calendar)
	}
}

// parse_calendar_duration reads an ISO 8601 duration with calendar units.
pub fn parse_calendar_duration(s string) !CalendarDuration {
	mut sc := IsoScanner{
		s: s
	}
	if sc.pos >= s.len {
		return calendar_error(.invalid_date, 'empty duration')
	}
	mut sign := 1
	if sc.peek(`-`) {
		sign = -1
		sc.pos++
	} else if sc.peek(`+`) {
		sc.pos++
	}
	if !sc.peek(`P`) {
		return calendar_error(.invalid_date, 'duration must start with P: "${s}"')
	}
	sc.pos++
	mut d := CalendarDuration{}
	mut in_time := false
	mut any := false
	for sc.pos < s.len {
		if sc.peek(`T`) {
			in_time = true
			sc.pos++
			continue
		}
		value := sc.read_digits(1, 15)!
		mut frac := i64(0)
		if sc.peek(`.`) || sc.peek(`,`) {
			sc.pos++
			start := sc.pos
			mut f := i64(0)
			for sc.pos < s.len && sc.s[sc.pos] >= `0` && sc.s[sc.pos] <= `9` {
				if sc.pos - start == 9 {
					return calendar_error(.invalid_date, 'duration fraction exceeds nanosecond precision')
				}
				f = f * 10 + i64(sc.s[sc.pos] - `0`)
				sc.pos++
			}
			for _ in 0 .. 9 - (sc.pos - start) {
				f *= 10
			}
			frac = f
		}
		if sc.pos >= s.len {
			return calendar_error(.invalid_date, 'missing duration unit: "${s}"')
		}
		unit := sc.s[sc.pos]
		sc.pos++
		any = true
		match unit {
			`Y` {
				if in_time || frac != 0 {
					return calendar_error(.invalid_date, 'invalid year in duration')
				}
				d = CalendarDuration{
					...d
					years: i64(value)
				}
			}
			`M` {
				if in_time {
					if frac != 0 {
						return calendar_error(.invalid_date, 'fractional minutes are not supported')
					}
					d = CalendarDuration{
						...d
						minutes: i64(value)
					}
				} else {
					if frac != 0 {
						return calendar_error(.invalid_date, 'fractional months are not supported')
					}
					d = CalendarDuration{
						...d
						months: i64(value)
					}
				}
			}
			`W` {
				if in_time || frac != 0 {
					return calendar_error(.invalid_date, 'invalid week in duration')
				}
				d = CalendarDuration{
					...d
					weeks: i64(value)
				}
			}
			`D` {
				if in_time || frac != 0 {
					return calendar_error(.invalid_date, 'invalid day in duration')
				}
				d = CalendarDuration{
					...d
					days: i64(value)
				}
			}
			`H` {
				if !in_time || frac != 0 {
					return calendar_error(.invalid_date, 'invalid hour in duration')
				}
				d = CalendarDuration{
					...d
					hours: i64(value)
				}
			}
			`S` {
				if !in_time {
					return calendar_error(.invalid_date, 'invalid second in duration')
				}
				d = CalendarDuration{
					...d
					seconds:      i64(value)
					milliseconds: frac / 1_000_000
					microseconds: (frac % 1_000_000) / 1_000
					nanoseconds:  frac % 1_000
				}
			}
			else {
				return calendar_error(.invalid_date, 'unknown duration unit: ${unit}')
			}
		}
	}
	if !any {
		return calendar_error(.invalid_date, 'empty duration')
	}
	return if sign < 0 { d.negated() } else { d }
}
