// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module time

import strconv

const date_format_buffer = [u8(`0`), `0`, `0`, `0`, `-`, `0`, `0`, `-`, `0`, `0`]!
const time_format_buffer = [u8(`0`), `0`, `:`, `0`, `0`, `:`, `0`, `0`]!

fn validate_time_bounds(hour int, minute int, second int, nanosecond int) ! {
	if hour < 0 || hour > 23 {
		return error('invalid hour: ${hour}')
	}
	if minute < 0 || minute > 59 {
		return error('invalid minute: ${minute}')
	}
	if second < 0 || second > 59 {
		return error('invalid second: ${second}')
	}
	if nanosecond < 0 || nanosecond > 1_000_000_000 {
		return error('invalid nanosecond: ${nanosecond}')
	}
}

fn check_and_extract_time(s string) !(int, int, int, int) {
	mut hour_ := 0
	mut minute_ := 0
	mut second_ := 0
	mut nanosecond_ := 0

	// Check if the string start in the format "HH:MM:SS"
	for i := 0; i < time_format_buffer.len; i++ {
		if time_format_buffer[i] == u8(`0`) {
			if s[i] < u8(`0`) || s[i] > u8(`9`) {
				return error('`HH:MM:SS` match error: expected digit, not `${s[i]}` in position ${i}')
			} else {
				if i < 2 {
					hour_ = hour_ * 10 + (s[i] - u8(`0`))
				} else if i < 5 {
					minute_ = minute_ * 10 + (s[i] - u8(`0`))
				} else {
					second_ = second_ * 10 + (s[i] - u8(`0`))
				}
			}
		} else if time_format_buffer[i] != s[i] {
			return error('time separator error: expected `:`, not `${[s[i]].bytestr()}` in position ${i}')
		}
	}

	if s.len == time_format_buffer.len + 1 {
		if s[time_format_buffer.len] !in [u8(`Z`), `z`] {
			return error('timezone error: expected "Z" or "z" at the end of the string')
		}
		validate_time_bounds(hour_, minute_, second_, nanosecond_)!
		return hour_, minute_, second_, nanosecond_
	}

	if s.len < time_format_buffer.len + 1 {
		return error('datetime string is too short')
	}

	if s[time_format_buffer.len] == u8(`.`) {
		// Check if the string contains the nanoseconds part after the time part
		if s.len < time_format_buffer.len + 1 {
			return error('datetime string is too short')
		}
		// Check if the string start in the format ".NNNNNNNNN"
		mut nanosecond_digits := 0
		for i := time_format_buffer.len + 1; i < s.len; i++ {
			if s[i] < u8(`0`) || s[i] > u8(`9`) {
				if s[i] in [u8(`Z`), `z`] {
					if i != s.len - 1 {
						return error('timezone error: "Z" or "z" can only be at the end of the string')
					}
					break
				} else if s[i] in [u8(`+`), `-`] {
					break
				}
				return error('nanoseconds error: expected digit, not `${s[i]}` in position ${i}')
			}
			if !(i >= time_format_buffer.len + 1 + 9) {
				// nanoseconds limit is 9 digits
				nanosecond_ = nanosecond_ * 10 + (s[i] - u8(`0`))
				nanosecond_digits++
			}
		}
		if nanosecond_digits < 9 {
			for i := 0; i < 9 - nanosecond_digits; i++ {
				nanosecond_ *= 10
			}
		}
	}
	validate_time_bounds(hour_, minute_, second_, nanosecond_)!
	return hour_, minute_, second_, nanosecond_
}

fn check_and_extract_date(s string) !(int, int, int) {
	mut year := 0
	mut month := 0
	mut day := 0
	// Check if the string start in the format "YYYY-MM-DD"
	for i := 0; i < date_format_buffer.len; i++ {
		if date_format_buffer[i] == u8(`0`) {
			if s[i] < u8(`0`) || s[i] > u8(`9`) {
				return error('`YYYY-MM-DD` match error: expected digit, not `${s[i]}` in position ${i}')
			} else {
				if i < 4 {
					year = year * 10 + (s[i] - u8(`0`))
				} else if i < 7 {
					month = month * 10 + (s[i] - u8(`0`))
				} else {
					day = day * 10 + (s[i] - u8(`0`))
				}
			}
		} else if date_format_buffer[i] != s[i] {
			return error('date separator error:expected "${date_format_buffer[i]}", not `${s[i]}` in position ${i}')
		}
	}
	if month < 1 || month > 12 {
		return error('date error: invalid month ${month}')
	}
	if day < 1 || day > 31 {
		return error('date error: invalid day ${day}')
	}
	return year, month, day
}

// Convert header string formatted as RFC 2616 to Time.
pub fn parse_http_header_string(s string) !Time {
	return parse_rfc2616(s)
}

// parse_rfc2616 parses an HTTP date in one of three formats.
// Wed, 06 Nov 2024 08:49:37 GMT  ; RFC 822, updated by RFC 1123
// Wednesday, 06-Nov-24 08:49:37 GMT ; RFC 850, obsoleted by RFC 1036
// Wed Nov 6 08:49:37 2024       ; ANSI C's asctime() format
// A two-digit year selects the latest matching timestamp at most 50 years
// ahead of the current UTC time (RFC 9110, section 5.6.7).
pub fn parse_rfc2616(s string) !Time {
	if s == '' {
		return error_invalid_time(0, 'datetime string is empty')
	}

	// Remove or Replace unwanted tokens.
	rmv := ['GMT', '', 'Monday', '', 'Tuesday', '', 'Wednesday', '', 'Thursday', '', 'Friday',
		'', 'Saturday', '', 'Sunday', '', 'Mon', '', 'Tue', '', 'Wed', '', 'Thu', '', 'Fri', '',
		'Sat', '', 'Sun', '', '-', ' ', ',', '']

	mut f := s.replace_each(rmv)
	f = remove_consecutive_spaces(f)

	if r := parse_format(f, 'DD MMM YYYY HH:mm:ss') {
		return r
	}

	if f.len == 'DD MMM YY HH:mm:ss'.len {
		// Parse in 2000..2099 so that 29 Feb 00 can be validated after
		// choosing the century, independently of the local time zone.
		if r := parse_format(f[..7] + '20' + f[7..], 'DD MMM YYYY HH:mm:ss') {
			return rfc850_date(r, utc())
		}
	}
	if r := parse_format(f, 'MMM D HH:mm:ss YYYY') {
		return r
	}
	return error('unable to parse date: "${f}"')
}

fn rfc850_date(parsed Time, current Time) !Time {
	limit := current.year + 50
	mut year := limit / 100 * 100 + parsed.year % 100
	if year == limit {
		// Compare month, day and clock time in a common leap year. Clear
		// the cached Unix seconds so the updated years take effect.
		date := Time{ ...parsed, year: 2000, unix: 0 }
		cutoff := Time{ ...current, year: 2000, unix: 0 }
		if date > cutoff {
			year -= 100
		}
	} else if year > limit {
		year -= 100
	}
	return new_checked(Time{ ...parsed, year: year, unix: 0 })
}

// Remove consecutive spaces, only keep one.
fn remove_consecutive_spaces(s string) string {
	mut t := s.trim_space()
	mut r := ''
	mut sp := false

	for c in t {
		if c == u8(` `) {
			if !sp {
				r += ' '
				sp = true
			}
		} else {
			r += c.ascii_str()
			sp = false
		}
	}
	return r
}

// fixed_offset_time returns `wall`, whose calendar fields are the wall clock at
// `offset` seconds east of UTC, as a Time in a fixed-offset location (a single
// unnamed zone, like Go's `time.FixedZone("", offset)`). The calendar fields stay
// as written, `zone()` reports `offset`, and `unix()` is the absolute instant.
// `wall` must come from `new`, so its `unix` holds the fields read as UTC.
fn fixed_offset_time(wall Time, offset int) Time {
	return Time{
		...wall
		loc:  &Location{
			zones: [Zone{
				offset: offset
			}]
		}
		unix: wall.unix - i64(offset)
	}
}

// parse_rfc3339 returns the time from a date string in RFC 3339 datetime format.
// The date must use YYYY-MM-DD. A fractional part requires at least one digit after the dot.
// The zone must be `Z`, `z`, `+hh:mm` or `-hh:mm`.
// Numeric offsets must have hours in 00..23 and minutes in 00..59.
// A `Z`, `z`, `+00:00` or `-00:00` suffix returns a UTC time. Any other numeric offset
// is kept: the result has the calendar fields as written, in a fixed-offset
// location whose `zone()` reports that offset, while `unix()` and the
// `format_rfc3339*()` methods give the same absolute (UTC) instant.
// For example, `2024-07-15T18:30:45-05:00` gives hour 18, `zone()!.offset == -18000`,
// and `format_rfc3339()` returns `2024-07-15T23:30:45.000Z`.
// See also https://ijmacd.github.io/rfc3339-iso8601/ for a visual reference of
// the differences between ISO-8601 and RFC 3339.
pub fn parse_rfc3339(s string) !Time {
	if s == '' {
		return error_invalid_time(0, 'datetime string is empty')
	}

	if s.len < time_format_buffer.len {
		return error('string is too short to parse')
	}

	mut year, mut month, mut day := 0, 0, 0
	mut hour_, mut minute_, mut second_, mut nanosecond_ := 0, 0, 0, 0

	is_time := if s.len >= time_format_buffer.len {
		s[2] == u8(`:`) && s[5] == u8(`:`)
	} else {
		false
	}
	if is_time {
		return error('missing date part of RFC 3339')
	}

	is_date := if s.len >= date_format_buffer.len {
		s[4] == u8(`-`) && s[7] == u8(`-`)
	} else {
		false
	}

	if !is_date {
		return error('invalid date part of RFC 3339: expected YYYY-MM-DD')
	}
	year, month, day = check_and_extract_date(s)!
	if s.len <= date_format_buffer.len {
		return error('date-time too short to parse')
	}
	if s[10] !in [u8(`T`), `t`, ` `] {
		return error('invalid date-time separator:${s[10].ascii_str()}')
	}

	is_datetime := if s.len >= date_format_buffer.len + 1 + time_format_buffer.len + 1 {
		is_date
	} else {
		false
	}
	if is_datetime {
		// year, month, day := check_and_extract_date(s)!
		hour_, minute_, second_, nanosecond_ =
			check_and_extract_time(s[date_format_buffer.len + 1..])!
	}

	mut timezone_start_position := 0

	if is_datetime || is_time {
		timezone_start_position = date_format_buffer.len + 1 + time_format_buffer.len
		if s[timezone_start_position] == u8(`.`) {
			timezone_start_position++

			for s[timezone_start_position] !in [u8(`Z`), `z`, `+`, `-`] {
				timezone_start_position++
				if timezone_start_position == s.len {
					return error('timezone error: expected "Z" or "z" or "+" or "-" in position ${timezone_start_position}, not "${[
						s[s.len - 1],
					].bytestr()}"')
				}
			}
			if timezone_start_position == date_format_buffer.len + 1 + time_format_buffer.len + 1 {
				return error('nanoseconds error: expected at least one digit after "."')
			}
		}
		if !is_rfc3339_offset(s[timezone_start_position..]) {
			return error('timezone error: expected "Z", "z", "+hh:mm" or "-hh:mm", not "${s[timezone_start_position..]}"')
		}
	}

	pos := date_format_buffer.len + time_format_buffer.len + 1
	if pos >= s.len {
		return error('timezone error: datetime string is too short')
	}
	if s[date_format_buffer.len + time_format_buffer.len + 1] !in [u8(`Z`), `z`, `+`, `-`, `.`] {
		// RFC 3339 needs a timezone
		return error('timezone error: expected "Z" or "z" or "+" or "-" in position ${date_format_buffer.len + time_format_buffer.len + 1}, not "${[
			s[date_format_buffer.len + time_format_buffer.len + 1],
		].bytestr()}"')
	} else {
		if s[s.len - 1] in [u8(`Z`), `z`] {
			return new_checked(Time{
				year:       year
				month:      month
				day:        day
				hour:       hour_
				minute:     minute_
				second:     second_
				nanosecond: nanosecond_
				is_local:   false
			})
		} else {
			// Check if the string contains the timezone part after the time part +00:00
			if s.len < date_format_buffer.len + 1 + time_format_buffer.len + 6 {
				return error('datetime string is too short')
			}
			if s[s.len - 3] != u8(`:`) {
				return error('timezone separator error: expected ":", not `${[
					s[date_format_buffer.len + time_format_buffer.len + 3],
				].bytestr()}` in position ${date_format_buffer.len + time_format_buffer.len + 3}')
			}

			// Check if it is UTC time
			if unsafe { vmemcmp(s.str + s.len - 5, c'00:00', 5) == 0 } {
				return new_checked(Time{
					year:       year
					month:      month
					day:        day
					hour:       hour_
					minute:     minute_
					second:     second_
					nanosecond: nanosecond_
					is_local:   false
				})
			}

			is_negative := s[s.len - 6] == u8(`-`)

			// Keep the wall clock as written, and record the offset in a fixed zone
			mut offset_in_minutes := 0
			mut offset_in_hours := 0
			// offset hours
			for i := 0; i < 2; i++ {
				offset_in_hours = offset_in_hours * 10 + (s[s.len - 5 + i] - u8(`0`))
			}

			// offset minutes
			for i := 0; i < 2; i++ {
				offset_in_minutes = offset_in_minutes * 10 + (s[s.len - 2 + i] - u8(`0`))
			}

			validate_timezone_offset(offset_in_hours, offset_in_minutes)!
			offset_in_minutes += offset_in_hours * 60

			if is_negative {
				offset_in_minutes *= -1
			}

			wall_time := new_checked(Time{
				year:       year
				month:      month
				day:        day
				hour:       hour_
				minute:     minute_
				second:     second_
				nanosecond: nanosecond_
				is_local:   false
			})!

			return fixed_offset_time(wall_time, offset_in_minutes * seconds_per_minute)
		}
	}

	return error_invalid_time(9, 'malformed date')
}

// is_rfc3339_offset reports whether `s` is exactly `Z`, `z`, `+hh:mm` or `-hh:mm`.
fn is_rfc3339_offset(s string) bool {
	if s.len == 1 {
		return s[0] in [u8(`Z`), `z`]
	}
	return s.len == 6 && s[0] in [u8(`+`), `-`] && s[1].is_digit() && s[2].is_digit()
		&& s[3] == `:` && s[4].is_digit() && s[5].is_digit()
}

// parse returns the time from a date string in "YYYY-MM-DD HH:mm:ss" format.
pub fn parse(s string) !Time {
	if s == '' {
		return error_invalid_time(0, 'datetime string is empty')
	}
	pos := s.index(' ') or {
		return error_invalid_time(1, 'string has no space between date and time')
	}
	symd := s[..pos]
	ymd := symd.split('-')
	if ymd.len != 3 {
		return error_invalid_time(2, 'date must be in the form of y-m-d')
	}
	shms := s[pos..]
	hms := shms.split(':')
	if hms.len != 3 {
		return error_invalid_time(9, 'time must be in the form of H:i:s')
	}
	hour_ := hms[0][1..]
	minute_ := hms[1]
	second_ := hms[2]

	iyear := strconv.atoi(ymd[0]) or {
		return error_invalid_time(0, 'invalid year format: ${ymd[0]}')
	}
	imonth := strconv.atoi(ymd[1]) or {
		return error_invalid_time(0, 'invalid month format: ${ymd[1]}')
	}
	iday := strconv.atoi(ymd[2]) or {
		return error_invalid_time(0, 'invalid day format: ${ymd[2]}')
	}
	ihour := strconv.atoi(hour_) or {
		return error_invalid_time(0, 'invalid hour format: ${hour_}')
	}
	iminute := strconv.atoi(minute_) or {
		return error_invalid_time(0, 'invalid minute format: ${minute_}')
	}
	isecond := strconv.atoi(second_) or {
		return error_invalid_time(0, 'invalid second format: ${second_}')
	}

	// eprintln('>> iyear: ${iyear} | imonth: ${imonth} | iday: ${iday} | ihour: ${ihour} | iminute: ${iminute} | isecond: ${isecond}')
	if iyear > 9999 || iyear < -9999 {
		return error_invalid_time(3, 'year must be between -10000 and 10000')
	}
	if imonth > 12 || imonth < 1 {
		return error_invalid_time(4, 'month must be between 1 and 12')
	}
	if iday > 31 || iday < 1 {
		return error_invalid_time(5, 'day must be between 1 and 31')
	}
	if ihour > 23 || ihour < 0 {
		return error_invalid_time(6, 'hours must be between 0 and 24')
	}
	if iminute > 59 || iminute < 0 {
		return error_invalid_time(7, 'minutes must be between 0 and 60')
	}
	if isecond > 59 || isecond < 0 {
		return error_invalid_time(8, 'seconds must be between 0 and 60')
	}
	res := new_checked(Time{
		year:   iyear
		month:  imonth
		day:    iday
		hour:   ihour
		minute: iminute
		second: isecond
	})!
	return res
}

// parse_format parses the string `s`, as a custom `format`, containing the following specifiers:
// The format must cover the entire input; trailing text, including whitespace, is rejected.
//
// |Category| Format | Description |
// |:-----  | :----- | :---------- |
// |Year    | YYYY   | 4 digit year, 0000..9999 |
// |        | YY     | 2 digit year, 00..99 |
// |Month   | M      | month, 1..12 |
// |        | MM     | month, 2 digits, 01..12 |
// |        | MMM    | month, three letters, Jan..Dec |
// |        | MMMM   | name of month |
// |Day     | D      | day of the month, 1..31 |
// |        | DD     | day of the month, 01..31 |
// |        | d      | day of week, 0..6 |
// |        | c      | day of week, 1..7 |
// |        | dd     | day of week, Su..Sa |
// |        | ddd    | day of week, Sun..Sat |
// |        | dddd   | day of week, Sunday..Saturday |
// |Hour    | H      | hour, 0..23 |
// |        | HH     | hour, 00..23 |
// |        | h      | hour, 0..23 |
// |        | hh     | hour, 0..23 |
// |        | k      | hour, 0..23 |
// |        | kk     | hour, 0..23 |
// |Minute  | m      | minute, 0..59 |
// |        | mm     | minute, 0..59 |
// |Second  | s      | second, 0..59 |
// |        | ss     | second, 0..59 |
// |AM/PM   | A      | AM or PM; hour must be 1..12 |
// |        | a      | am or pm; hour must be 1..12 |
// Unpadded clock tokens H, h, k, m and s accept one or two digits; their doubled forms
// require exactly two digits. Leading zeros are accepted for clock tokens.
pub fn parse_format(s string, format string) !Time {
	if s == '' {
		return error_invalid_time(0, 'datetime string is empty')
	}
	mut p := DateTimeParser{
		datetime: s
		format:   format
	}
	return p.parse()
}

// parse_iso8601 parses an ISO 8601 date with an optional time and fractional seconds.
// Times without a zone are local. Numeric offsets accept ±HH or ±HH:MM,
// with hours in 00..23 and minutes in 00..59.
// A `Z` or zero offset returns a UTC time. Any other offset is kept, as in
// `parse_rfc3339`: the calendar fields stay as written, `zone()` reports the offset,
// and `unix()` is the absolute instant.
// See https://en.wikipedia.org/wiki/ISO_8601 .
// Remarks: not all of ISO 8601 is supported; checks and support for leapseconds should be added.
pub fn parse_iso8601(s string) !Time {
	if s == '' {
		return error_invalid_time(0, 'datetime string is empty')
	}
	t_i := s.index_('T')
	parts := if t_i != -1 { [s[..t_i], s[t_i + 1..]] } else { s.split(' ') }
	if !(parts.len == 1 || parts.len == 2) {
		return error_invalid_time(12, 'malformed date')
	}
	year, month, day := parse_iso8601_date(parts[0])!
	mut hour_, mut minute_, mut second_, mut nanosecond_, mut unix_offset, mut is_local_time := 0, 0, 0, 0, i64(0), true
	if parts.len == 2 {
		hour_, minute_, second_, _, nanosecond_, unix_offset, is_local_time =
			parse_iso8601_time(parts[1])!
	}
	t := new_checked(
		year:       year
		month:      month
		day:        day
		hour:       hour_
		minute:     minute_
		second:     second_
		nanosecond: nanosecond_
	)!
	if is_local_time {
		return t // Time already local time
	}
	if unix_offset != 0 {
		// `unix_offset` is the correction to UTC, i.e. minus the offset east of UTC
		return fixed_offset_time(t, int(-unix_offset))
	}
	return unix_nanosecond(t.unix, t.nanosecond)
}

// parse_rfc2822 returns the time from a date string in the RFC 5322 format
// (formerly RFC 2822), such as `Sun, 01 Nov 2026 12:00:00 +0100`, used by mail
// headers. The day of the week is optional, but must match the date when present.
// The seconds are optional, day and month names are case-insensitive, and the
// year is 1900 or later; a two- or three-digit year is read as RFC 5322 section
// 4.3 describes. Leap seconds (`:60`) are not supported. The zone is a numeric
// offset (`+hhmm` or `-hhmm`) or one of the obsolete names: `UT`, `GMT`, the US
// zones (`EST`, `EDT`, `CST`, `CDT`, `MST`, `MDT`, `PST`, `PDT`), and the military
// letters, read as `-0000`. Trailing comments such as `(CET)` are ignored;
// comments elsewhere are not supported. For compatibility, a missing zone is
// read as UTC, and a day name without its comma is accepted.
// As with `parse_rfc3339`, a non-zero offset is kept: the result has the calendar
// fields as written, `zone()` reports the offset, and `unix()` is the absolute
// instant. For example, `Sun, 01 Nov 2026 12:00:00 +0100` gives hour 12, and the
// same `unix()` as `Sun, 01 Nov 2026 11:00:00 +0000`.
pub fn parse_rfc2822(s string) !Time {
	if s == '' {
		return error_invalid_time(0, 'datetime string is empty')
	}
	mut weekday := ''
	mut rest := s
	if comma := s.index(',') {
		name := s[..comma].trim_space()
		if name.len > 0 && name.bytes().all(it.is_letter()) {
			weekday = name
			rest = s[comma + 1..]
		}
	}
	rest = strip_rfc2822_comments(rest) or {
		return error_invalid_time(11, 'unbalanced comment')
	}
	mut fields := rest.fields()
	if weekday == '' && fields.len > 0 && fields[0].len > 0 && fields[0][0].is_letter() {
		// A day name without its comma, as some producers write it.
		weekday = fields[0]
		fields = fields[1..].clone()
	}
	if fields.len < 4 {
		return error_invalid_time(1, 'datetime string must have a day, a month, a year and a time')
	}
	if fields.len > 5 {
		return error_invalid_time(11, 'unexpected text after the time zone')
	}
	day := rfc2822_number(fields[0], 1, 2) or {
		return error_invalid_time(5, 'invalid day: ${fields[0]}')
	}
	if day < 1 {
		// `new_checked` reads a day 0 as 1.
		return error_invalid_time(5, 'invalid day: ${fields[0]}')
	}
	month := rfc2822_name_index(months_string, fields[1]) or {
		return error_invalid_time(2, 'invalid month format')
	}
	mut year := rfc2822_number(fields[2], 2, 9) or {
		return error_invalid_time(3, 'invalid year: ${fields[2]}')
	}
	if fields[2].len == 2 {
		year += if year < 50 { 2000 } else { 1900 }
	} else if fields[2].len == 3 {
		year += 1900
	} else if year < 1900 {
		return error_invalid_time(3, 'the year must be 1900 or later')
	}
	hms := fields[3].split(':')
	if hms.len !in [2, 3] {
		return error_invalid_time(9, 'time must be in the form of hh:mm or hh:mm:ss')
	}
	mut hms_values := [0, 0, 0]
	for i, part in hms {
		hms_values[i] = rfc2822_number(part, 2, 2) or {
			return error_invalid_time(9, 'time must be in the form of hh:mm or hh:mm:ss')
		}
	}
	validate_time_bounds(hms_values[0], hms_values[1], hms_values[2], 0) or {
		return error_invalid_time(6, err.msg())
	}
	mut zone_offset := 0
	if fields.len > 4 {
		zone_offset = rfc2822_zone_offset(fields[4]) or {
			return error_invalid_time(10, 'invalid time zone: ${fields[4]}')
		}
	}
	wall := new_checked(Time{
		year:     year
		month:    month + 1
		day:      day
		hour:     hms_values[0]
		minute:   hms_values[1]
		second:   hms_values[2]
		is_local: false
	})!
	if weekday != '' {
		wday := rfc2822_name_index(days_string, weekday) or {
			return error_invalid_time(12, 'invalid day of the week: ${weekday}')
		}
		if wday + 1 != wall.day_of_week() {
			return error_invalid_time(12, 'the day of the week does not match the date')
		}
	}
	if zone_offset == 0 {
		return wall
	}
	return fixed_offset_time(wall, zone_offset)
}

// strip_rfc2822_comments removes the comments at the end of `s`, such as `(CET)`,
// which may be nested and may contain parentheses escaped with a backslash. It
// returns `none` when a `)` has no matching `(`.
fn strip_rfc2822_comments(s string) ?string {
	mut t := s.trim_space()
	for t.ends_with(')') && !rfc2822_is_escaped(t, t.len - 1) {
		mut depth := 0
		mut i := t.len - 1
		for ; i >= 0; i-- {
			if t[i] !in [`(`, `)`] || rfc2822_is_escaped(t, i) {
				continue
			}
			if t[i] == `)` {
				depth++
			} else {
				depth--
				if depth == 0 {
					break
				}
			}
		}
		if i < 0 {
			return none
		}
		t = t[..i].trim_space()
	}
	return t
}

// rfc2822_is_escaped reports whether `s[i]` is escaped by a backslash: a quoted-pair
// of RFC 5322 section 3.2.1, preceded by an odd number of backslashes.
fn rfc2822_is_escaped(s string, i int) bool {
	mut backslashes := 0
	for j := i - 1; j >= 0 && s[j] == `\\`; j-- {
		backslashes++
	}
	return backslashes % 2 == 1
}

// rfc2822_number parses `s` as a decimal number of `min_digits` to `max_digits` digits.
fn rfc2822_number(s string, min_digits int, max_digits int) ?int {
	if s.len < min_digits || s.len > max_digits {
		return none
	}
	mut n := 0
	for c in s {
		if !c.is_digit() {
			return none
		}
		n = n * 10 + int(c - `0`)
	}
	return n
}

// rfc2822_name_index returns the 0-based index of the three-letter name `name`
// in `names` (such as `months_string`), ignoring case.
fn rfc2822_name_index(names string, name string) ?int {
	if name.len != 3 {
		return none
	}
	for i := 0; i < names.len; i += 3 {
		if names[i..i + 3].to_lower() == name.to_lower() {
			return i / 3
		}
	}
	return none
}

// rfc2822_zone_offset returns the offset in seconds east of UTC of an RFC 5322 zone.
fn rfc2822_zone_offset(zone string) ?int {
	if zone.len == 5 && zone[0] in [`+`, `-`] {
		hours := rfc2822_number(zone[1..3], 2, 2)?
		minutes := rfc2822_number(zone[3..], 2, 2)?
		if minutes > 59 {
			return none
		}
		offset_seconds := (hours * 60 + minutes) * seconds_per_minute
		return if zone[0] == `-` { -offset_seconds } else { offset_seconds }
	}
	hours := match zone.to_upper() {
		'UT', 'GMT' { 0 }
		'EDT' { -4 }
		'EST', 'CDT' { -5 }
		'CST', 'MDT' { -6 }
		'MST', 'PDT' { -7 }
		'PST' { -8 }
		else {
			// RFC 5322 section 4.3: military zones are read as -0000, since
			// their sign was defined backwards in RFC 822.
			if zone.len == 1 && zone[0].is_letter() && zone.to_upper() != 'J' {
				0
			} else {
				return none
			}
		}
	}
	return hours * seconds_per_hour
}

// ----- iso8601 -----
fn parse_iso8601_date(s string) !(int, int, int) {
	year, month, day, dummy := 0, 0, 0, u8(0)
	count := unsafe { C.sscanf(&char(s.str), c'%4d-%2d-%2d%c', &year, &month, &day, &dummy) }
	if count != 3 {
		return error_invalid_time(10, 'datetime string must have 3 components, but has ${count}')
	}
	if year > 9999 {
		return error_invalid_time(13, 'year must be smaller than 10000')
	}
	if month < 1 || month > 12 {
		return error_invalid_time(14, 'month must be between 1 and 12')
	}
	if day < 1 || day > 31 {
		return error_invalid_time(15, 'day must be between 1 and 31')
	}
	return year, month, day
}

fn parse_iso8601_time(input string) !(int, int, int, int, int, i64, bool) {
	// The scanner reads at most nine fractional digits before the zone.
	mut s := input
	if dot := input.index('.') {
		start := dot + 10
		mut end := dot + 1
		for end < input.len && input[end].is_digit() {
			end++
		}
		if end > start {
			s = input[..start] + input[end..]
		}
	}
	hour_ := 0
	minute_ := 0
	second_ := 0
	mut microsecond_ := 0
	mut nanosecond_ := 0
	plus_min_z := `a`
	offset_hour := 0
	offset_minute := 0
	mut count := 0
	count = unsafe {
		C.sscanf(&char(s.str), c'%2d:%2d:%2d.%9d%c', &hour_, &minute_, &second_, &nanosecond_,
			&char(&plus_min_z))
	}
	if count == 5 && plus_min_z == `Z` {
		nanosecond_ = iso8601_fraction_nanoseconds(s, nanosecond_)
		microsecond_ = nanosecond_ / 1000
	} else {
		count = unsafe {
			C.sscanf(&char(s.str), c'%2d:%2d:%2d.%9d%c%2d:%2d', &hour_, &minute_, &second_,
				&microsecond_, &char(&plus_min_z), &offset_hour, &offset_minute)
		}
		// Missread microsecond ([Sec Hour Minute].len == 3 < 4)
		if count < 4 {
			count = unsafe {
				C.sscanf(&char(s.str), c'%2d:%2d:%2d%c%2d:%2d', &hour_, &minute_, &second_,
					&char(&plus_min_z), &offset_hour, &offset_minute)
			}
			count++ // Increment count because skipped microsecond
		}
		if count < 4 {
			return error_invalid_time(10, 'malformed date')
		}
		nanosecond_ = iso8601_fraction_nanoseconds(s, microsecond_)
		microsecond_ = nanosecond_ / 1000
	}
	is_local_time := plus_min_z == `a` && count == 4
	is_utc := plus_min_z == `Z` && count == 5 && s.index_u8(`Z`) == s.len - 1
	full_offset := count == 7 && s.len >= 6 && s.index_any('+-') == s.len - 6
		&& s[s.len - 5].is_digit() && s[s.len - 4].is_digit() && s[s.len - 3] == `:`
		&& s[s.len - 2].is_digit() && s[s.len - 1].is_digit()
	// sscanf also reports six fields for a partial or malformed offset.
	short_offset := count == 6 && s.len >= 11 && s.index_any('+-') == s.len - 3
		&& s[s.len - 2].is_digit() && s[s.len - 1].is_digit()
	if !(full_offset || short_offset || is_local_time || is_utc) {
		return error_invalid_time(11, 'malformed date')
	}
	if plus_min_z != `+` && plus_min_z != `-` && !is_utc && !is_local_time {
		return error_invalid_time(12, 'missing timezone')
	}
	validate_timezone_offset(offset_hour, offset_minute)!
	mut unix_offset := 0
	if offset_hour > 0 {
		unix_offset += 3600 * offset_hour
	}
	if offset_minute > 0 {
		unix_offset += 60 * offset_minute
	}
	if plus_min_z == `+` {
		unix_offset *= -1
	}
	// eprintln('parse_iso8601_time s: ${s} | hour_: ${hour_} | minute_: ${minute_} | second_: ${second_} | microsecond_: ${microsecond_} | nanosecond_: ${nanosecond_} | unix_offset: ${unix_offset} | is_local: ${is_local_time}')
	return hour_, minute_, second_, microsecond_, nanosecond_, unix_offset, is_local_time
}

// iso8601_fraction_nanoseconds scales `fraction`, the value of the digits after
// the `.` in `s`, to nanoseconds by the number of those digits.
fn iso8601_fraction_nanoseconds(s string, fraction int) int {
	mut fraction_ns := fraction
	mut ndigits := 0
	if mut pos := s.index('.') {
		pos++
		for ; pos < s.len && s[pos].is_digit(); pos++ {
			ndigits++
		}
	}
	for ndigits < 9 {
		fraction_ns *= 10
		ndigits++
	}
	return fraction_ns
}

fn validate_timezone_offset(hours int, minutes int) ! {
	if hours < 0 || hours > 23 {
		return error_invalid_time(16, 'offset hour must be between 0 and 23')
	}
	if minutes < 0 || minutes > 59 {
		return error_invalid_time(17, 'offset minute must be between 0 and 59')
	}
}
