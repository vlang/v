module time

import strings

// JSON helpers for the calendar types. They are deliberately self-contained:
// the `json2` module imports `time`, so `time` cannot import it.

fn json_quote(s string) string {
	mut out := strings.new_builder(s.len + 2)
	out.write_u8(`"`)
	for c in s {
		match c {
			`"` { out.write_string('\\"') }
			`\\` { out.write_string('\\\\') }
			`\n` { out.write_string('\\n') }
			`\r` { out.write_string('\\r') }
			`\t` { out.write_string('\\t') }
			else { out.write_u8(c) }
		}
	}
	out.write_u8(`"`)
	return out.str()
}

fn hex4(s string) !u32 {
	mut n := u32(0)
	for c in s {
		n *= 16
		if c >= `0` && c <= `9` {
			n += u32(c - `0`)
		} else if c >= `a` && c <= `f` {
			n += u32(c - `a`) + 10
		} else if c >= `A` && c <= `F` {
			n += u32(c - `A`) + 10
		} else {
			return error('invalid hex digit in \\u escape')
		}
	}
	return n
}

fn json_unquote(s string) !string {
	t := s.trim_space()
	if t.len < 2 || t[0] != `"` || t[t.len - 1] != `"` {
		return error('expected a JSON string: ${s}')
	}
	mut out := strings.new_builder(t.len)
	mut i := 1
	for i < t.len - 1 {
		c := t[i]
		if c != `\\` {
			out.write_u8(c)
			i++
			continue
		}
		i++
		if i >= t.len - 1 {
			return error('unterminated escape in JSON string')
		}
		match t[i] {
			`"` { out.write_u8(`"`) }
			`\\` { out.write_u8(`\\`) }
			`/` { out.write_u8(`/`) }
			`n` { out.write_u8(`\n`) }
			`r` { out.write_u8(`\r`) }
			`t` { out.write_u8(`\t`) }
			`u` {
				if i + 4 >= t.len {
					return error('short \\u escape in JSON string')
				}
				code := hex4(t[i + 1..i + 5])!
				out.write_string(rune(code).str())
				i += 4
			}
			else {
				return error('unsupported escape in JSON string')
			}
		}
		i++
	}
	return out.str()
}

// to_json returns a JSON string of the RFC 9557 form.
pub fn (d PlainDate) to_json() string {
	return json_quote(d.to_string())
}

// to_json returns a JSON string of the ISO time.
pub fn (t PlainTime) to_json() string {
	return json_quote(t.to_string())
}

// to_json returns a JSON string of the RFC 9557 form.
pub fn (dt PlainDateTime) to_json() string {
	return json_quote(dt.to_string())
}

// to_json returns YYYY-MM for ISO or the annotated reference date for other calendars.
pub fn (ym PlainYearMonth) to_json() string {
	if ym.calendar != .iso8601 {
		return PlainDate{
			iso_days: ym.reference
			calendar: ym.calendar
		}.to_json()
	}
	return json_quote(ym.to_string())
}

// to_json returns MM-DD for ISO or the annotated reference date for other calendars.
// ISO omits the reference year, so a round trip can change equality.
pub fn (md PlainMonthDay) to_json() string {
	if md.calendar != .iso8601 {
		return PlainDate{
			iso_days: md.reference
			calendar: md.calendar
		}.to_json()
	}
	return json_quote(md.to_string())
}

// to_json returns a JSON string of the UTC instant.
pub fn (i Instant) to_json() string {
	return json_quote(i.to_string())
}

// to_json returns a JSON string of the RFC 9557 form.
pub fn (z ZonedDateTime) to_json() !string {
	return json_quote(z.to_string()!)
}

// to_json returns a JSON string of the ISO duration.
pub fn (d CalendarDuration) to_json() string {
	return json_quote(d.str())
}

// plain_date_from_json_string reads a JSON string produced by to_json.
pub fn plain_date_from_json_string(s string) !PlainDate {
	return parse_plain_date(json_unquote(s)!)
}

// plain_time_from_json_string reads a JSON string produced by to_json.
pub fn plain_time_from_json_string(s string) !PlainTime {
	return parse_plain_time(json_unquote(s)!)
}

// plain_date_time_from_json_string reads a JSON string produced by to_json.
pub fn plain_date_time_from_json_string(s string) !PlainDateTime {
	return parse_plain_date_time(json_unquote(s)!)
}

// plain_year_month_from_json_string reads a JSON string produced by to_json.
pub fn plain_year_month_from_json_string(s string) !PlainYearMonth {
	value := json_unquote(s)!
	iso := value.trim_string_right('[u-ca=iso8601]')
	if (iso.len == 7 && iso[4] == `-`) || (iso.len == 10 && iso[7] == `-`
		&& iso[0] in [`+`, `-`]) {
		ext := parse_iso_extended(iso + '-01')!
		return plain_year_month(ext.date, .iso8601)
	}
	return (parse_plain_date(value)!).to_plain_year_month()
}

// plain_month_day_from_json_string reads a JSON string produced by to_json.
// Compact ISO values use the first valid reference year starting in 1970.
pub fn plain_month_day_from_json_string(s string) !PlainMonthDay {
	value := json_unquote(s)!
	iso := value.trim_string_right('[u-ca=iso8601]')
	if iso.len == 5 && iso[2] == `-` {
		// A zero year lets plain_month_day choose a valid reference year.
		ext := parse_iso_extended('0000-' + iso)!
		return plain_month_day(ext.date, .iso8601)
	}
	return (parse_plain_date(value)!).to_plain_month_day()
}

// instant_from_json_string reads a JSON string produced by to_json.
pub fn instant_from_json_string(s string) !Instant {
	return parse_instant(json_unquote(s)!)
}

// zoned_date_time_from_json_string reads a JSON string produced by to_json.
pub fn zoned_date_time_from_json_string(s string) !ZonedDateTime {
	return parse_zoned_date_time(json_unquote(s)!)
}

// calendar_duration_from_json_string reads a JSON string produced by to_json.
pub fn calendar_duration_from_json_string(s string) !CalendarDuration {
	return parse_calendar_duration(json_unquote(s)!)
}
