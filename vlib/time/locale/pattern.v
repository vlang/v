module locale

import strings
import time

// PatternPart is one token of a compiled CLDR date pattern: either a run of
// literal text or a run of one field letter, such as `MMMM`.
struct PatternPart {
	literal bool
	letter  u8
	count   int
	text    string
}

// FieldContext carries everything a pattern field needs while formatting.
struct FieldContext {
	locale         Locale
	data           LocaleData
	calendar       time.CalendarKind
	numbering      string
	fields         time.DateFields
	hour           int
	minute         int
	second         int
	nanosecond     int
	offset_seconds int
}

fn is_ascii_letter(c u8) bool {
	return (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`)
}

// parse_pattern splits a CLDR pattern into literal and field parts.
// `''` inside a quoted literal is a single quote; an unclosed quote is an error.
fn parse_pattern(pattern string) ![]PatternPart {
	mut parts := []PatternPart{}
	mut literal := []u8{}
	mut quoted := false
	mut i := 0
	for i < pattern.len {
		c := pattern[i]
		if c == `'` {
			if quoted && i + 1 < pattern.len && pattern[i + 1] == `'` {
				literal << `'`
				i += 2
				continue
			}
			quoted = !quoted
			i++
			continue
		}
		if !quoted && is_ascii_letter(c) {
			if literal.len > 0 {
				parts << PatternPart{
					literal: true
					text:    literal.bytestr()
				}
				literal = []u8{}
			}
			mut count := 1
			for i + count < pattern.len && pattern[i + count] == c {
				count++
			}
			parts << PatternPart{
				letter: c
				count:  count
			}
			i += count
		} else {
			literal << c
			i++
		}
	}
	if quoted {
		return error('unterminated quote in date pattern: "${pattern}"')
	}
	if literal.len > 0 {
		parts << PatternPart{
			literal: true
			text:    literal.bytestr()
		}
	}
	return parts
}

fn is_hour_field(letter u8) bool {
	return letter == `h` || letter == `H` || letter == `K` || letter == `k`
}

fn is_day_period_field(letter u8) bool {
	return letter == `a` || letter == `b` || letter == `B`
}

// quote_pattern_literal escapes literal text so parse_pattern reads it back.
fn quote_pattern_literal(text string) string {
	mut needs_quote := false
	for c in text {
		if is_ascii_letter(c) || c == `'` {
			needs_quote = true
			break
		}
	}
	if !needs_quote {
		return text
	}
	return "'" + text.replace("'", "''") + "'"
}

fn pattern_to_string(parts []PatternPart) string {
	mut out := strings.new_builder(64)
	for part in parts {
		if part.literal {
			out.write_string(quote_pattern_literal(part.text))
		} else {
			out.write_string(part.letter.ascii_str().repeat(part.count))
		}
	}
	return out.str()
}

// apply_hour_cycle rewrites the hour field of a pattern to the given cycle.
// 12-hour cycles get a day period when the pattern has none, and 24-hour
// cycles lose their day period.
fn apply_hour_cycle(pattern string, cycle HourCycle) string {
	parts := parse_pattern(pattern) or { return pattern }
	hour_letter := match cycle {
		.h12 { `h` }
		.h23 { `H` }
		.h11 { `K` }
		.h24 { `k` }
	}
	keep_period := cycle == .h12 || cycle == .h11
	mut has_hour := false
	mut has_period := false
	mut out := []PatternPart{}
	for part in parts {
		if part.literal {
			out << part
			continue
		}
		if is_hour_field(part.letter) {
			has_hour = true
			out << PatternPart{
				letter: hour_letter
				count:  part.count
			}
			continue
		}
		if is_day_period_field(part.letter) {
			has_period = true
			if keep_period {
				out << part
			} else if out.len > 0 && out[out.len - 1].literal
				&& out[out.len - 1].text.trim_space() == '' {
				out.delete_last()
			}
			continue
		}
		out << part
	}
	if has_hour && keep_period && !has_period {
		out << PatternPart{
			literal: true
			text:    ' '
		}
		out << PatternPart{
			letter: `a`
			count:  1
		}
	}
	return pattern_to_string(out)
}

// hour_cycle_of_pattern returns the cycle named by the first hour field.
fn hour_cycle_of_pattern(pattern string) ?HourCycle {
	parts := parse_pattern(pattern) or { return none }
	for part in parts {
		if part.literal {
			continue
		}
		if part.letter == `h` {
			return HourCycle.h12
		}
		if part.letter == `H` {
			return HourCycle.h23
		}
		if part.letter == `K` {
			return HourCycle.h11
		}
		if part.letter == `k` {
			return HourCycle.h24
		}
	}
	return none
}

fn positive_mod(a int, b int) int {
	r := a % b
	if r < 0 {
		return r + b
	}
	return r
}

// numbering_digits returns the decimal digits of a numbering system.
// hebr is not a positional decimal system, so it has no digit string and
// falls back to latn.
fn numbering_digits(numbering string) string {
	return match numbering {
		'arabext' { '۰۱۲۳۴۵۶۷۸۹' }
		'arab' { '٠١٢٣٤٥٦٧٨٩' }
		'thai' { '๐๑๒๓๔๕๖๗๘๙' }
		'deva' { '०१२३४५६७८९' }
		'hanidec' { '〇一二三四五六七八九' }
		else { '0123456789' }
	}
}

// is_supported_numbering_system reports whether digits are available.
fn is_supported_numbering_system(system string) bool {
	return system in ['latn', 'arabext', 'arab', 'thai', 'deva', 'hanidec', 'hebr']
}

// localize_digits maps the ASCII digits of `text` to the digits of `numbering`.
fn localize_digits(text string, numbering string) string {
	if numbering == 'latn' {
		return text
	}
	digits := numbering_digits(numbering)
	if digits == '0123456789' {
		// hebr and unknown systems have no positional digits; keep latn.
		return text
	}
	runes := digits.runes()
	mut out := strings.new_builder(text.len + 4)
	for c in text {
		if c >= `0` && c <= `9` {
			out.write_string(runes[int(c - `0`)].str())
		} else {
			out.write_u8(c)
		}
	}
	return out.str()
}

// format_int formats an integer with at least `min_digits` digits and
// localizes its digits.
fn format_int(value int, min_digits int, numbering string) string {
	mut digits := if value < 0 { (-value).str() } else { value.str() }
	if min_digits > digits.len {
		digits = '0'.repeat(min_digits - digits.len) + digits
	}
	if value < 0 {
		digits = '-' + digits
	}
	return localize_digits(digits, numbering)
}

fn (c FieldContext) format_field(part PatternPart) string {
	return match part.letter {
		`G` { c.format_era(part.count) }
		`y` { c.format_year(part.count, false) }
		`Y` { c.format_year(part.count, true) }
		`u` { c.format_int(c.fields.year, part.count) }
		`M`, `L` { c.format_month(part.count) }
		`d` { c.format_int(c.fields.day, part.count) }
		`D` { c.format_int(c.day_of_year(), part.count) }
		`E` { c.format_weekday(part.count, false) }
		`e`, `c` { c.format_weekday(part.count, true) }
		`w` { c.format_int(c.week_of_year(), part.count) }
		`a`, `b`, `B` { c.format_day_period(part.letter, part.count) }
		`h`, `H`, `K`, `k` { c.format_hour(part.letter, part.count) }
		`m` { c.format_int(c.minute, part.count) }
		`s` { c.format_int(c.second, part.count) }
		`S` { c.format_fraction(part.count) }
		`z`, `Z`, `O`, `X`, `x` { c.format_zone(part.letter, part.count) }
		else { part.letter.ascii_str().repeat(part.count) }
	}
}

fn (c FieldContext) format_int(value int, min_digits int) string {
	return format_int(value, min_digits, c.numbering)
}

fn (c FieldContext) year_of_era() int {
	if era_year := c.fields.era_year {
		return era_year
	}
	if c.fields.year <= 0 {
		return 1 - c.fields.year
	}
	return c.fields.year
}

fn (c FieldContext) format_year(count int, week_based bool) string {
	mut year := if week_based { c.week_year() } else { c.year_of_era() }
	if count == 2 {
		year = positive_mod(year, 100)
	}
	return c.format_int(year, count)
}

fn (c FieldContext) era_id() string {
	if era := c.fields.era {
		return era
	}
	if c.fields.year <= 0 {
		return 'bce'
	}
	return 'ce'
}

fn (c FieldContext) format_era(count int) string {
	id := c.era_id()
	name := c.data.eras[id] or { EraName{} }
	text := if count >= 5 {
		name.narrow
	} else if count == 4 {
		name.wide
	} else {
		name.abbr
	}
	if text == '' {
		return id.to_upper()
	}
	return text
}

fn (c FieldContext) month_number() int {
	if c.fields.month > 0 {
		return c.fields.month
	}
	return int(c.fields.month_code.number)
}

fn (c FieldContext) format_month(count int) string {
	month := c.month_number()
	if count <= 2 {
		return c.format_int(month, if count == 2 { 2 } else { 1 })
	}
	name := month_display_name(c.data.months, c.data.months_leap, month, count,
		c.fields.month_code.leap)
	if name == '' {
		return c.format_int(month, 1)
	}
	return name
}

// month_display_name returns a month name, or '' when the data is missing.
// Leap months use leap_names when available; otherwise the caller falls back
// to a numeric month.
fn month_display_name(set NameSet, leap_names []string, month int, count int, leap bool) string {
	if leap {
		if month >= 1 && month <= leap_names.len {
			return leap_names[month - 1]
		}
		return ''
	}
	if month < 1 {
		return ''
	}
	names := if count == 4 {
		set.wide
	} else if count >= 5 {
		if set.narrow.len > 0 { set.narrow } else { set.abbr }
	} else {
		set.abbr
	}
	if month > names.len {
		return ''
	}
	return names[month - 1]
}

// weekday_index returns 0 for Sunday through 6 for Saturday, or -1 when the
// calendar cannot convert the fields.
fn (c FieldContext) weekday_index() int {
	days := c.calendar.from_date(c.fields) or { return -1 }
	return positive_mod(int(days) + 4, 7)
}

fn (c FieldContext) format_weekday(count int, local_numeric bool) string {
	weekday := c.weekday_index()
	if weekday < 0 {
		return ''
	}
	if local_numeric && count <= 2 {
		n := positive_mod(weekday - c.locale.first_day, 7) + 1
		return c.format_int(n, if count == 2 { 2 } else { 1 })
	}
	names := if count == 4 {
		c.data.weekdays.wide
	} else if count == 5 {
		if c.data.weekdays.narrow.len > 0 { c.data.weekdays.narrow } else { c.data.weekdays.abbr }
	} else {
		c.data.weekdays.abbr
	}
	if weekday >= names.len {
		return ''
	}
	return names[weekday]
}

fn flexible_day_period_key(hour int) string {
	return match hour {
		0...5 { 'night1' }
		6...11 { 'morning1' }
		12...17 { 'afternoon1' }
		18...20 { 'evening1' }
		else { 'night1' }
	}
}

fn (c FieldContext) format_day_period(letter u8, count int) string {
	mut key := if c.hour < 12 { 'am' } else { 'pm' }
	if letter == `b` {
		if c.hour == 0 && c.minute == 0 {
			key = 'midnight'
		} else if c.hour == 12 && c.minute == 0 {
			key = 'noon'
		}
	} else if letter == `B` {
		key = flexible_day_period_key(c.hour)
	}
	period := c.data.day_periods[key] or { PeriodName{} }
	mut name := period
	if name.wide == '' && name.abbr == '' && name.narrow == '' {
		fallback := if c.hour < 12 { 'am' } else { 'pm' }
		name = c.data.day_periods[fallback] or { PeriodName{} }
	}
	text := if count >= 5 {
		name.narrow
	} else if count == 4 {
		name.wide
	} else {
		name.abbr
	}
	if text == '' {
		return key
	}
	return text
}

fn (c FieldContext) format_hour(letter u8, count int) string {
	hour := match letter {
		`h` {
			h := c.hour % 12
			if h == 0 { 12 } else { h }
		}
		`H` { c.hour }
		`K` { c.hour % 12 }
		`k` {
			if c.hour == 0 { 24 } else { c.hour }
		}
		else { c.hour }
	}
	return c.format_int(hour, if count >= 2 { 2 } else { 1 })
}

fn (c FieldContext) format_fraction(count int) string {
	nanos := '${c.nanosecond:09}'
	text := if count <= 9 { nanos[0..count] } else { nanos + '0'.repeat(count - 9) }
	return localize_digits(text, c.numbering)
}

fn (c FieldContext) format_zone(letter u8, count int) string {
	offset := c.offset_seconds
	sign := if offset < 0 { '-' } else { '+' }
	abs := if offset < 0 { -offset } else { offset }
	hours := abs / 3600
	minutes := (abs % 3600) / 60
	hh := c.format_int(hours, 2)
	mm := c.format_int(minutes, 2)
	h1 := c.format_int(hours, 1)
	return match letter {
		`z` {
			if offset == 0 {
				'GMT'
			} else if count >= 4 {
				'GMT${sign}${hh}:${mm}'
			} else {
				'GMT${sign}${h1}:${mm}'
			}
		}
		`O` {
			if offset == 0 {
				'GMT'
			} else if count >= 4 {
				'GMT${sign}${hh}:${mm}'
			} else {
				'GMT${sign}${h1}'
			}
		}
		`Z` {
			if count >= 4 {
				if offset == 0 { 'GMT' } else { 'GMT${sign}${hh}:${mm}' }
			} else {
				'${sign}${hh}${mm}'
			}
		}
		`X` { c.format_iso_zone(offset, count, true) }
		`x` { c.format_iso_zone(offset, count, false) }
		else { '' }
	}
}

fn (c FieldContext) format_iso_zone(offset int, count int, use_z bool) string {
	sign := if offset < 0 { '-' } else { '+' }
	abs := if offset < 0 { -offset } else { offset }
	hours := abs / 3600
	minutes := (abs % 3600) / 60
	seconds := abs % 60
	if offset == 0 && use_z {
		return 'Z'
	}
	hh := c.format_int(hours, 2)
	mm := c.format_int(minutes, 2)
	ss := c.format_int(seconds, 2)
	return match count {
		1 {
			if minutes == 0 && seconds == 0 {
				'${sign}${c.format_int(hours, 1)}'
			} else {
				'${sign}${hh}:${mm}'
			}
		}
		2 { '${sign}${hh}${mm}' }
		3 { '${sign}${hh}:${mm}' }
		4 {
			if seconds == 0 { '${sign}${hh}${mm}' } else { '${sign}${hh}${mm}${ss}' }
		}
		else {
			if seconds == 0 { '${sign}${hh}:${mm}' } else { '${sign}${hh}:${mm}:${ss}' }
		}
	}
}

// day_of_year returns the 1-based position of the date in its calendar year.
fn (c FieldContext) day_of_year() int {
	start := c.calendar.from_date(time.DateFields{
		year:  c.fields.year
		month: 1
		day:   1
	}) or { return 1 }
	current := c.calendar.from_date(c.fields) or { return 1 }
	return int(current - start) + 1
}

// local_week returns the CLDR week number of a day of year, or 0 when the day
// belongs to the last week of the previous year.
fn local_week(day_of_year int, weekday int, first_day int, min_days int) int {
	rel := positive_mod(weekday - first_day, 7)
	rel0 := positive_mod(weekday - (day_of_year - 1) - first_day, 7)
	week1_start := if 7 - rel0 >= min_days { 1 - rel0 } else { 1 + 7 - rel0 }
	days := (day_of_year - rel) - week1_start
	if days < 0 {
		return 0
	}
	return days / 7 + 1
}

fn (c FieldContext) weeks_in_year(year int) int {
	length := c.calendar.days_in_year(year)
	if length <= 0 {
		return 52
	}
	start := c.calendar.from_date(time.DateFields{
		year:  year
		month: 1
		day:   1
	}) or { return 52 }
	jan1 := positive_mod(int(start) + 4, 7)
	dec31 := positive_mod(jan1 + length - 1, 7)
	week := local_week(length, dec31, c.locale.first_day, c.locale.min_days)
	return if week >= 53 { 53 } else { 52 }
}

fn (c FieldContext) week_of_year() int {
	weekday := c.weekday_index()
	if weekday < 0 {
		return 1
	}
	week := local_week(c.day_of_year(), weekday, c.locale.first_day, c.locale.min_days)
	if week == 0 {
		return c.weeks_in_year(c.fields.year - 1)
	}
	if week > c.weeks_in_year(c.fields.year) {
		return 1
	}
	return week
}

fn (c FieldContext) week_year() int {
	weekday := c.weekday_index()
	if weekday < 0 {
		return c.fields.year
	}
	week := local_week(c.day_of_year(), weekday, c.locale.first_day, c.locale.min_days)
	if week == 0 {
		return c.fields.year - 1
	}
	if week > c.weeks_in_year(c.fields.year) {
		return c.fields.year + 1
	}
	return c.fields.year
}
