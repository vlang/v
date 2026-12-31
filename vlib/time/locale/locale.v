module locale

import strings
import time

// DateStyle selects one of the CLDR date formats.
pub enum DateStyle {
	full
	long
	medium
	short
}

// TimeStyle selects one of the CLDR time formats.
pub enum TimeStyle {
	full
	long
	medium
	short
}

// HourCycle selects the clock convention used for the hour field.
// h12 is 1-12 with a day period, h23 is 0-23, h11 is 0-11 with a day
// period and h24 is 1-24.
pub enum HourCycle {
	h12
	h23
	h11
	h24
}

// LocaleErrorKind classifies failures of the locale package.
pub enum LocaleErrorKind {
	unknown_locale
	unknown_numbering_system
	invalid_pattern
	missing_format
}

// LocaleError is returned when a locale, numbering system or pattern is invalid.
pub struct LocaleError {
	Error
pub:
	kind    LocaleErrorKind
	message string
}

// msg implements IError.
pub fn (e LocaleError) msg() string {
	return e.message
}

fn locale_error(kind LocaleErrorKind, message string) IError {
	return LocaleError{
		kind:    kind
		message: message
	}
}

// Locale identifies the CLDR data used by a DateTimeFormat.
// `script` and `region` are the parsed BCP 47 subtags (empty when absent).
// `hour_cycle` is the clock convention of the locale, and
// `first_day` is the first day of the week (0 is Sunday, 6 is Saturday) with
// `min_days` the minimal number of days in the first week of a year.
pub struct Locale {
pub:
	id               string
	language         string
	script           string
	region           string
	calendar         time.CalendarKind
	numbering_system string
	hour_cycle       HourCycle
	first_day        int
	min_days         int
}

// resolved_calendar returns the calendar the locale uses by default.
// A `u-ca` extension has already been applied by locale_from_id.
pub fn (l Locale) resolved_calendar() time.CalendarKind {
	return l.calendar
}

fn is_alpha_subtag(s string) bool {
	if s == '' {
		return false
	}
	for c in s {
		if !((c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`)) {
			return false
		}
	}
	return true
}

fn is_digit_subtag(s string) bool {
	if s == '' {
		return false
	}
	for c in s {
		if c < `0` || c > `9` {
			return false
		}
	}
	return true
}

fn supported_languages() []string {
	return ['en', 'fa', 'ar', 'he', 'ja', 'zh', 'hi', 'th']
}

// parse_unicode_extension collects the key/value pairs of a `u` extension.
// A key is a two-character subtag and its value is every following subtag
// until the next key, so `ca-islamic-civil` yields "islamic-civil".
fn parse_unicode_extension(subtags []string) map[string]string {
	mut res := map[string]string{}
	mut key := ''
	mut values := []string{}
	for st in subtags {
		if st.len == 2 {
			if key != '' {
				res[key] = values.join('-')
			}
			key = st
			values = []string{}
		} else if key != '' {
			values << st
		}
	}
	if key != '' {
		res[key] = values.join('-')
	}
	return res
}

// default_calendar returns the CLDR preferred calendar of a language/region.
fn default_calendar(language string, region string) time.CalendarKind {
	if language == 'fa' || region == 'IR' || region == 'AF' {
		return .persian
	}
	if language == 'th' || region == 'TH' {
		return .buddhist
	}
	return .gregory
}

// default_numbering_system returns the CLDR default digits of a language.
fn default_numbering_system(language string) string {
	return match language {
		'fa' { 'arabext' }
		'ar' { 'arab' }
		else { 'latn' }
	}
}

// default_hour_cycle returns the CLDR preferred clock of a language/region.
fn default_hour_cycle(language string, region string) HourCycle {
	return match language {
		'en' {
			if region == 'GB' { HourCycle.h23 } else { HourCycle.h12 }
		}
		'ar', 'hi' {
			HourCycle.h12
		}
		'zh' {
			if region == 'TW' || region == 'HK' || region == 'MO' {
				HourCycle.h12
			} else {
				HourCycle.h23
			}
		}
		else { HourCycle.h23 }
	}
}

fn hour_cycle_from_id(id string) ?HourCycle {
	match id {
		'h12' { return HourCycle.h12 }
		'h23' { return HourCycle.h23 }
		'h11' { return HourCycle.h11 }
		'h24' { return HourCycle.h24 }
		else {}
	}
	return none
}

// locale_from_id resolves a BCP 47 language tag such as "en", "fa" or
// "fa-IR-u-ca-persian-nu-arabext-hc-h23". Subtags are case-insensitive; the
// language, optional script and optional region are parsed, and the `u`
// extension keys `ca` (calendar), `nu` (numbering system) and `hc` (hour cycle)
// override the locale defaults. Eight base languages are supported:
// en, fa, ar, he, ja, zh, hi and th.
pub fn locale_from_id(id string) !Locale {
	normalized := id.trim_space().replace('_', '-').to_lower()
	if normalized == '' {
		return locale_error(.unknown_locale, 'empty locale id')
	}
	subtags := normalized.split('-')
	language := subtags[0]
	if language.len < 2 || language.len > 8 || !is_alpha_subtag(language) {
		return locale_error(.unknown_locale, 'invalid language subtag: "${id}"')
	}
	if language !in supported_languages() {
		return locale_error(.unknown_locale, 'unsupported locale: "${id}"')
	}
	mut script := ''
	mut region := ''
	mut i := 1
	if i < subtags.len && subtags[i].len == 4 && is_alpha_subtag(subtags[i]) {
		script = subtags[i][0..1].to_upper() + subtags[i][1..]
		i++
	}
	if i < subtags.len
		&& ((subtags[i].len == 2 && is_alpha_subtag(subtags[i]))
			|| (subtags[i].len == 3 && is_digit_subtag(subtags[i]))) {
		region = subtags[i].to_upper()
		i++
	}
	mut calendar_id := ''
	mut numbering_id := ''
	mut hour_cycle_id := ''
	for i < subtags.len {
		st := subtags[i]
		if st.len == 1 {
			if st == 'u' {
				mut extension := []string{}
				i++
				for i < subtags.len && subtags[i].len != 1 {
					extension << subtags[i]
					i++
				}
				keys := parse_unicode_extension(extension)
				calendar_id = keys['ca'] or { '' }
				numbering_id = keys['nu'] or { '' }
				hour_cycle_id = keys['hc'] or { '' }
				continue
			}
			if st == 'x' {
				break
			}
			i++
			for i < subtags.len && subtags[i].len != 1 {
				i++
			}
			continue
		}
		i++
	}
	mut calendar := default_calendar(language, region)
	if calendar_id != '' {
		calendar = time.calendar_from_id(calendar_id) or {
			return locale_error(.unknown_locale, 'unsupported calendar: "${calendar_id}"')
		}
	}
	mut numbering := default_numbering_system(language)
	if numbering_id != '' {
		if !is_supported_numbering_system(numbering_id) {
			return locale_error(.unknown_numbering_system, 'unsupported numbering system: "${numbering_id}"')
		}
		numbering = numbering_id
	}
	mut hour_cycle := default_hour_cycle(language, region)
	if hour_cycle_id != '' {
		hour_cycle = hour_cycle_from_id(hour_cycle_id) or {
			return locale_error(.unknown_locale, 'unsupported hour cycle: "${hour_cycle_id}"')
		}
	}
	week := week_data(language, region)
	return Locale{
		id:               normalized
		language:         language
		script:           script
		region:           region
		calendar:         calendar
		numbering_system: numbering
		hour_cycle:       hour_cycle
		first_day:        week.first_day % 7
		min_days:         week.min_days
	}
}

// with_numbering_system returns a copy of the locale using another digit set.
// The supported systems are latn, arabext, arab, thai, deva, hanidec and hebr.
// hebr has no positional decimal digits and falls back to latn when formatting.
pub fn (l Locale) with_numbering_system(system string) !Locale {
	if !is_supported_numbering_system(system) {
		return locale_error(.unknown_numbering_system, 'unsupported numbering system: "${system}"')
	}
	return Locale{
		...l
		numbering_system: system
	}
}

// with_calendar returns a copy of the locale using another calendar.
pub fn (l Locale) with_calendar(calendar time.CalendarKind) Locale {
	return Locale{
		...l
		calendar: calendar
	}
}

// available_format returns the CLDR pattern of a skeleton such as "yMMMd".
pub fn (l Locale) available_format(skeleton string) ?string {
	data := locale_data(l.language, l.region, l.script, l.calendar) or { return none }
	return data.available_formats[skeleton] or { return none }
}

// DateTimeFormatOptions selects the pattern and data used by date_time_format.
// The zero value of `calendar` (iso8601) means "use the locale's calendar".
// When `pattern` is set it overrides the styles. With no style and no pattern
// the medium date format is used. `hour12` and `hour_cycle` override the
// locale's clock and rewrite the hour field of the pattern.
pub struct DateTimeFormatOptions {
pub:
	calendar         time.CalendarKind
	date_style       ?DateStyle
	time_style       ?TimeStyle
	pattern          string
	numbering_system string
	hour12           ?bool
	hour_cycle       ?HourCycle
}

// DateTimeFormat is a compiled CLDR date/time pattern.
pub struct DateTimeFormat {
pub:
	locale           Locale
	calendar         time.CalendarKind
	pattern          string
	numbering_system string
	hour_cycle       HourCycle
mut:
	parts []PatternPart
}

// date_time_format compiles the CLDR pattern selected by opts for loc.
pub fn date_time_format(loc Locale, opts DateTimeFormatOptions) !DateTimeFormat {
	calendar := if opts.calendar == .iso8601 { loc.calendar } else { opts.calendar }
	data := locale_data(loc.language, loc.region, loc.script, calendar) or {
		return locale_error(.unknown_locale, 'unsupported locale: "${loc.id}"')
	}
	numbering := if opts.numbering_system == '' {
		loc.numbering_system
	} else {
		opts.numbering_system
	}
	if !is_supported_numbering_system(numbering) {
		return locale_error(.unknown_numbering_system, 'unsupported numbering system: "${numbering}"')
	}
	mut pattern := resolve_pattern(data, opts)!
	mut cycle := loc.hour_cycle
	mut explicit := true
	if hc := opts.hour_cycle {
		cycle = hc
	} else if h12 := opts.hour12 {
		cycle = if h12 { HourCycle.h12 } else { HourCycle.h23 }
	} else {
		explicit = false
	}
	if explicit {
		pattern = apply_hour_cycle(pattern, cycle)
	}
	parts := parse_pattern(pattern) or { return locale_error(.invalid_pattern, err.msg()) }
	return DateTimeFormat{
		locale:           loc
		calendar:         calendar
		pattern:          pattern
		numbering_system: numbering
		hour_cycle:       hour_cycle_of_pattern(pattern) or { cycle }
		parts:            parts
	}
}

fn date_rank(style DateStyle) int {
	return match style {
		.full { 0 }
		.long { 1 }
		.medium { 2 }
		.short { 3 }
	}
}

fn time_rank(style TimeStyle) int {
	return match style {
		.full { 0 }
		.long { 1 }
		.medium { 2 }
		.short { 3 }
	}
}

fn date_style_pattern(set PatternSet, style DateStyle) string {
	return match style {
		.full { set.full }
		.long { set.long }
		.medium { set.medium }
		.short { set.short }
	}
}

fn time_style_pattern(set PatternSet, style TimeStyle) string {
	return match style {
		.full { set.full }
		.long { set.long }
		.medium { set.medium }
		.short { set.short }
	}
}

fn rank_pattern(set PatternSet, rank int) string {
	return match rank {
		0 { set.full }
		1 { set.long }
		2 { set.medium }
		else { set.short }
	}
}

fn resolve_pattern(data LocaleData, opts DateTimeFormatOptions) !string {
	if opts.pattern != '' {
		return opts.pattern
	}
	mut date_pattern := ''
	mut time_pattern := ''
	mut date_style := DateStyle.medium
	mut time_style := TimeStyle.short
	if style := opts.date_style {
		date_style = style
		date_pattern = date_style_pattern(data.date_formats, style)
	}
	if style := opts.time_style {
		time_style = style
		time_pattern = time_style_pattern(data.time_formats, style)
	}
	if date_pattern == '' && time_pattern == '' {
		date_pattern = data.date_formats.medium
	}
	if date_pattern != '' && time_pattern != '' {
		rank := if date_rank(date_style) < time_rank(time_style) {
			date_rank(date_style)
		} else {
			time_rank(time_style)
		}
		glue := rank_pattern(data.date_time_formats, rank)
		return glue.replace('{1}', date_pattern).replace('{0}', time_pattern)
	}
	return date_pattern + time_pattern
}

// format_plain_date formats a calendar date at midnight. The day is written in the
// calendar of the format, whatever calendar `d` uses.
pub fn (f DateTimeFormat) format_plain_date(d time.PlainDate) !string {
	return f.format_fields(d.with_calendar(f.calendar).fields()!, 0, 0, 0, 0, 0)
}

// format_plain_date_time formats a calendar date and wall-clock time in the calendar
// of the format.
pub fn (f DateTimeFormat) format_plain_date_time(dt time.PlainDateTime) !string {
	fields := dt.date.with_calendar(f.calendar).fields()!
	return f.format_fields(fields, dt.time.hour(), dt.time.minute(), dt.time.second(),
		dt.time.nanosecond(), 0)
}

// format_zoned_date_time formats a zoned date-time in its own zone and in the calendar
// of the format.
pub fn (f DateTimeFormat) format_zoned_date_time(z time.ZonedDateTime) !string {
	pdt := z.plain_date_time()!
	fields := pdt.date.with_calendar(f.calendar).fields()!
	return f.format_fields(fields, pdt.time.hour(), pdt.time.minute(), pdt.time.second(),
		pdt.time.nanosecond(), z.offset_seconds()!)
}

// field_context collects the resolved data and the field values of a format.
fn (f DateTimeFormat) field_context(fields time.DateFields, hour int, minute int, second int, nanosecond int, offset_seconds int) FieldContext {
	data := locale_data(f.locale.language, f.locale.region, f.locale.script, f.calendar) or {
		LocaleData{
			language: f.locale.language
		}
	}
	return FieldContext{
		locale:         f.locale
		data:           data
		calendar:       f.calendar
		numbering:      f.numbering_system
		fields:         fields
		hour:           hour
		minute:         minute
		second:         second
		nanosecond:     nanosecond
		offset_seconds: offset_seconds
	}
}

// format_fields formats a date and time with the compiled pattern.
// `fields` is the date in the format's calendar, `hour` to `nanosecond` are the
// wall-clock time, and `offset_seconds` is the UTC offset used by zone fields.
pub fn (f DateTimeFormat) format_fields(fields time.DateFields, hour int, minute int, second int, nanosecond int, offset_seconds int) string {
	ctx := f.field_context(fields, hour, minute, second, nanosecond, offset_seconds)
	mut out := strings.new_builder(64)
	for part in f.parts {
		if part.literal {
			out.write_string(part.text)
		} else {
			out.write_string(ctx.format_field(part))
		}
	}
	return out.str()
}
