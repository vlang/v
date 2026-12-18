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
// Region subtags are accepted in the id, but patterns are resolved per language.
// `first_day` is the first day of the week (0 is Sunday, 6 is Saturday) and
// `min_days` is the minimal number of days in the first week of a year.
pub struct Locale {
pub:
	id               string
	language         string
	calendar         time.CalendarKind
	numbering_system string
	first_day        int
	min_days         int
}

// locale_from_id resolves a BCP 47 language tag such as "en", "fa" or "fa-IR".
// English ("en") and Persian ("fa") have data; region subtags are ignored.
pub fn locale_from_id(id string) !Locale {
	normalized := id.trim_space().to_lower().replace('_', '-')
	if normalized == '' {
		return locale_error(.unknown_locale, 'empty locale id')
	}
	language := normalized.split('-')[0]
	return match language {
		'en' {
			Locale{
				id:               normalized
				language:         'en'
				calendar:         time.CalendarKind.gregory
				numbering_system: 'latn'
				first_day:        0
				min_days:         1
			}
		}
		'fa' {
			Locale{
				id:               normalized
				language:         'fa'
				calendar:         time.CalendarKind.persian
				numbering_system: 'arabext'
				first_day:        6
				min_days:         1
			}
		}
		else {
			return locale_error(.unknown_locale, 'unsupported locale: "${id}"')
		}
	}
}

// with_numbering_system returns a copy of the locale using another digit set.
// The supported systems are "latn" and "arabext".
pub fn (l Locale) with_numbering_system(system string) !Locale {
	if system != 'latn' && system != 'arabext' {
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
	data := locale_data(l.language, l.calendar) or { return none }
	return data.available_formats[skeleton] or { return none }
}

// DateTimeFormatOptions selects the pattern and data used by date_time_format.
// The zero value of `calendar` (iso8601) means "use the locale's calendar".
// When `pattern` is set it overrides the styles. With no style and no pattern
// the medium date format is used.
pub struct DateTimeFormatOptions {
pub:
	calendar         time.CalendarKind
	date_style       ?DateStyle
	time_style       ?TimeStyle
	pattern          string
	numbering_system string
}

// DateTimeFormat is a compiled CLDR date/time pattern.
pub struct DateTimeFormat {
pub:
	locale           Locale
	calendar         time.CalendarKind
	pattern          string
	numbering_system string
mut:
	parts []PatternPart
}

// date_time_format compiles the CLDR pattern selected by opts for loc.
pub fn date_time_format(loc Locale, opts DateTimeFormatOptions) !DateTimeFormat {
	calendar := if opts.calendar == .iso8601 { loc.calendar } else { opts.calendar }
	data := locale_data(loc.language, calendar) or {
		return locale_error(.unknown_locale, 'unsupported locale: "${loc.id}"')
	}
	numbering := if opts.numbering_system == '' {
		loc.numbering_system
	} else {
		opts.numbering_system
	}
	if numbering != 'latn' && numbering != 'arabext' {
		return locale_error(.unknown_numbering_system, 'unsupported numbering system: "${numbering}"')
	}
	pattern := resolve_pattern(data, opts)!
	parts := parse_pattern(pattern) or { return locale_error(.invalid_pattern, err.msg()) }
	return DateTimeFormat{
		locale:           loc
		calendar:         calendar
		pattern:          pattern
		numbering_system: numbering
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

// format_plain_date formats a calendar date at midnight.
pub fn (f DateTimeFormat) format_plain_date(d time.PlainDate) !string {
	return f.format_fields(d.fields()!, 0, 0, 0, 0, 0)
}

// format_plain_date_time formats a calendar date and wall-clock time.
pub fn (f DateTimeFormat) format_plain_date_time(dt time.PlainDateTime) !string {
	fields := dt.fields()!
	return f.format_fields(fields, dt.time.hour(), dt.time.minute(), dt.time.second(),
		dt.time.nanosecond(), 0)
}

// format_zoned_date_time formats a zoned date-time in its own calendar and zone.
pub fn (f DateTimeFormat) format_zoned_date_time(z time.ZonedDateTime) !string {
	pdt := z.plain_date_time()!
	fields := pdt.fields()!
	return f.format_fields(fields, pdt.time.hour(), pdt.time.minute(), pdt.time.second(),
		pdt.time.nanosecond(), z.offset_seconds()!)
}

// format_fields formats a date and time with the compiled pattern.
// `fields` is the date in the format's calendar, `hour` to `nanosecond` are the
// wall-clock time, and `offset_seconds` is the UTC offset used by zone fields.
pub fn (f DateTimeFormat) format_fields(fields time.DateFields, hour int, minute int, second int, nanosecond int, offset_seconds int) string {
	data := locale_data(f.locale.language, f.calendar) or {
		LocaleData{
			language: f.locale.language
		}
	}
	ctx := FieldContext{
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
