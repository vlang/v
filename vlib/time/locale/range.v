module locale

import time

fn date_fields_equal(a time.DateFields, b time.DateFields) bool {
	if a.year != b.year || a.month != b.month || a.day != b.day || a.month_code != b.month_code {
		return false
	}
	return (a.era or { '' }) == (b.era or { '' })
		&& (a.era_year or { 0 }) == (b.era_year or { 0 })
}

fn join_date_parts(parts []DateTimePart) string {
	mut out := ''
	for p in parts {
		out += p.text
	}
	return out
}

// format_range formats a start and end date, eliding the fields they share.
// The elision is a simple common-prefix rule rather than the full set of CLDR
// interval patterns: the start keeps its fields up to the last difference and
// the end repeats from the first difference, joined by an en dash.
pub fn (f DateTimeFormat) format_range(start time.DateFields, end time.DateFields) string {
	if date_fields_equal(start, end) {
		return f.format_fields(start, 0, 0, 0, 0, 0)
	}
	start_parts := f.format_to_parts(start, 0, 0, 0, 0, 0)
	end_parts := f.format_to_parts(end, 0, 0, 0, 0, 0)
	if start_parts.len != end_parts.len {
		return '${f.format_fields(start, 0, 0, 0, 0, 0)} – ${f.format_fields(end, 0, 0, 0, 0, 0)}'
	}
	mut first := -1
	mut last := -1
	for i in 0 .. start_parts.len {
		if start_parts[i].text != end_parts[i].text {
			if first < 0 {
				first = i
			}
			last = i
		}
	}
	if first < 0 {
		return f.format_fields(start, 0, 0, 0, 0, 0)
	}
	start_text := join_date_parts(start_parts[0..last + 1]).trim_right(' ,،/.-')
	end_text := join_date_parts(end_parts[first..]).trim_left(' ,،/.-')
	return '${start_text} – ${end_text}'
}
