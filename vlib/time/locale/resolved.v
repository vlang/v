module locale

import time

// TimeZoneStyle is the amount of time zone detail a pattern asks for.
pub enum TimeZoneStyle {
	none
	short
	long
}

// ResolvedOptions is the effective configuration of a compiled format.
pub struct ResolvedOptions {
pub:
	locale           string
	calendar         time.CalendarKind
	numbering_system string
	hour_cycle       HourCycle
	time_zone        TimeZoneStyle
	pattern          string
}

fn time_zone_style(pattern string) TimeZoneStyle {
	parts := parse_pattern(pattern) or { return .none }
	for part in parts {
		if part.literal {
			continue
		}
		if part.letter == `z` {
			if part.count >= 4 {
				return .long
			}
			return .short
		}
		if part.letter == `Z` || part.letter == `O` || part.letter == `X` || part.letter == `x` {
			return .short
		}
	}
	return .none
}

// resolved_options returns what the format will actually print: the locale,
// calendar, numbering system, hour cycle, time zone style and pattern.
pub fn (f DateTimeFormat) resolved_options() ResolvedOptions {
	return ResolvedOptions{
		locale:           f.locale.id
		calendar:         f.calendar
		numbering_system: f.numbering_system
		hour_cycle:       hour_cycle_of_pattern(f.pattern) or { f.hour_cycle }
		time_zone:        time_zone_style(f.pattern)
		pattern:          f.pattern
	}
}
