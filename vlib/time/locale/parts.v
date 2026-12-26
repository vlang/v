module locale

import time

// PartKind identifies the field a DateTimePart came from.
pub enum PartKind {
	era
	year
	month
	day
	weekday
	day_period
	hour
	minute
	second
	fraction
	time_zone_name
	literal
}

// DateTimePart is one piece of a formatted date: a field with its text,
// or literal text between fields.
pub struct DateTimePart {
pub:
	kind PartKind
	text string
}

// part_kind maps a pattern letter to the kind of value it produces.
fn part_kind(letter u8) PartKind {
	return match letter {
		`G` { .era }
		`y`, `Y`, `u`, `r`, `U` { .year }
		`M`, `L`, `Q`, `q` { .month }
		`d`, `D`, `w`, `W` { .day }
		`E`, `e`, `c` { .weekday }
		`a`, `b`, `B` { .day_period }
		`h`, `H`, `K`, `k` { .hour }
		`m` { .minute }
		`s` { .second }
		`S` { .fraction }
		`z`, `Z`, `O`, `X`, `x` { .time_zone_name }
		else { .literal }
	}
}

// format_to_parts formats a date and time like format_fields and returns the
// result as a list of parts, one per pattern field plus the literal text.
pub fn (f DateTimeFormat) format_to_parts(fields time.DateFields, hour int, minute int, second int, nanosecond int, offset_seconds int) []DateTimePart {
	ctx := f.field_context(fields, hour, minute, second, nanosecond, offset_seconds)
	mut res := []DateTimePart{cap: f.parts.len}
	for part in f.parts {
		if part.literal {
			res << DateTimePart{
				kind: .literal
				text: part.text
			}
		} else {
			res << DateTimePart{
				kind: part_kind(part.letter)
				text: ctx.format_field(part)
			}
		}
	}
	return res
}
