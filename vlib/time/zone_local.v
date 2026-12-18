module time

// fixed_zone returns a Location with a constant UTC offset.
// `offset` is in seconds east of UTC, and `name` is used for display and for
// round-tripping the zone identifier.
pub fn fixed_zone(name string, offset int) &Location {
	return &Location{
		name:  name
		zones: [
			Zone{
				name:   name
				offset: offset
			},
		]
	}
}

// resolve_local maps a wall-clock Unix timestamp in this location to an
// instant, resolving daylight-saving gaps and overlaps.
// `compatible` uses the later instant in a gap and the earlier one in an
// overlap, matching Temporal and Date.
pub fn (loc &Location) resolve_local(local_unix i64, disambiguation Disambiguation) !i64 {
	window := i64(2 * seconds_per_day)
	mut offsets := []int{}
	for probe in [local_unix - window, local_unix, local_unix + window] {
		o := loc.offset_at(probe) or { continue }
		if o !in offsets {
			offsets << o
		}
	}
	if offsets.len == 0 {
		return local_unix
	}
	mut candidates := []i64{}
	for o in offsets {
		inst := local_unix - i64(o)
		if (loc.offset_at(inst) or { continue }) == o {
			if inst !in candidates {
				candidates << inst
			}
		}
	}
	candidates.sort()
	if candidates.len == 1 {
		return candidates[0]
	}
	if candidates.len > 1 {
		match disambiguation {
			.reject { return calendar_error(.ambiguous, 'local time is ambiguous in ${loc.name}') }
			.earlier { return candidates[0] }
			.later, .compatible { return candidates[candidates.len - 1] }
		}
	}
	// Gap: the wall time does not exist. `before` is the offset in force
	// before the transition, `after` the one after it.
	before := loc.offset_at(local_unix - window) or { return local_unix }
	after := loc.offset_at(local_unix + window) or { return local_unix }
	match disambiguation {
		.reject { return calendar_error(.ambiguous, 'local time does not exist in ${loc.name}') }
		.earlier { return local_unix - i64(after) }
		.later, .compatible { return local_unix - i64(before) }
	}
}
