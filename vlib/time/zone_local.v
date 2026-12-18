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
	candidates := loc.possible_instants(local_unix)
	if candidates.len == 1 {
		return candidates[0]
	}
	if candidates.len > 1 {
		match disambiguation {
			.reject { return calendar_error(.ambiguous, 'local time is ambiguous in ${loc.name}') }
			.earlier, .compatible { return candidates[0] }
			.later { return candidates[candidates.len - 1] }
		}
	}
	// Gap: the wall time does not exist. `before` is the offset in force
	// before the transition, `after` the one after it.
	before, after := loc.resolve_gap_offsets(local_unix) or { return local_unix }
	match disambiguation {
		.reject { return calendar_error(.ambiguous, 'local time does not exist in ${loc.name}') }
		.earlier { return local_unix - i64(after) }
		.later, .compatible { return local_unix - i64(before) }
	}
}
