module time

// ZoneChange describes one offset change of a Location.
// `at` is the instant of the change, `before` is the zone rule in force
// immediately before it and `after` is the rule in force from `at` on.
pub struct ZoneChange {
pub:
	at     i64
	before Zone
	after  Zone
}

// transition_at returns the last zone change at or before `unix_time`.
// It returns none when the location has no change at or before it, which is
// the case for fixed zones and for instants before the first recorded rule.
pub fn (loc &Location) transition_at(unix_time i64) ?ZoneChange {
	mut res := ?ZoneChange(none)
	if change := loc.tzif_change_at_or_before(unix_time) {
		res = ?ZoneChange(change)
	}
	if loc.has_posix
		&& (loc.transitions.len == 0 || unix_time >= loc.transitions[loc.transitions.len - 1].when) {
		if change := loc.posix.change_at_or_before(unix_time) {
			if current := res {
				if change.at >= current.at {
					res = ?ZoneChange(change)
				}
			} else {
				res = ?ZoneChange(change)
			}
		}
	}
	return res
}

// next_transition returns the first zone change strictly after `after`.
// It returns none when the offset never changes again.
pub fn (loc &Location) next_transition(after i64) ?ZoneChange {
	mut res := ?ZoneChange(none)
	if change := loc.tzif_change_after(after) {
		res = ?ZoneChange(change)
	}
	if loc.has_posix
		&& (loc.transitions.len == 0 || after >= loc.transitions[loc.transitions.len - 1].when) {
		if change := loc.posix.change_after(after) {
			if current := res {
				if change.at < current.at {
					res = ?ZoneChange(change)
				}
			} else {
				res = ?ZoneChange(change)
			}
		}
	}
	return res
}

// previous_transition returns the last zone change strictly before `before`.
// It returns none when the offset has no recorded change before that.
pub fn (loc &Location) previous_transition(before i64) ?ZoneChange {
	mut res := ?ZoneChange(none)
	if change := loc.tzif_change_before(before) {
		res = ?ZoneChange(change)
	}
	if loc.has_posix
		&& (loc.transitions.len == 0 || before > loc.transitions[loc.transitions.len - 1].when) {
		if change := loc.posix.change_before(before) {
			if current := res {
				if change.at >= current.at {
					res = ?ZoneChange(change)
				}
			} else {
				res = ?ZoneChange(change)
			}
		}
	}
	return res
}

// offset_bounds returns the half-open instant range [start, end) in which the
// zone rule in force at `unix_time` applies; a rule change can keep the same
// offset and only rename the zone. It returns none when either bound is
// unknown or unbounded: fixed zones, instants before the first recorded
// change, and instants after the last one when no POSIX rule continues.
pub fn (loc &Location) offset_bounds(unix_time i64) ?(i64, i64) {
	change := loc.transition_at(unix_time) or { return none }
	next := loc.next_transition(unix_time) or { return none }
	return change.at, next.at
}

// possible_instants returns every instant whose wall clock in the location is
// `local_unix`, sorted ascending. The result is empty for a wall time skipped
// by an offset jump, has one element normally and two in an overlap.
pub fn (loc &Location) possible_instants(local_unix i64) []i64 {
	mut res := []i64{}
	for offset in loc.candidate_offsets() {
		inst := local_unix - i64(offset)
		if (loc.offset_at(inst) or { continue }) == offset && inst !in res {
			res << inst
		}
	}
	res.sort()
	return res
}

// resolve_gap_offsets returns the offsets on both sides of the gap that
// contains `local_unix`, or none when the wall time is not in a known gap.
fn (loc &Location) resolve_gap_offsets(local_unix i64) ?(int, int) {
	mut changes := []ZoneChange{}
	if change := loc.transition_at(local_unix) {
		changes << change
	}
	if change := loc.next_transition(local_unix) {
		changes << change
	}
	for change in changes {
		before := change.before.offset
		after := change.after.offset
		if after > before && local_unix > change.at + i64(before)
			&& local_unix < change.at + i64(after) {
			return before, after
		}
	}
	window := i64(2 * seconds_per_day)
	before := loc.offset_at(local_unix - window) or { return none }
	after := loc.offset_at(local_unix + window) or { return none }
	return before, after
}

// candidate_offsets returns every offset a zone rule of the location can use.
fn (loc &Location) candidate_offsets() []int {
	mut offsets := []int{}
	for zone in loc.zones {
		if zone.offset !in offsets {
			offsets << zone.offset
		}
	}
	if loc.has_posix {
		if loc.posix.std_offset !in offsets {
			offsets << loc.posix.std_offset
		}
		if loc.posix.has_dst && loc.posix.dst_offset !in offsets {
			offsets << loc.posix.dst_offset
		}
	}
	return offsets
}

fn (loc &Location) transition_index_at_or_before(unix_time i64) ?int {
	if loc.transitions.len == 0 || unix_time < loc.transitions[0].when {
		return none
	}
	mut lo := 0
	mut hi := loc.transitions.len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		if loc.transitions[mid].when <= unix_time {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	return lo - 1
}

fn (loc &Location) transition_index_after(unix_time i64) ?int {
	mut lo := 0
	mut hi := loc.transitions.len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		if loc.transitions[mid].when <= unix_time {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	if lo >= loc.transitions.len {
		return none
	}
	return lo
}

fn (loc &Location) transition_index_before(unix_time i64) ?int {
	mut lo := 0
	mut hi := loc.transitions.len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		if loc.transitions[mid].when < unix_time {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	if lo == 0 {
		return none
	}
	return lo - 1
}

fn (loc &Location) tzif_change_at_or_before(unix_time i64) ?ZoneChange {
	idx := loc.transition_index_at_or_before(unix_time) or { return none }
	return loc.zone_change_at_index(idx)
}

fn (loc &Location) tzif_change_after(unix_time i64) ?ZoneChange {
	idx := loc.transition_index_after(unix_time) or { return none }
	return loc.zone_change_at_index(idx)
}

fn (loc &Location) tzif_change_before(unix_time i64) ?ZoneChange {
	idx := loc.transition_index_before(unix_time) or { return none }
	return loc.zone_change_at_index(idx)
}

fn (loc &Location) zone_change_at_index(idx int) ?ZoneChange {
	if idx < 0 || idx >= loc.transitions.len {
		return none
	}
	tx := loc.transitions[idx]
	if tx.index < 0 || tx.index >= loc.zones.len {
		return none
	}
	before_index := if idx == 0 {
		loc.first_standard_zone_index()
	} else {
		loc.transitions[idx - 1].index
	}
	if before_index < 0 || before_index >= loc.zones.len {
		return none
	}
	return ZoneChange{
		at:     tx.when
		before: loc.zones[before_index]
		after:  loc.zones[tx.index]
	}
}

fn (rule PosixZoneRule) std_zone() Zone {
	return Zone{
		name:   rule.std_name
		offset: rule.std_offset
	}
}

fn (rule PosixZoneRule) dst_zone() Zone {
	return Zone{
		name:   rule.dst_name
		offset: rule.dst_offset
		is_dst: true
	}
}

fn (rule PosixZoneRule) changes_for_year(year int) []ZoneChange {
	if !rule.has_dst {
		return []ZoneChange{}
	}
	return [
		ZoneChange{
			at:     rule.transition_utc(year, rule.start, rule.std_offset)
			before: rule.std_zone()
			after:  rule.dst_zone()
		},
		ZoneChange{
			at:     rule.transition_utc(year, rule.end, rule.dst_offset)
			before: rule.dst_zone()
			after:  rule.std_zone()
		},
	]
}

fn (rule PosixZoneRule) changes_around(unix_time i64) []ZoneChange {
	if !rule.has_dst {
		return []ZoneChange{}
	}
	year := unix(unix_time + i64(rule.std_offset)).year
	first := year - 1
	last := year + 3
	mut changes := []ZoneChange{}
	for y in first .. last {
		for change in rule.changes_for_year(y) {
			changes << change
		}
	}
	return changes
}

fn (rule PosixZoneRule) change_at_or_before(unix_time i64) ?ZoneChange {
	mut found := false
	mut best := ZoneChange{}
	for change in rule.changes_around(unix_time) {
		if change.at <= unix_time && (!found || change.at >= best.at) {
			found = true
			best = change
		}
	}
	if found {
		return best
	}
	return none
}

fn (rule PosixZoneRule) change_after(unix_time i64) ?ZoneChange {
	mut found := false
	mut best := ZoneChange{}
	for change in rule.changes_around(unix_time) {
		if change.at > unix_time && (!found || change.at < best.at) {
			found = true
			best = change
		}
	}
	if found {
		return best
	}
	return none
}

fn (rule PosixZoneRule) change_before(unix_time i64) ?ZoneChange {
	mut found := false
	mut best := ZoneChange{}
	for change in rule.changes_around(unix_time) {
		if change.at < unix_time && (!found || change.at > best.at) {
			found = true
			best = change
		}
	}
	if found {
		return best
	}
	return none
}
