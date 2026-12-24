module time

// DateInterval is a closed interval between two plain dates. Both endpoints
// are included, so a single-day interval has start == end.
pub struct DateInterval {
pub:
	start PlainDate
	end   PlainDate
}

// date_interval builds a closed date interval and rejects start after end.
pub fn date_interval(start PlainDate, end PlainDate) !DateInterval {
	if start.compare(end) > 0 {
		return calendar_error(.invalid_date, 'interval start ${start} is after end ${end}')
	}
	return DateInterval{
		start: start
		end:   end
	}
}

// contains reports whether date lies inside the closed interval.
pub fn (i DateInterval) contains(date PlainDate) bool {
	return i.start.compare(date) <= 0 && date.compare(i.end) <= 0
}

// overlaps reports whether two closed intervals share at least one date.
pub fn (i DateInterval) overlaps(other DateInterval) bool {
	return i.start.compare(other.end) <= 0 && other.start.compare(i.end) <= 0
}

// intersect returns the shared part of two intervals, or none when they are
// disjoint. Touching intervals intersect in the shared endpoint.
pub fn (i DateInterval) intersect(other DateInterval) ?DateInterval {
	if !i.overlaps(other) {
		return none
	}
	start := if i.start.compare(other.start) >= 0 { i.start } else { other.start }
	end := if i.end.compare(other.end) <= 0 { i.end } else { other.end }
	return DateInterval{
		start: start
		end:   end
	}
}

// union returns the smallest interval covering both. For overlapping or
// touching intervals this is their union; for disjoint ones it is the hull.
pub fn (i DateInterval) union(other DateInterval) DateInterval {
	start := if i.start.compare(other.start) <= 0 { i.start } else { other.start }
	end := if i.end.compare(other.end) >= 0 { i.end } else { other.end }
	return DateInterval{
		start: start
		end:   end
	}
}

// duration returns the calendar distance from start to end, balanced so that
// no unit is larger than largest.
pub fn (i DateInterval) duration(largest DateUnit) !CalendarDuration {
	delta := CalendarDuration{
		days: i.end.iso_days - i.start.iso_days
	}
	return delta.balance(largest, i.start)!
}

// equals compares both endpoints, including their calendars.
pub fn (i DateInterval) equals(other DateInterval) bool {
	return i.start.equals(other.start) && i.end.equals(other.end)
}

// compare orders intervals by start and then by end.
pub fn (i DateInterval) compare(other DateInterval) int {
	c := i.start.compare(other.start)
	if c != 0 {
		return c
	}
	return i.end.compare(other.end)
}

// to_string returns the ISO 8601 interval form start/end.
pub fn (i DateInterval) to_string() string {
	return '${i.start.to_string()}/${i.end.to_string()}'
}

// str is an alias for to_string.
pub fn (i DateInterval) str() string {
	return i.to_string()
}

// TimeInterval is a closed interval between two wall-clock times. Both
// endpoints are included.
pub struct TimeInterval {
pub:
	start PlainTime
	end   PlainTime
}

// time_interval builds a closed time interval and rejects start after end.
pub fn time_interval(start PlainTime, end PlainTime) !TimeInterval {
	if start.compare(end) > 0 {
		return calendar_error(.invalid_date, 'interval start ${start} is after end ${end}')
	}
	return TimeInterval{
		start: start
		end:   end
	}
}

// contains reports whether tm lies inside the closed interval.
pub fn (i TimeInterval) contains(tm PlainTime) bool {
	return i.start.compare(tm) <= 0 && tm.compare(i.end) <= 0
}

// overlaps reports whether two closed intervals share at least one time.
pub fn (i TimeInterval) overlaps(other TimeInterval) bool {
	return i.start.compare(other.end) <= 0 && other.start.compare(i.end) <= 0
}

// intersect returns the shared part, or none when they are disjoint.
pub fn (i TimeInterval) intersect(other TimeInterval) ?TimeInterval {
	if !i.overlaps(other) {
		return none
	}
	start := if i.start.compare(other.start) >= 0 { i.start } else { other.start }
	end := if i.end.compare(other.end) <= 0 { i.end } else { other.end }
	return TimeInterval{
		start: start
		end:   end
	}
}

// union returns the smallest interval covering both.
pub fn (i TimeInterval) union(other TimeInterval) TimeInterval {
	start := if i.start.compare(other.start) <= 0 { i.start } else { other.start }
	end := if i.end.compare(other.end) >= 0 { i.end } else { other.end }
	return TimeInterval{
		start: start
		end:   end
	}
}

// duration returns the elapsed time from start to end.
pub fn (i TimeInterval) duration() Duration {
	return i.start.until(i.end)
}

// to_string returns the interval as start/end.
pub fn (i TimeInterval) to_string() string {
	return '${i.start.to_string()}/${i.end.to_string()}'
}

// str is an alias for to_string.
pub fn (i TimeInterval) str() string {
	return i.to_string()
}

// DateTimeInterval is a closed interval between two plain date-times. Both
// endpoints are included.
pub struct DateTimeInterval {
pub:
	start PlainDateTime
	end   PlainDateTime
}

// date_time_interval builds a closed date-time interval and rejects start
// after end.
pub fn date_time_interval(start PlainDateTime, end PlainDateTime) !DateTimeInterval {
	if start.compare(end) > 0 {
		return calendar_error(.invalid_date, 'interval start ${start} is after end ${end}')
	}
	return DateTimeInterval{
		start: start
		end:   end
	}
}

// contains reports whether dt lies inside the closed interval.
pub fn (i DateTimeInterval) contains(dt PlainDateTime) bool {
	return i.start.compare(dt) <= 0 && dt.compare(i.end) <= 0
}

// overlaps reports whether two closed intervals share at least one instant.
pub fn (i DateTimeInterval) overlaps(other DateTimeInterval) bool {
	return i.start.compare(other.end) <= 0 && other.start.compare(i.end) <= 0
}

// intersect returns the shared part, or none when they are disjoint.
pub fn (i DateTimeInterval) intersect(other DateTimeInterval) ?DateTimeInterval {
	if !i.overlaps(other) {
		return none
	}
	start := if i.start.compare(other.start) >= 0 { i.start } else { other.start }
	end := if i.end.compare(other.end) <= 0 { i.end } else { other.end }
	return DateTimeInterval{
		start: start
		end:   end
	}
}

// union returns the smallest interval covering both.
pub fn (i DateTimeInterval) union(other DateTimeInterval) DateTimeInterval {
	start := if i.start.compare(other.start) <= 0 { i.start } else { other.start }
	end := if i.end.compare(other.end) >= 0 { i.end } else { other.end }
	return DateTimeInterval{
		start: start
		end:   end
	}
}

// duration returns the calendar distance from start to end, balanced so that
// no unit is larger than largest.
pub fn (i DateTimeInterval) duration(largest DateUnit) !CalendarDuration {
	delta := i.start.until(i.end, .day)!
	return delta.balance(largest, i.start.date)!
}

// to_string returns the interval as start/end.
pub fn (i DateTimeInterval) to_string() string {
	return '${i.start.to_string()}/${i.end.to_string()}'
}

// str is an alias for to_string.
pub fn (i DateTimeInterval) str() string {
	return i.to_string()
}
