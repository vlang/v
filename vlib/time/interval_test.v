module time

fn iv_date(year int, month int, day int) !PlainDate {
	return plain_date(DateFields{
		year:  year
		month: month
		day:   day
	}, .iso8601)
}

fn iv_time(h int, m int) !PlainTime {
	return plain_time(h, m, 0, 0)
}

fn iv_date_time(year int, month int, day int, h int, m int) !PlainDateTime {
	return plain_date_time(iv_date(year, month, day)!, iv_time(h, m)!)
}

fn test_date_interval_contains_and_format() {
	a := iv_date(2024, 1, 1)!
	b := iv_date(2024, 1, 31)!
	i := date_interval(a, b)!
	assert i.contains(a)
	assert i.contains(b)
	inside := iv_date(2024, 1, 15)!
	assert i.contains(inside)
	before := iv_date(2023, 12, 31)!
	assert !i.contains(before)
	after := iv_date(2024, 2, 1)!
	assert !i.contains(after)
	assert i.to_string() == '2024-01-01/2024-01-31'
	same := date_interval(a, b)!
	assert i.equals(same)
	assert i.compare(same) == 0
	longer := date_interval(a, iv_date(2024, 2, 1)!)!
	assert i.compare(longer) == -1
}

fn test_date_interval_overlap_intersect_union() {
	i := date_interval(iv_date(2024, 1, 1)!, iv_date(2024, 1, 31)!)!
	j := date_interval(iv_date(2024, 1, 15)!, iv_date(2024, 2, 10)!)!
	assert i.overlaps(j)
	inter := i.intersect(j) or { panic('expected an overlap') }
	assert inter.start == iv_date(2024, 1, 15)!
	assert inter.end == iv_date(2024, 1, 31)!
	merged := i.union(j)
	assert merged.start == iv_date(2024, 1, 1)!
	assert merged.end == iv_date(2024, 2, 10)!

	touching := date_interval(iv_date(2024, 1, 31)!, iv_date(2024, 2, 5)!)!
	assert i.overlaps(touching)
	point := i.intersect(touching) or { panic('expected a shared endpoint') }
	assert point.start == point.end
	assert point.start == iv_date(2024, 1, 31)!

	disjoint := date_interval(iv_date(2024, 3, 1)!, iv_date(2024, 3, 5)!)!
	assert !i.overlaps(disjoint)
	if _ := i.intersect(disjoint) {
		assert false, 'disjoint intervals must not intersect'
	}
	hull := i.union(disjoint)
	assert hull.start == iv_date(2024, 1, 1)!
	assert hull.end == iv_date(2024, 3, 5)!
}

fn test_date_interval_duration() {
	leap := date_interval(iv_date(2024, 1, 31)!, iv_date(2024, 2, 29)!)!
	assert leap.duration(.day)!.days == 29
	month := leap.duration(.month)!
	assert month.months == 1
	assert month.days == 0
	year := date_interval(iv_date(2024, 1, 1)!, iv_date(2025, 1, 1)!)!
	assert year.duration(.year)!.years == 1
	fortnight := date_interval(iv_date(2024, 1, 1)!, iv_date(2024, 1, 15)!)!
	week := fortnight.duration(.week)!
	assert week.weeks == 2
	assert week.days == 0
}

fn test_date_interval_invalid() {
	early := iv_date(2024, 1, 1)!
	late := iv_date(2024, 2, 1)!
	if _ := date_interval(late, early) {
		assert false, 'expected an error when start is after end'
	} else {
		assert err.msg().contains('after')
	}
}

fn test_time_interval() {
	a := iv_time(10, 0)!
	b := iv_time(12, 0)!
	i := time_interval(a, b)!
	assert i.contains(a)
	assert i.contains(b)
	inside := iv_time(11, 30)!
	assert i.contains(inside)
	outside := iv_time(12, 1)!
	assert !i.contains(outside)
	j := time_interval(iv_time(11, 0)!, iv_time(13, 0)!)!
	assert i.overlaps(j)
	inter := i.intersect(j) or { panic('expected an overlap') }
	assert inter.start == iv_time(11, 0)!
	assert inter.end == iv_time(12, 0)!
	assert i.union(j).end == iv_time(13, 0)!
	assert i.duration() == 2 * hour
	assert i.to_string() == '10:00:00/12:00:00'
	if _ := time_interval(b, a) {
		assert false, 'expected an error when start is after end'
	} else {
		assert err.msg().contains('after')
	}
}

fn test_date_time_interval() {
	start := iv_date_time(2024, 1, 1, 22, 0)!
	end := iv_date_time(2024, 1, 2, 2, 0)!
	i := date_time_interval(start, end)!
	assert i.contains(start)
	assert i.contains(end)
	inside := iv_date_time(2024, 1, 2, 0, 0)!
	assert i.contains(inside)
	outside := iv_date_time(2024, 1, 2, 3, 0)!
	assert !i.contains(outside)
	day := i.duration(.day)!
	assert day.days == 0
	assert day.hours == 4
	assert i.to_string() == '2024-01-01T22:00:00/2024-01-02T02:00:00'
	next_day := date_time_interval(start, iv_date_time(2024, 1, 3, 2, 0)!)!
	two_days := next_day.duration(.day)!
	assert two_days.days == 1
	assert two_days.hours == 4

	span := date_time_interval(iv_date_time(2024, 1, 1, 0, 0)!, iv_date_time(2024, 1, 15, 12, 0)!)!
	week := span.duration(.week)!
	assert week.weeks == 2
	assert week.hours == 12
	if _ := date_time_interval(end, start) {
		assert false, 'expected an error when start is after end'
	} else {
		assert err.msg().contains('after')
	}
}
