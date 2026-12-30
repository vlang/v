module time

fn test_plain_time_round() {
	t := plain_time(12, 34, 56, 789_000_000)!
	assert (t.round(RoundOptions{
		smallest_unit: .hour
	})!).to_string() == '13:00:00'
	assert (t.round(RoundOptions{
		smallest_unit: .minute
		rounding_mode: .floor
	})!).to_string() == '12:34:00'
	assert (t.round(RoundOptions{
		smallest_unit: .second
		rounding_mode: .ceil
	})!).to_string() == '12:34:57'
	late := plain_time(23, 59, 59, 600_000_000)!
	assert (late.round(RoundOptions{
		smallest_unit: .second
	})!).to_string() == '00:00:00'
}

fn test_round_odd_nanosecond_step() {
	for mode in [RoundingMode.half_expand, .half_trunc, .half_even] {
		assert round_nanoseconds(1, .nanosecond, 3, mode) == 0
		assert round_nanoseconds(2, .nanosecond, 3, mode) == 3
		assert round_nanoseconds(4, .nanosecond, 3, mode) == 3
		assert round_nanoseconds(-2, .nanosecond, 3, mode) == -3
	}
}

fn test_instant_round() {
	i := instant_from_unix(0, 500_000_000)!
	r := i.round(RoundOptions{
		smallest_unit: .second
	})!
	assert r.unix() == 1
	assert r.nanosecond() == 0
	neg := instant_from_unix(-1, 500_000_000)!
	assert (neg.round(RoundOptions{
		smallest_unit: .second
	})!).unix() == -1
	assert (neg.round(RoundOptions{
		smallest_unit: .second
		rounding_mode: .half_trunc
	})!).unix() == 0
}

fn test_plain_date_time_with_and_round() {
	d := plain_date(DateFields{
		year:  2024
		month: 1
		day:   31
	}, .gregory)!
	dt := plain_date_time(d, plain_time(10, 0, 0, 0)!)
	w := dt.with(PartialDateTimeFields{
		month: 2
	})!
	assert w.date.to_string() == '2024-02-29[u-ca=gregory]'
	late := plain_date_time(plain_date(DateFields{
		year:  2024
		month: 1
		day:   1
	}, .gregory)!, plain_time(23, 59, 59, 600_000_000)!)
	r := late.round(RoundOptions{
		smallest_unit: .second
	})!
	assert r.date.to_string() == '2024-01-02[u-ca=gregory]'
	assert r.time.to_string() == '00:00:00'
}

fn test_plain_time_helpers() {
	assert plain_time_from_seconds(3661)!.to_string() == '01:01:01'
	assert plain_time(1, 2, 3, 0)!.to_seconds() == 3723
	a := plain_time(10, 0, 0, 0)!
	b := plain_time(12, 0, 0, 0)!
	assert a.min(b) == a
	assert a.max(b) == b
}
