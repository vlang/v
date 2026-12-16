import time

fn test_add_to_day_in_the_previous_century() {
	a := time.parse_iso8601('1900-01-01')!
	aa := a.add_days(180)
	assert aa.ymmdd() == '1900-06-30'
}

fn test_add_to_day_in_the_past() {
	a := time.parse_iso8601('1990-03-01')!
	aa := a.add_days(180)
	assert aa.ymmdd() == '1990-08-28'
}

fn test_add_to_day_in_the_recent_past() {
	a := time.parse_iso8601('2021-03-01')!
	aa := a.add_days(180)
	assert aa.ymmdd() == '2021-08-28'
}

fn test_add_to_day_in_the_future_1() {
	a := time.parse_iso8601('3000-11-01')!
	aa := a.add_days(180)
	dump(a.debug())
	dump(aa.debug())
	assert aa.ymmdd() == '3001-04-30'
}

fn test_add_to_day_in_the_future_2() {
	a := time.parse_iso8601('3000-12-30')!
	aa := a.add_days(180)
	assert aa.ymmdd() == '3001-06-28'
}

fn test_time_after_2038_works() {
	after_time := time.parse_iso8601('2037-07-23') or { time.now() }
	dump(after_time)
	error_time := after_time.add_days(180)
	dump(error_time)
	assert error_time.str() == '2038-01-19 00:00:00'
	// Note: the next date is after Y2K38, it should NOT wrap:
	error_time2 := after_time.add_days(181)
	dump(error_time2)
	assert error_time2.str() == '2038-01-20 00:00:00'
}

fn test_unix_timestamp_conversion_to_time() {
	t := time.now()
	ss := dump(time.unix(t.unix()))
	sms := dump(time.unix_milli(t.unix_milli()))
	sus := dump(time.unix_micro(t.unix_micro()))
	sns := dump(time.unix_nano(t.unix_nano()))
	assert sns.format_ss() == ss.format_ss()
	assert sns.format_ss_milli() == sms.format_ss_milli()
	assert sns.format_ss_micro() == sus.format_ss_micro()
}

fn test_as_utc() {
	t := time.now()
	u := t.as_utc()
	dump(u)
	assert u.is_local == false
}

fn test_as_local() {
	t := time.now()
	l := t.as_local()
	dump(l)
	assert l.is_local == true
}

fn test_local_to_utc() {
	n := time.now()
	u := n.local_to_utc()
	dump(u)
	o := time.offset()
	dump(o)
	if o != 0 {
		assert n != u
		back := u.utc_to_local() // convert it back to local time
		assert n == back, 'the converted original local->utc->local time, should be the same as the original local time'

		double_u := u.local_to_utc()
		assert u == double_u, 'calling t.local_to_utc().local_to_utc() several times, should not change the time'
	}
}

fn test_utc_to_local() {
	z := time.Time{}
	assert z.is_local == false, 'simply constructing a time instance, should construct an UTC time'
	l := z.utc_to_local()
	dump(l)
	o := time.offset()
	dump(o)
	if o != 0 {
		assert z != l, 'when there is a time offset, the local time and the utc time should be different'
		assert l == l.utc_to_local(), 'converting a local to local time should not change the time'
		assert l == l.utc_to_local().utc_to_local(), 'double converting a local to local time to local time, should not change the time'
	}
	sz := z.format_rfc3339()
	dump(sz)
	assert sz == '0000-01-01T00:00:00.000Z'
}

fn test_relative() {
	// past
	mut date := time.now()
	assert date.relative() == 'now'
	date = date.add_seconds(-61)
	assert date.relative() == '1 minute ago'
	assert date.relative_short() == '1m ago'
	date = date.add_seconds(-120)
	assert date.relative() == '3 minutes ago'
	assert date.relative_short() == '3m ago'
	date = date.add_seconds(-1 * time.seconds_per_hour)
	assert date.relative() == '1 hour ago'
	assert date.relative_short() == '1h ago'
	date = date.add_seconds(-5 * time.seconds_per_hour)
	assert date.relative() == '6 hours ago'
	assert date.relative_short() == '6h ago'
	date = date.add_seconds(-1 * time.seconds_per_day)
	assert date.relative() == '1 day ago'
	assert date.relative_short() == '1d ago'
	date = date.add_seconds(-4 * time.seconds_per_day)
	assert date.relative() == '5 days ago'
	assert date.relative_short() == '5d ago'
	date = time.now().add_seconds(-75 * time.seconds_per_day)
	assert date.relative() == 'last ${date.custom_format('MMM')} ${date.custom_format('D')}'
	assert date.relative_short() == '75d ago'
	date = time.now().add_seconds(-400 * time.seconds_per_day)
	assert date.relative() == '1 year ago'
	assert date.relative_short() == '1y ago'

	// future
	date = time.now()
	date = date.add_seconds(61)
	assert date.relative() == 'in 1 minute'
	assert date.relative_short() == 'in 1m'
	date = date.add_seconds(120)
	assert date.relative() == 'in 3 minutes'
	assert date.relative_short() == 'in 3m'
	date = date.add_seconds(1 * time.seconds_per_hour)
	assert date.relative() == 'in 1 hour'
	assert date.relative_short() == 'in 1h'
	date = date.add_seconds(5 * time.seconds_per_hour)
	assert date.relative() == 'in 6 hours'
	assert date.relative_short() == 'in 6h'
	date = date.add_seconds(time.seconds_per_day)
	assert date.relative() == 'in 1 day'
	assert date.relative_short() == 'in 1d'
	date = date.add_seconds(4 * time.seconds_per_day)
	assert date.relative() == 'in 5 days'
	assert date.relative_short() == 'in 5d'
	date = time.now().add_seconds(75 * time.seconds_per_day)
	assert date.relative() == 'on ${date.custom_format('MMM')} ${date.custom_format('D')}'
	assert date.relative_short() == 'in 75d'
	date = time.now().add_seconds(400 * time.seconds_per_day)
	assert date.relative() == 'in 1 year'
	assert date.relative_short() == 'in 1y'
}
