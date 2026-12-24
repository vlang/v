import time
import math
import os

const local_time_to_test = time.new(
	year:       1980
	month:      7
	day:        11
	hour:       21
	minute:     23
	second:     42
	nanosecond: 123456789
	is_local:   true
)

const utc_time_to_test = time.new(
	year:       1980
	month:      7
	day:        11
	hour:       21
	minute:     23
	second:     42
	nanosecond: 123456789
	is_local:   false
)

const invalid_time_probe_arg = '--vtest-invalid-time'

fn testsuite_begin() {
	if os.args.len != 3 || os.args[1] != invalid_time_probe_arg {
		return
	}
	value := match os.args[2] {
		'year' { time.new(year: 10000) }
		'month' { time.new(year: 2024, month: 13) }
		'day' { time.new(year: 2024, month: 2, day: 30) }
		'hour' { time.new(year: 2024, hour: 24) }
		else { exit(2) }
	}
	println(value)
	exit(0)
}

fn assert_new_panics(field string, expected string) {
	res := os.exec([os.executable(), invalid_time_probe_arg, field])
	assert res.exit_code != 0, 'expected time.new to reject the invalid ${field}'
	assert res.output.contains(expected), 'expected `${expected}` in `${res.output}`'
}

fn test_is_leap_year() {
	// 1996 % 4 = 0 and 1996 % 100 > 0
	assert time.is_leap_year(1996) == true
	// 2000 % 4 = 0 and 2000 % 400 = 0
	assert time.is_leap_year(2000) == true
	// 1996 % 4 > 0
	assert time.is_leap_year(1997) == false
	// 2000 % 4 = 0 and 2000 % 100 = 0
	assert time.is_leap_year(2100) == false
}

fn check_days_in_month(month int, year int, expected int) bool {
	res := time.days_in_month(month, year) or { return false }
	return res == expected
}

fn test_days_in_month() {
	days_in_month := [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
	for i, days in days_in_month {
		month := i + 1
		assert check_days_in_month(month, 2001, days)
	}
}

fn test_new_defaults_missing_month_and_day() {
	t := time.new(year: 2024)
	assert t.year == 2024
	assert t.month == 1
	assert t.day == 1
	assert t.hour == 0
	assert t.minute == 0
	assert t.second == 0
	assert t.nanosecond == 0
	assert t.str() == '2024-01-01 00:00:00'
}

fn test_new_rejects_invalid_values() {
	assert_new_panics('year', 'invalid time: year must be between -9999 and 9999')
	assert_new_panics('month', 'invalid time: month must be between 1 and 12')
	assert_new_panics('day', 'invalid time: day must be between 1 and 29 for year 2024, month 2')
	assert_new_panics('hour', 'invalid time: hour must be between 0 and 23')
}

fn test_unix() {
	t := time.unix(1564366499)
	assert t.year == 2019
	assert t.month == 7
	assert t.day == 29
	assert t.hour == 2
	assert t.minute == 14
	assert t.second == 59
	t2 := time.unix(1078058096)
	assert t2.year == 2004
	assert t2.month == 2
	assert t2.day == 29
	assert t2.hour == 12
	assert t2.minute == 34
	assert t2.second == 56
	t3 := time.unix(1070236799)
	assert t3.year == 2003
	assert t3.month == 11
	assert t3.day == 30
	assert t3.hour == 23
	assert t3.minute == 59
	assert t3.second == 59
	t4 := time.unix(1577783439)
	assert t4.year == 2019
	assert t4.month == 12
	assert t4.day == 31
	assert t4.hour == 9
	assert t4.minute == 10
	assert t4.second == 39
	t5 := time.unix(-1824922433)
	assert t5.year == 1912
	assert t5.month == 3
	assert t5.day == 4
	assert t5.hour == 5
	assert t5.minute == 6
	assert t5.second == 7
	t6 := time.unix(1577858969)
	assert t6.year == 2020
	assert t6.month == 1
	assert t6.day == 1
	assert t6.hour == 6
	assert t6.minute == 9
	assert t6.second == 29
	assert utc_time_to_test.unix() == 332198622
}

fn test_format_rfc3339() {
	// assert '1980-07-11T19:23:42.123Z'
	utc_res := utc_time_to_test.format_rfc3339()
	assert utc_res.ends_with('23:42.123Z')
	assert utc_res.starts_with('1980-07-1')
	assert utc_res.contains('T')
}

fn test_format_rfc3339_micro() {
	utc_res := utc_time_to_test.format_rfc3339_micro()
	assert utc_res.ends_with('23:42.123456Z')
	assert utc_res.starts_with('1980-07-1')
	assert utc_res.contains('T')
}

fn test_format_rfc3339_nano() {
	utc_res := utc_time_to_test.format_rfc3339_nano()
	assert utc_res.ends_with('23:42.123456789Z')
	assert utc_res.starts_with('1980-07-1')
	assert utc_res.contains('T')
}

fn test_format_ss() {
	assert '11.07.1980 21:23:42' == local_time_to_test.get_fmt_str(.dot, .hhmmss24, .ddmmyyyy)

	assert '11.07.1980 21:23:42' == utc_time_to_test.get_fmt_str(.dot, .hhmmss24, .ddmmyyyy)
}

fn test_format_ss_milli() {
	assert '11.07.1980 21:23:42.123' == local_time_to_test.get_fmt_str(.dot, .hhmmss24_milli,
		.ddmmyyyy)
	assert '1980-07-11 21:23:42.123' == local_time_to_test.format_ss_milli()

	assert '11.07.1980 21:23:42.123' == utc_time_to_test.get_fmt_str(.dot, .hhmmss24_milli,
		.ddmmyyyy)
	assert '1980-07-11 21:23:42.123' == utc_time_to_test.format_ss_milli()
}

fn test_format_ss_micro() {
	assert '11.07.1980 21:23:42.123456' == local_time_to_test.get_fmt_str(.dot, .hhmmss24_micro,
		.ddmmyyyy)
	assert '1980-07-11 21:23:42.123456' == local_time_to_test.format_ss_micro()

	assert '11.07.1980 21:23:42.123456' == utc_time_to_test.get_fmt_str(.dot, .hhmmss24_micro,
		.ddmmyyyy)
	assert '1980-07-11 21:23:42.123456' == utc_time_to_test.format_ss_micro()
}

fn test_format_ss_nano() {
	assert '11.07.1980 21:23:42.123456789' == local_time_to_test.get_fmt_str(.dot, .hhmmss24_nano,
		.ddmmyyyy)
	assert '1980-07-11 21:23:42.123456789' == local_time_to_test.format_ss_nano()

	assert '11.07.1980 21:23:42.123456789' == utc_time_to_test.get_fmt_str(.dot, .hhmmss24_nano,
		.ddmmyyyy)
	assert '1980-07-11 21:23:42.123456789' == utc_time_to_test.format_ss_nano()
}

fn test_smonth() {
	month_names := ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov',
		'Dec']
	for i, name in month_names {
		month_num := i + 1
		t := time.Time{
			year:   1980
			month:  month_num
			day:    1
			hour:   0
			minute: 0
			second: 0
		}
		assert t.smonth() == name
	}
}

fn test_day_of_week() {
	for i in 0 .. 7 {
		day_of_week := i + 1
		// 2 Dec 2019 is Monday
		t := time.Time{
			year:   2019
			month:  12
			day:    2 + i
			hour:   0
			minute: 0
			second: 0
		}
		assert day_of_week == t.day_of_week()
	}
}

fn test_day_of_week_in_years_before_1() {
	// The proleptic Gregorian calendar, with year 0 for 1 BC and -1 for 2 BC:
	assert time.day_of_week(1, 1, 1) == 1 // Monday
	assert time.day_of_week(0, 12, 31) == 7
	assert time.day_of_week(0, 3, 1) == 3
	assert time.day_of_week(0, 2, 29) == 2
	assert time.day_of_week(0, 1, 1) == 6 // Saturday
	assert time.day_of_week(-1, 12, 31) == 5 // Friday
	assert time.day_of_week(-1, 1, 1) == 5
	assert time.day_of_week(-4, 1, 1) == 1
	assert time.day_of_week(-100, 1, 1) == 1
	assert time.day_of_week(-400, 3, 1) == 3
	assert time.day_of_week(-401, 12, 31) == 5
	t := time.Time{
		year:  0
		month: 1
		day:   1
	}
	assert t.day_of_week() == 6
	assert t.weekday_str() == 'Sat'
	assert t.long_weekday_str() == 'Saturday'
	assert t.custom_format('d c ddd') == '6 6 Sat'
	assert time.unix(-62167219200).day_of_week() == 6
}

fn test_day_of_week_and_week_of_year_repeat_every_400_years() {
	// 400 Gregorian years are 146097 days, which is 20871 whole weeks, so that the years
	// -800 .. 0 have to match the years 400 .. 1200.
	for year in -800 .. 1 {
		for month in 1 .. 13 {
			for day in 1 .. time.days_in_month(month, year)! + 1 {
				t := time.Time{
					year:  year
					month: month
					day:   day
				}
				later := time.Time{
					...t
					year: year + 1200
				}
				dow := t.day_of_week()
				assert dow >= 1 && dow <= 7, '${year} ${month} ${day}'
				assert dow == later.day_of_week(), '${year} ${month} ${day}'
				assert t.week_of_year() == later.week_of_year(), '${year} ${month} ${day}'
			}
		}
	}
}

fn test_day_of_week_follows_the_day_count() {
	// Walk the calendar one day at a time, from the year -800 to the Unix epoch and a year
	// past it. Each day has to be 1 day and 1 weekday after the previous one.
	mut days := time.days_from_unix_epoch(-800, 1, 1)
	mut dow := time.day_of_week(-800, 1, 1)
	for year in -800 .. 1971 {
		for month in 1 .. 13 {
			for day in 1 .. time.days_in_month(month, year)! + 1 {
				assert time.days_from_unix_epoch(year, month, day) == days, '${year} ${month} ${day}'
				assert time.day_of_week(year, month, day) == dow, '${year} ${month} ${day}'
				days++
				dow = dow % 7 + 1
			}
		}
	}
	// The walk ends on 1971-01-01, a Friday, 365 days after the epoch (a Thursday).
	assert days == 365
	assert dow == 5
	assert time.days_from_unix_epoch(1970, 1, 1) == 0
	assert time.day_of_week(1970, 1, 1) == 4
}

fn test_day_of_week_does_not_allocate() {
	// 11 Oct 2025 is a Saturday
	assert time.day_of_week(2025, 10, 11) == 6
	// the lookup table must not be heap allocated on every call
	mut sum := 0
	for _ in 0 .. 1000 {
		sum += time.day_of_week(2025, 10, 11)
	}
	before := gc_heap_usage().total_bytes
	for _ in 0 .. 10_000 {
		sum += time.day_of_week(2025, 10, 11)
	}
	assert sum == 11_000 * 6
	assert gc_heap_usage().total_bytes == before
}

fn test_week_of_year() {
	// As windows use msvcrt.dll, which `strftime` does not support %V, so skip test
	// TODO: newer version windows use ucrtbase.dll, which support %V
	$if !windows {
		for year in 2000 .. 2100 {
			mut t := time.new(time.Time{
				year:  year
				month: 12
				day:   20
			})

			// check from year.12.20 to next_year.1.8
			for _ in 0 .. 20 {
				assert t.strftime('%V') == '${t.week_of_year():02}', '${t}'
				t = t.add_days(1)
			}
		}
	}

	t1 := time.Time{
		year:  2025
		month: 3
		day:   3
	}
	assert t1.week_of_year() == 10
	assert t1.add_days(1).week_of_year() == 10
}

fn test_week_of_year_in_years_before_1() {
	// [year, month, day, ISO 8601 week], around the year boundaries at and below year 0
	dates := [
		[1, 1, 1, 1], // Monday
		[0, 12, 31, 52], // Sunday
		[0, 12, 25, 52], // Monday
		[0, 12, 24, 51],
		[0, 1, 3, 1], // Monday
		[0, 1, 2, 52],
		[0, 1, 1, 52], // Saturday, in the last week of the year -1
		[-1, 12, 31, 52],
		[-1, 12, 27, 52], // Monday
		[-1, 12, 26, 51],
		[-1, 1, 4, 1], // Monday
		[-1, 1, 3, 53],
		[-1, 1, 1, 53], // Friday, in the last week of the year -2, which has 53 weeks
		[-2, 12, 31, 53], // Thursday
		[-2, 12, 28, 53], // Monday
		[-2, 12, 27, 52],
		[-3, 1, 1, 1], // Wednesday
		[-4, 12, 31, 1], // Tuesday, in the first week of the year -3
		[-4, 12, 30, 1], // Monday
		[-4, 12, 29, 52],
		[-4, 1, 1, 1], // Monday
		[-5, 12, 31, 52],
		[-100, 1, 1, 1], // Monday
		[-101, 12, 31, 52],
		[-400, 3, 1, 9],
		[-400, 1, 1, 52], // Saturday
		[-401, 12, 31, 52],
	]
	for date in dates {
		t := time.Time{
			year:  date[0]
			month: date[1]
			day:   date[2]
		}
		assert t.week_of_year() == date[3], '${date}'
		assert t.custom_format('w ww') == '${date[3]} ${date[3]:02}', '${date}'
	}
}

fn test_year_day() {
	// testing if December 31st in a leap year is numbered as 366
	assert time.parse('2024-12-31 20:00:00')!.year_day() == 366

	// testing December 31st's number in a non leap year
	assert time.parse('2025-12-31 20:00:00')!.year_day() == 365

	assert time.parse('2024-02-28 20:00:00')!.year_day() == 59
	assert time.parse('2024-02-29 20:00:00')!.year_day() == 60
	assert time.parse('2024-03-01 20:00:00')!.year_day() == 61
	assert time.parse('2024-03-02 20:00:00')!.year_day() == 62

	assert time.parse('2025-02-28 20:00:00')!.year_day() == 59
	assert time.parse('2025-03-01 20:00:00')!.year_day() == 60

	assert time.parse('2024-01-01 20:00:00')!.year_day() == 1
	assert time.parse('2025-01-01 20:00:00')!.year_day() == 1
}

fn test_weekday_str() {
	day_names := ['Mon', 'Tue', 'Wed', 'Thu', 'Fri', 'Sat', 'Sun']
	for i, name in day_names {
		// 2 Dec 2019 is Monday
		t := time.Time{
			year:   2019
			month:  12
			day:    2 + i
			hour:   0
			minute: 0
			second: 0
		}
		assert t.weekday_str() == name
	}
}

fn test_add() {
	d_seconds := 3
	d_nanoseconds := 13
	duration := time.Duration(i64(d_seconds) * time.second + d_nanoseconds * time.nanosecond)
	// dump(duration.debug())
	t1 := local_time_to_test
	// dump(t1.debug())
	t2 := local_time_to_test.add(duration)
	// dump(t2.debug())
	assert t2.second == t1.second + d_seconds
	assert t2.nanosecond == t1.nanosecond + d_nanoseconds
	assert t2.unix() == t1.unix() + d_seconds
	assert t2.is_local == t1.is_local

	t3 := local_time_to_test.add(-duration)
	// dump(t3.debug())
	assert t3.second == t1.second - d_seconds
	assert t3.nanosecond == t1.nanosecond - d_nanoseconds
	assert t3.unix() == t1.unix() - d_seconds
	assert t3.is_local == t1.is_local

	t4 := local_time_to_test.as_local()
	// dump(t4.debug())
	t5 := t4.add(duration)
	// dump(t5.debug())
	assert t5.is_local == t4.is_local

	t := time.Time{
		year:  2024
		month: 4
		day:   3
	}
	t_5am := t.add(time.hour * 5)
	assert t_5am.hour == 5
	next_day := t_5am.add_days(1)
	assert next_day.day == 4 && next_day.day == t_5am.day + 1
	assert next_day.year == t_5am.year && next_day.month == t.month
	assert next_day.month == t_5am.month && next_day.month == t.month
	assert next_day.hour == t_5am.hour && next_day.month == t.month
}

fn test_add_days() {
	num_of_days := 3
	t := local_time_to_test.add_days(num_of_days)
	assert t.day == local_time_to_test.day + num_of_days
	assert t.unix() == local_time_to_test.unix() + 86400 * num_of_days
}

fn test_str() {
	assert '1980-07-11 21:23:42' == local_time_to_test.str()

	assert '1980-07-11 21:23:42' == utc_time_to_test.str()
}

// not optimal test but will find obvious bugs
fn test_now() {
	now := time.now()
	// The year the test was built
	assert now.year >= 2020
	assert now.month > 0
	assert now.month <= 12
	assert now.minute >= 0
	assert now.minute < 60
	assert now.second >= 0
	assert now.second <= 60 // <= 60 cause of leap seconds
	assert now.nanosecond >= 0
	assert now.nanosecond < time.second
}

fn test_utc() {
	now := time.utc()
	// The year the test was built
	// dump(now.debug())
	assert now.year >= 2020
	assert now.month > 0
	assert now.month <= 12
	assert now.minute >= 0
	assert now.minute < 60
	assert now.second >= 0
	assert now.second <= 60 // <= 60 cause of leap seconds
	assert now.nanosecond >= 0
	assert now.nanosecond < time.second
}

fn test_unix_time() {
	t1 := time.utc()
	// Allow about 50 ms for platforms with a coarse wall clock.
	tick := 3 * time.millisecond
	mut t2 := t1
	for _ in 0 .. 17 {
		time.sleep(tick)
		t2 = time.utc()
		if t2 - t1 >= tick {
			break
		}
	}
	eprintln('  t1: ${t1}')
	eprintln('  t2: ${t2}')
	ut1 := t1.unix()
	ut2 := t2.unix()
	eprintln(' ut1: ${ut1}')
	eprintln(' ut2: ${ut2}')
	assert ut2 - ut1 < 2

	utm1 := t1.unix_milli()
	utm2 := t2.unix_milli()
	eprintln('utm1: ${utm1}')
	eprintln('utm2: ${utm2}')
	assert (utm1 - ut1 * 1000) < 1000
	assert (utm2 - ut2 * 1000) < 1000

	assert utm2 - utm1 > 2
	assert utm2 - utm1 < 999
}

fn test_offset() {
	u := time.utc()
	n := time.now()

	mut diff_seconds := 0
	if u.day != n.day {
		if u.day > n.day {
			diff_seconds = int(math.abs(((u.hour * 60 + u.minute) - (n.hour * 60 + n.minute)) * 60)) - 86400
		} else {
			diff_seconds = 86400 - int(math.abs(((u.hour * 60 + u.minute) - (n.hour * 60 + n.minute)) * 60))
		}
		if math.abs(u.day - n.day) > 1 { // different month
			diff_seconds = diff_seconds * -1
		}
	} else { // same day
		diff_seconds = ((n.hour * 60 + n.minute) - (u.hour * 60 + u.minute)) * 60
	}

	assert diff_seconds == time.offset()
}

fn test_since() {
	t1 := time.now().add(-39 * time.millisecond)
	d1 := time.since(t1)
	assert d1 >= 39 * time.millisecond
	// Allow extra ticks on platforms with a coarse wall clock.
	mut d2 := d1
	for _ in 0 .. 50 {
		time.sleep(time.millisecond)
		d2 = time.since(t1)
		if d2 - d1 >= time.millisecond {
			break
		}
	}
	assert d2 - d1 >= time.millisecond
}

// issue relate https://github.com/vlang/v/issues/13828
// problem: the local method add 2h on the time in a Linux machine
// the other machine are not tested in a local env
fn test_recursive_local_call() {
	now_tm := time.now()
	assert now_tm.str() == now_tm.local().str()
	assert now_tm.local().str() == now_tm.local().local().str()
}

fn test_strftime() {
	assert '1980 July 11 21:23:42' == local_time_to_test.strftime('%Y %B %d %H:%M:%S')

	assert '1980 July 11' == utc_time_to_test.strftime('%Y %B %d')
}

fn test_strftime_uses_fields_when_unix_is_not_cached() {
	t := time.Time{
		year:  2024
		month: 1
		day:   2
		hour:  3
	}
	assert t.strftime('%Y-%m-%d %H:%M:%S') == '2024-01-02 03:00:00'
}

fn test_add_seconds_to_time() {
	now_tm := time.now()
	future_tm := now_tm.add_seconds(60)
	assert now_tm.unix() < future_tm.unix()
}

fn test_plus_equals_duration() {
	mut d := time.second
	d += time.second
	assert d == 2 * time.second
}

fn test_parse_three_letters_month() {
	tm := time.now()
	format := 'MMM DD HH:mm:ss YYYY'
	tm_s := tm.custom_format(format)
	tm_tm := time.parse_format(tm_s, format)!
	assert tm_tm.month == tm.month
}

fn test_parse_ordinal_weekday_d() {
	format := 'd MMM DD HH:mm:ss YYYY'
	dt := '0 Jan 01 00:00:00 1970'
	tm := time.parse_format(dt, format)!
	tm_s := tm.custom_format(format)
	assert tm_s == '4 Jan 01 00:00:00 1970'
}

fn test_parse_ordinal_weekday_c() {
	format := 'c MMM DD HH:mm:ss YYYY'
	dt := '7 Jan 01 00:00:00 1970'
	tm := time.parse_format(dt, format)!
	tm_s := tm.custom_format(format)
	assert tm_s == '4 Jan 01 00:00:00 1970'
}

fn test_parse_two_letters_weekday() {
	format := 'dd MMM DD HH:mm:ss YYYY'
	dt := 'Su Jan 01 00:00:00 1970'
	tm := time.parse_format(dt, format)!
	tm_s := tm.custom_format(format)
	assert tm_s == 'Th Jan 01 00:00:00 1970'
}

fn test_parse_three_letters_weekday() {
	format := 'ddd MMM DD HH:mm:ss YYYY'
	dt := 'Sun Jan 01 00:00:00 1970'
	tm := time.parse_format(dt, format)!
	tm_s := tm.custom_format(format)
	assert tm_s == 'Thu Jan 01 00:00:00 1970'
}

fn test_parse_weekday() {
	format := 'dddd MMM DD HH:mm:ss YYYY'
	dt := 'Sunday Jan 01 00:00:00 1970'
	tm := time.parse_format(dt, format)!
	tm_s := tm.custom_format(format)
	assert tm_s == 'Thursday Jan 01 00:00:00 1970'
}

fn test_empty_time() {
	t := time.Time{}
	// 0000-01-01 00:00:00 UTC; the year 0 is a leap year, 366 days before 0001-01-01
	assert t.unix() == -62167219200
	assert time.unix(t.unix()).format_rfc3339() == '0000-01-01T00:00:00.000Z'
	assert t.format_rfc3339() == '0000-01-01T00:00:00.000Z'
	assert t == time.parse_rfc3339(t.format_rfc3339())!
	assert t.custom_format('MMMM YYYY') == 'January 0000'
}

fn test_pre_epoch_unix_calculation() {
	assert time.new(time.Time{}).unix() == -62167219200
	assert time.new(
		year:  1
		month: 1
		day:   1
	).unix() == -62135596800
	assert time.parse_rfc3339('0001-01-01T00:00:00Z')!.unix() == -62135596800
	t := time.Time{}
	assert t.is_zero()
	// assert t.unix() == -62169984000
	assert t.custom_format('MMMM YYYY') == 'January 0000'
}

fn test_is_zero() {
	assert time.Time{}.is_zero()
	assert !time.unix(0).is_zero()
	assert !time.new(year: 2024).is_zero()
	assert !time.Time{
		is_local: true
	}.is_zero()
}

fn test_unix_now() {
	before := time.utc().unix()
	un := time.unix_now()
	after := time.utc().unix()
	// second resolution: allow the boundary tick in either direction
	assert un >= before - 1
	assert un <= after + 1
}
