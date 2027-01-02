import time

fn test_duration_str() {
	assert time.Duration(1 * time.nanosecond).str() == '1ns'
	assert time.Duration(999 * time.nanosecond).str() == '999ns'
	assert time.Duration(1000 * time.nanosecond).str() == '1.000us'

	assert time.Duration(1 * time.microsecond).str() == '1.000us'
	assert time.Duration(999 * time.microsecond).str() == '999.000us'
	assert time.Duration(1000 * time.microsecond).str() == '1.000ms'

	assert time.Duration(1 * time.second).str() == '1.000s'
	assert time.Duration(999 * time.second).str() == '16:39.000'
	assert time.Duration(1000 * time.second).str() == '16:40.000'

	assert time.Duration(1 * time.minute).str() == '1:00.000'
	assert time.Duration(999 * time.minute).str() == '16:39:00'
	assert time.Duration(1000 * time.minute).str() == '16:40:00'

	assert time.Duration(1 * time.hour).str() == '1:00:00'
	assert time.Duration(999 * time.hour).str() == '999:00:00'
	assert time.Duration(1000 * time.hour).str() == '1000:00:00'

	assert time.Duration(1 * time.microsecond + 7 * time.nanosecond).str() == '1.007us'

	assert time.Duration(1 * time.second + 5 * time.nanosecond).str() == '1.000s'
	assert time.Duration(1 * time.second + 5 * time.microsecond).str() == '1.000s'
	assert time.Duration(1 * time.second + 5 * time.millisecond).str() == '1.005s'

	assert time.Duration(1 * time.hour + 5 * time.millisecond).str() == '1:00:00'
	assert time.Duration(1 * time.hour + 5 * time.second).str() == '1:00:05'
	assert time.Duration(168 * time.hour + 5 * time.minute + 7 * time.second).str() == '168:05:07'
}

fn test_negative_duration() {
	now := time.parse('2000-01-01 10:00:00')!
	later := time.parse('2000-01-01 11:00:00')!
	duration := now - later
	assert time.Duration(-1 * time.hour) == duration
	assert duration.str() == '-1:00:00'
}

fn test_duration_debug() {
	assert time.Duration(0).debug() == 'Duration: 0s'
	assert time.Duration(min_i64).debug() == 'Duration: - 106751days, 23h, 47m, 16s, 854ms, 775us, 808ns'
	assert time.Duration(max_i64).debug() == 'Duration: 106751days, 23h, 47m, 16s, 854ms, 775us, 807ns'
	assert time.Duration(1 * time.nanosecond).debug() == 'Duration: 1ns'
	assert time.Duration(169 * time.hour + 5 * time.minute + 7 * time.second).debug() == 'Duration: 7days, 1h, 5m, 7s'
	assert (-time.Duration(169 * time.hour + 5 * time.minute + 7 * time.second)).debug() == 'Duration: - 7days, 1h, 5m, 7s'
}

fn test_duration_debug_whole_units() {
	assert time.Duration(24 * time.hour).debug() == 'Duration: 1days'
	assert time.hour.debug() == 'Duration: 1h'
	assert time.minute.debug() == 'Duration: 1m'
	assert time.second.debug() == 'Duration: 1s'
	assert time.millisecond.debug() == 'Duration: 1ms'
	assert time.microsecond.debug() == 'Duration: 1us'
	assert time.Duration(2 * time.hour + time.second).debug() == 'Duration: 2h, 1s'
	assert time.Duration(-(time.hour + time.minute)).debug() == 'Duration: - 1h, 1m'
}

fn test_duration_times() {
	assert time.second.times(2) == 2 * time.second
	assert time.minute.times(0.5) == 30 * time.second
	assert time.minute.times(-1.5) == -90 * time.second
}

fn test_duration_minimum_str() {
	assert time.Duration(i64(-9223372036854775807) - 1).str() == '-2562047:47:16'
	assert time.Duration(-9223372036854775807).str() == '-2562047:47:16'
	assert time.Duration(-1).str() == '-1ns'
	assert time.Duration(-1001).str() == '-1.001us'
	assert time.Duration(-1000001).str() == '-1.000ms'
	assert time.Duration(-1000000001).str() == '-1.000s'
	assert time.Duration(-60001000000).str() == '-1:00.001'
	assert time.Duration(-3601000000000).str() == '-1:00:01'
	assert time.Duration(0).str() == '0ns'
}

fn test_duration_maximum_str() {
	maximum := time.Duration(9223372036854775807)
	assert maximum.str() == '2562047:47:16'
	assert time.infinite == maximum
	assert time.infinite.str() == maximum.str()
	assert time.Duration(9223372036854775806).str() == '2562047:47:16'
	assert time.Duration(0).str() == '0ns'
}

// The expected values are in nanoseconds. They are what Go's `time.ParseDuration` returns
// for the same strings.
const accepted = {
	// the strings from https://github.com/vlang/v/issues/29938
	'1h':                                          i64(3_600_000_000_000)
	'1h30m':                                       5_400_000_000_000
	'1.5h':                                        5_400_000_000_000
	'-5m':                                         -300_000_000_000
	'+3s':                                         3_000_000_000
	'300ms':                                       300_000_000
	'1µs':                                         1_000
	'1us':                                         1_000
	'1ns':                                         1
	'1.000000001s':                                1_000_000_001
	'.5s':                                         500_000_000
	'1.s':                                         1_000_000_000
	'+0':                                          0
	'-0':                                          0
	'0':                                           0
	'0s':                                          0
	'0.0s':                                        0
	'-0s':                                         0
	// all the units; the micro sign U+00B5, and the Greek small letter mu U+03BC look the same
	'10ns':                                        10
	'11us':                                        11_000
	'12\u00b5s':                                   12_000
	'12\u03bcs':                                   12_000
	'13ms':                                        13_000_000
	'14s':                                         14_000_000_000
	'15m':                                         900_000_000_000
	'16h':                                         57_600_000_000_000
	// signs
	'+5s':                                         5_000_000_000
	'-5s':                                         -5_000_000_000
	'+1h30m':                                      5_400_000_000_000
	'-1h30m':                                      -5_400_000_000_000
	// fractions; what is less than a nanosecond is cut off
	'5.0s':                                        5_000_000_000
	'5.6s':                                        5_600_000_000
	'5.s':                                         5_000_000_000
	'1.004s':                                      1_004_000_000
	'1.0040s':                                     1_004_000_000
	'100.00100s':                                  100_001_000_000
	'0.5h':                                        1_800_000_000_000
	'0.25m':                                       15_000_000_000
	'1.5ms':                                       1_500_000
	'1.5us':                                       1_500
	'1.5ns':                                       1
	'0.9ns':                                       0
	'.001us':                                      1
	'0.000000001s':                                1
	'0.0000000001s':                               0
	'1.999999999s':                                1_999_999_999
	'0.000000001h':                                3_600
	'-.5s':                                        -500_000_000
	'+.5s':                                        500_000_000
	'-0.000h':                                     0
	// several components, in a descending order, in an ascending order, and with repeated units
	'1h1m1.5s':                                    3_661_500_000_000
	'2h45m30.5s':                                  9_930_500_000_000
	'39h9m14.425s':                                140_954_425_000_000
	'-2m3.4s':                                     -123_400_000_000
	'10.5s4m':                                     250_500_000_000
	'1h2m3s4ms5us6ns':                             3_723_004_005_006
	'6ns5us4ms3s2m1h':                             3_723_004_005_006
	'1s1s':                                        2_000_000_000
	'1h1h1h':                                      10_800_000_000_000
	'1.5h1.5h':                                    10_800_000_000_000
	'1ms1\u00b5s1\u03bcs1us':                      1_003_000
	'0h0m0s':                                      0
	'000005s':                                     5_000_000_000
	// more fraction digits than the result has room for
	'0.3333333333333333333h':                      1_200_000_000_000
	'0.100000000000000000000h':                    360_000_000_000
	'1.0000000000000000000000000000001s':          1_000_000_000
	// 2^53 + 1, which an f64 can not hold
	'9007199254740993ns':                          9_007_199_254_740_993
	// the limits of the i64 range of nanoseconds
	'9223372036854775807ns':                       max_i64
	'+9223372036854775807ns':                      max_i64
	'-9223372036854775807ns':                      -max_i64
	'-9223372036854775808ns':                      min_i64
	'9223372036854775.807us':                      max_i64
	'-9223372036854775.808us':                     min_i64
	'9223372036s854ms775us807ns':                  max_i64
	'-9223372036s854ms775us808ns':                 min_i64
	'2562047h47m16.854775807s':                    max_i64
	'-2562047h47m16.854775808s':                   min_i64
	'4611686018427387904ns4611686018427387903ns':  max_i64
	'-4611686018427387904ns4611686018427387904ns': min_i64
	'-9223372036854775807ns1ns':                   min_i64
	'2562047h':                                    9_223_369_200_000_000_000
	'-2562047h':                                   -9_223_369_200_000_000_000
	'153722867m':                                  9_223_372_020_000_000_000
	'9223372036s':                                 9_223_372_036_000_000_000
	'9223372036854ms':                             9_223_372_036_854_000_000
	'9223372036854775us':                          9_223_372_036_854_775_000
}

// Strings that are not durations, and durations that do not fit in an i64 of nanoseconds.
const invalid = [
	'',
	'-',
	'+',
	'.',
	'-.',
	'+.',
	'.s',
	'-.s',
	'+.s',
	'..5s',
	's',
	'ms',
	'h1',
	'abc',
	'inf',
	'-inf',
	'--5s',
	'+-5s',
	'-+5s',
	'++5s',
	' ',
	' 1h',
	'\t1s',
	// one more than the largest duration, and one less than the smallest one
	'9223372036854775808ns',
	'+9223372036854775808ns',
	'-9223372036854775809ns',
	'9223372036854775.808us',
	'-9223372036854775.809us',
	'9223372036854ms775us808ns',
	'2562047h47m16.854775808s',
	'-2562047h47m16.854775809s',
	'9223372036854775807ns1ns',
	'-9223372036854775808ns1ns',
	'4611686018427387904ns4611686018427387904ns',
	// a single component that is too large for its unit
	'2562048h',
	'-2562048h',
	'2562047.99h',
	'9223373h',
	'153722868m',
	'9223372037s',
	'9223372036855ms',
	'9223372036854776us',
	// numbers that do not fit in 64 bits
	'18446744073709551615ns',
	'18446744073709551616ns',
	'100000000000000000000ns',
	'99999999999999999999h',
	// 2^63 ns + 2^63 ns must not wrap around to 0, which is what Go returns for these two
	'9223372036854775808ns9223372036854775808ns',
	'-9223372036854775808ns9223372036854775808ns',
]

// Numbers that are not followed by a unit. Only a single `0` can stand alone.
const without_unit = ['5', '1h30', '1h30m5', '1.5', '.5', '1.', '00', '+00', '0.', '0.0', '1.5.5s',
	'1..s']

// Strings with something else in the place of a unit, and what is reported as the unknown unit.
const with_unknown_unit = {
	'5x':       'x'
	'1S':       'S'
	'1e3s':     'e'
	'1E3s':     'E'
	'1e-3s':    'e-'
	'1d':       'd'
	'1w':       'w'
	'1y':       'y'
	'1H':       'H'
	'1M':       'M'
	'1MS':      'MS'
	'1Ms':      'Ms'
	'1mS':      'mS'
	'1min':     'min'
	'1sec':     'sec'
	'1hr':      'hr'
	'1hs':      'hs'
	'1\u00b5':  '\u00b5'
	'1\u03bc':  '\u03bc'
	'1\u00b5S': '\u00b5S'
	'0x10s':    'x'
	'1_000s':   '_'
	'1,5s':     ','
	'5s-':      's-'
	'1h-30m':   'h-'
	'1h+30m':   'h+'
	'1 s':      ' s'
	'1h 30m':   'h '
	'1h ':      'h '
	'1s\n':     's\n'
	// the forms that `Duration.str()` uses for a minute or more
	'2:33.015': ':'
	'1:30:00':  ':'
	'-1:30:00': ':'
}

// parse_result returns either the parsed nanoseconds, or the error message for `input`.
fn parse_result(input string) string {
	d := time.parse_duration(input) or { return err.msg() }
	return d.nanoseconds().str()
}

fn test_calendar_duration_fraction_precision() ! {
	assert time.parse_calendar_duration('PT0.123456789S')!.time_part() == 123456789 * time.nanosecond
	assert time.parse_calendar_duration('PT0,1S')!.time_part() == 100 * time.millisecond
	for value in ['PT0.1234567891S', 'PT0,1234567891S', 'PT0.12345678901234567890123S'] {
		if _ := time.parse_calendar_duration(value) {
			assert false, value
		}
	}
}

fn test_parse_duration_accepted() {
	for input, nanoseconds in accepted {
		assert parse_result(input) == nanoseconds.str(), 'input: `${input}`'
	}
	assert time.parse_duration('1h30m')! == time.hour + 30 * time.minute
	assert time.parse_duration('-1.5s')! == -1500 * time.millisecond
	assert time.parse_duration('2h45m30.5s')! == 2 * time.hour + 45 * time.minute +
		30 * time.second + 500 * time.millisecond
	assert time.parse_duration('-9223372036854775808ns')!.nanoseconds() == min_i64
	assert time.parse_duration('1\u00b5s')! == time.microsecond
	assert time.parse_duration('1\u03bcs')! == time.microsecond
}

fn test_parse_duration_invalid() {
	for input in invalid {
		assert parse_result(input) == 'invalid duration: "${input}"'
	}
}

fn test_parse_duration_without_unit() {
	for input in without_unit {
		assert parse_result(input) == 'missing unit in duration: "${input}"'
	}
}

fn test_parse_duration_with_unknown_unit() {
	for input, unit in with_unknown_unit {
		assert parse_result(input) == 'unknown unit "${unit}" in duration: "${input}"'
	}
}

// Below a minute, `Duration.str()` writes a number with a unit, which parse_duration reads back.
// It keeps 3 digits after the dot, so only durations without smaller parts round trip exactly.
fn test_parse_duration_of_duration_str() {
	for d in [time.Duration(0), time.nanosecond, 234 * time.nanosecond, 999 * time.nanosecond,
		time.microsecond, 7 * time.microsecond + 234 * time.nanosecond, 999_999 * time.nanosecond,
		time.millisecond, 15 * time.millisecond + 7 * time.microsecond, 999_999 * time.microsecond,
		time.second, 33 * time.second + 15 * time.millisecond, 59 * time.second +
			999 * time.millisecond] {
		assert time.parse_duration(d.str())! == d, 'd.str(): ${d.str()}'
		assert time.parse_duration((-d).str())! == -d, '(-d).str(): ${(-d).str()}'
	}
	assert time.Duration(time.second + 5 * time.microsecond).str() == '1.000s'
	assert time.parse_duration('1.000s')! == time.second
}

fn test_stopwatch_works_as_intended() {
	mut sw := time.new_stopwatch()
	// sample code that you want to measure:
	println('Hello world')
	time.sleep(1 * time.millisecond)

	println('Greeting the world took: ${sw.elapsed().nanoseconds()}ns')
	assert sw.elapsed().nanoseconds() > 0
}

fn test_stopwatch_time_between_pause_and_start_should_be_skipped_in_elapsed() {
	// Backdate the active intervals and allow for actual scheduling delays.
	interval := 10 * time.millisecond
	mut reference := time.new_stopwatch()
	mut sw := time.new_stopwatch()
	sw.start -= u64(interval)
	first := sw.elapsed()
	assert first >= interval

	sw.pause()
	paused := sw.elapsed()
	assert paused >= first
	assert paused <= interval + reference.elapsed()
	time.sleep(time.millisecond)
	assert sw.elapsed() == paused

	reference.restart()
	sw.start()
	sw.start -= u64(interval)
	resumed := sw.elapsed()
	assert resumed >= paused + interval
	assert resumed <= paused + interval + reference.elapsed()
}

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

const time_to_test = time.Time{
	year:   1980
	month:  7
	day:    11
	hour:   21
	minute: 23
	second: 42
}

fn test_now_format() {
	t := time.now()
	u := t.unix()
	assert t.format() == time.unix(int(u)).utc_to_local().format()
}

fn test_format() {
	assert '11.07.1980 21:23' == time_to_test.get_fmt_str(.dot, .hhmm24, .ddmmyyyy)
}

fn test_hhmm() {
	assert '21:23' == time_to_test.hhmm()
}

fn test_hhmm12() {
	assert '9:23 p.m.' == time_to_test.hhmm12()
}

fn test_hhmmss() {
	assert '21:23:42' == time_to_test.hhmmss()
}

fn test_ymmdd() {
	assert '1980-07-11' == time_to_test.ymmdd()
}

fn test_ddmmy() {
	assert '11.07.1980' == time_to_test.ddmmy()
}

fn test_md() {
	assert 'Jul 11' == time_to_test.md()
}

fn test_get_fmt_time_str() {
	assert '21:23:42' == time_to_test.get_fmt_time_str(.hhmmss24)
	assert '21:23' == time_to_test.get_fmt_time_str(.hhmm24)
	assert '9:23:42 p.m.' == time_to_test.get_fmt_time_str(.hhmmss12)
	assert '9:23 p.m.' == time_to_test.get_fmt_time_str(.hhmm12)
}

fn test_get_fmt_time_str_nano_keeps_nine_digits() {
	assert time.Time{ nanosecond: 123 }.get_fmt_time_str(.hhmmss24_nano) == '00:00:00.000000123'
	assert time.Time{
		hour:       1
		minute:     2
		second:     3
		nanosecond: 456789
	}.get_fmt_time_str(.hhmmss24_nano) == '01:02:03.000456789'
}

fn test_get_fmt_date_str() {
	assert '11.07.1980' == time_to_test.get_fmt_date_str(.dot, .ddmmyyyy)
	assert '11/07/1980' == time_to_test.get_fmt_date_str(.slash, .ddmmyyyy)
	assert '11-07-1980' == time_to_test.get_fmt_date_str(.hyphen, .ddmmyyyy)
	assert '11 07 1980' == time_to_test.get_fmt_date_str(.space, .ddmmyyyy)
	assert '07.11.1980' == time_to_test.get_fmt_date_str(.dot, .mmddyyyy)
	assert '07/11/1980' == time_to_test.get_fmt_date_str(.slash, .mmddyyyy)
	assert '07-11-1980' == time_to_test.get_fmt_date_str(.hyphen, .mmddyyyy)
	assert '07 11 1980' == time_to_test.get_fmt_date_str(.space, .mmddyyyy)
	assert '11.07.80' == time_to_test.get_fmt_date_str(.dot, .ddmmyy)
	assert '11/07/80' == time_to_test.get_fmt_date_str(.slash, .ddmmyy)
	assert '11-07-80' == time_to_test.get_fmt_date_str(.hyphen, .ddmmyy)
	assert '11 07 80' == time_to_test.get_fmt_date_str(.space, .ddmmyy)
	assert '07.11.80' == time_to_test.get_fmt_date_str(.dot, .mmddyy)
	assert '07/11/80' == time_to_test.get_fmt_date_str(.slash, .mmddyy)
	assert '07-11-80' == time_to_test.get_fmt_date_str(.hyphen, .mmddyy)
	assert '07 11 80' == time_to_test.get_fmt_date_str(.space, .mmddyy)
	assert 'Jul 11' == time_to_test.get_fmt_date_str(.space, .mmmd)
	assert 'Jul 11' == time_to_test.get_fmt_date_str(.space, .mmmdd)
	assert 'Jul 11 80' == time_to_test.get_fmt_date_str(.space, .mmmddyy)
	assert 'Jul 11 1980' == time_to_test.get_fmt_date_str(.space, .mmmddyyyy)
	assert '1980-07-11' == time_to_test.get_fmt_date_str(.hyphen, .yyyymmdd)
	assert '80.07.11' == time_to_test.get_fmt_date_str(.dot, .yymmdd)
}

fn test_get_fmt_str() {
	// Since get_fmt_time_str and get_fmt_date_str do have comprehensive
	// tests I don't want to exaggerate here with all possible
	// combinations.
	assert '11.07.1980 21:23:42' == time_to_test.get_fmt_str(.dot, .hhmmss24, .ddmmyyyy)
}

fn test_http_header_string() {
	assert 'Fri, 11 Jul 1980 21:23:42 GMT' == time_to_test.http_header_string()
}

fn test_write_http_header() {
	// fixed array, at an offset (a cached `Date: ...\r\n` line)
	mut line := [37]u8{}
	unsafe { time_to_test.write_http_header(&line[6], 31)! }
	assert line[6..35].bytestr() == 'Fri, 11 Jul 1980 21:23:42 GMT'
	// dynamic array, at an offset
	mut buf := []u8{len: 40}
	unsafe { time_to_test.write_http_header(&buf[5], buf.len - 5)! }
	assert buf[5..34].bytestr() == 'Fri, 11 Jul 1980 21:23:42 GMT'
	// a too-small destination is refused and left untouched
	mut small := [28]u8{}
	mut refused := false
	unsafe { time_to_test.write_http_header(&small[0], small.len) or { refused = true } }
	assert refused
	for b in small {
		assert b == 0
	}
	assert time.http_date_len == 29
	// a degenerate Time (zero month) keeps smonth()'s historical '---' fallback
	mut zero_buf := []u8{}
	time.Time{}.push_to_http_header(mut zero_buf)
	assert zero_buf.bytestr().contains('---')
}

fn test_push_to_http_header() {
	mut http1_1_buffer := 'HTTP/1.1 200 OK\r\nDate: '.bytes()
	time_to_test.push_to_http_header(mut http1_1_buffer)

	assert http1_1_buffer.bytestr() == 'HTTP/1.1 200 OK\r\nDate: Fri, 11 Jul 1980 21:23:42 GMT'
}

fn test_update_http_header() {
	mut buf := [29]u8{}
	// every bucket rollover, checked against the full formatter as oracle:
	// seed, +1s, :59, minute rollover, hour rollover, day rollover, a jump
	// forward, a jump backward across years, and forward again
	seq := [i64(1735689600), 1735689601, 1735689659, 1735689660, 1735693199, 1735693200, 1735775999,
		1735776000, 1740787199, 999999999, 1000000000]
	mut last := i64(0)
	for u in seq {
		unsafe { time.update_http_header(&buf[0], 29, last, u)! }
		assert buf[..].bytestr() == time.unix(u).http_header_string(), 'mismatch at unix=${u}'
		last = u
	}
	// a too-small destination is refused
	mut refused := false
	unsafe { time.update_http_header(&buf[0], 28, last, last + 1) or { refused = true } }
	assert refused
}

fn test_parse_format_rejects_trailing_input() {
	for suffix in ['xyz', ' ', '\n', '0'] {
		time.parse_format('2024-07-15${suffix}', 'YYYY-MM-DD') or {
			assert err.msg().contains('extra text: ${suffix}')
			continue
		}
		assert false, 'trailing input ${suffix} must be rejected'
	}
}

fn test_parse_format_consumes_literals_and_complete_input() {
	t := time.parse_format('2024-07-15--', 'YYYY-MM-DD--')!
	assert t.year == 2024 && t.month == 7 && t.day == 15
	assert time.parse_format('2024', 'YYYY')!.year == 2024
	time.parse_format('2024', '') or {
		assert err.msg().contains('extra text: 2024')
		return
	}
	assert false, 'an empty format cannot consume nonempty input'
}

const day_of_month_formats = ['D', 'DD']!

fn test_parse_format_day_31_defaults_to_january() {
	for format in day_of_month_formats {
		parsed := time.parse_format('31', format)!
		assert parsed.month == 1 && parsed.day == 31
	}
	parsed := time.parse_format('2024 31', 'YYYY DD')!
	assert parsed.year == 2024 && parsed.month == 1 && parsed.day == 31
}

const months_without_day_31 = [2, 4, 6, 9, 11]!
const months_with_day_31 = [1, 3, 5, 7, 8, 10, 12]!

fn test_parse_format_day_31_rejects_explicit_short_months() {
	for month in months_without_day_31 {
		time.parse_format('2024-${month:02}-31', 'YYYY-MM-DD') or { continue }
		assert false, 'month ${month} does not have 31 days'
	}
	for month in months_with_day_31 {
		assert time.parse_format('2024-${month:02}-31', 'YYYY-MM-DD')!.day == 31
	}
}

fn test_parse_format_preserves_february_validation() {
	assert time.parse_format('2024-02-29', 'YYYY-MM-DD')!.day == 29
	for date, days in {
		'2023-02-29': 28
		'2024-02-30': 29
	} {
		if _ := time.parse_format(date, 'YYYY-MM-DD') {
			assert false, '${date} is not a valid date'
		} else {
			assert err.msg().contains('February has only ${days} days')
		}
	}
}

fn test_parse_format_terminal_month_names() {
	for i, month in time.long_months {
		assert time.parse_format(month, 'MMMM')!.month == i + 1
		assert time.parse_format(month[..3], 'MMM')!.month == i + 1
		assert time.parse_format('2024 ${month}', 'YYYY MMMM')!.month == i + 1
		assert time.parse_format('2024 ${month[..3]}', 'YYYY MMM')!.month == i + 1
	}
}

fn test_parse_format_terminal_weekday_names() {
	for day in time.long_days {
		for format, name in {
			'dddd': day
			'ddd':  day[..3]
			'dd':   day[..2]
		} {
			assert time.parse_format(name, format)!.day == 1
			parsed := time.parse_format('2024-07-15 ${name}', 'YYYY-MM-DD ${format}')!
			assert parsed.year == 2024 && parsed.month == 7 && parsed.day == 15
		}
	}
}

const invalid_month_names = ['Ju', 'Jux', 'Januar']!

fn test_parse_format_rejects_incomplete_terminal_names() {
	for name in invalid_month_names {
		time.parse_format(name, 'MMMM') or { continue }
		assert false, 'invalid month name ${name} must be rejected'
	}
	for format, name in {
		'dddd': 'Monda'
		'ddd':  'Mo'
		'dd':   'M'
	} {
		time.parse_format(name, format) or { continue }
		assert false, 'incomplete weekday name ${name} must be rejected'
	}
}

const meridiem_markers = ['AM', 'PM', 'am', 'pm']!
const meridiem_hour_tokens = ['h', 'hh']!

fn test_parse_format_meridiem_hours() {
	for hour in 1 .. 13 {
		for marker in meridiem_markers {
			token := if marker in ['AM', 'PM'] { 'A' } else { 'a' }
			expected := hour % 12 + if marker in ['PM', 'pm'] { 12 } else { 0 }
			for hour_token in meridiem_hour_tokens {
				input_hour := if hour_token == 'hh' { '${hour:02}' } else { hour.str() }
				parsed := time.parse_format('${input_hour}:30:45${marker}', '${hour_token}:mm:ss${token}')!
				assert parsed.hour == expected && parsed.minute == 30 && parsed.second == 45
			}
		}
	}
}

fn test_parse_format_meridiem_before_hour() {
	assert time.parse_format('PM 02:30', 'A hh:mm')!.hour == 14
	assert time.parse_format('am 12:00', 'a hh:mm')!.hour == 0
}

const invalid_meridiem_times = ['12:00:00A', '12:00:00XM', '00:00:00AM', '13:00:00PM', '12:00:00am']!

fn test_parse_format_rejects_invalid_meridiem() {
	for input in invalid_meridiem_times {
		time.parse_format(input, 'hh:mm:ssA') or { continue }
		assert false, 'invalid meridiem time ${input} must be rejected'
	}
	time.parse_format('12:00:00AM', 'hh:mm:ssa') or { return }
	assert false, 'lowercase meridiem requires lowercase input'
}

fn test_parse_format_preserves_unmarked_hours() {
	assert time.parse_format('00:00', 'hh:mm')!.hour == 0
	assert time.parse_format('23:30', 'hh:mm')!.hour == 23
	assert time.parse_format('0:00', 'h:mm')!.hour == 0
	assert time.parse_format('23:30', 'h:mm')!.hour == 23
}

fn test_parse_format_marked_hours_require_12_hour_clock() {
	assert time.parse_format('12:30AM', 'hh:mmA')!.hour == 0
	assert time.parse_format('11:30PM', 'h:mmA')!.hour == 23
	if _ := time.parse_format('13:30PM', 'hh:mmA') {
		assert false, 'hh with a marker is a 12-hour clock'
	}
	if _ := time.parse_format('0:30am', 'h:mma') {
		assert false, 'h with a marker is a 12-hour clock'
	}
}

fn test_absolute_zero_year_is_public() {
	assert time.absolute_zero_year == i64(-292277022399)
}

const clock_round_trip_layouts = ['YYYY-MM-DD k:m:s', 'YYYY-MM-DD H:m:s', 'YYYY-MM-DD h:m:sA',
	'YYYY-MM-DD k:mm:ss', 'YYYY-MM-DD HH:m:ss', 'YYYY-MM-DD HH:mm:s', 'YYYY-MM-DD hh:mm:ssA',
	'YYYY-MM-DD kk:mm:ss']!

fn test_parse_unpadded_clock_round_trip() {
	for clock in [[0, 0, 0], [3, 4, 5], [9, 9, 9], [10, 10, 10], [23, 40, 50], [23, 59, 59]] {
		value := time.new(
			year:   2024
			month:  7
			day:    15
			hour:   clock[0]
			minute: clock[1]
			second: clock[2]
		)
		for layout in clock_round_trip_layouts {
			encoded := value.custom_format(layout)
			decoded := time.parse_format(encoded, layout)!
			assert decoded == value, '${layout}: ${encoded}'
		}
	}
}

fn test_unpadded_clock_accepts_leading_zero() {
	value := time.parse_format('2024-07-15 03:04:05', 'YYYY-MM-DD k:m:s')!
	assert value.hour == 3 && value.minute == 4 && value.second == 5
	zero := time.parse_format('2024-07-15 0:0:0', 'YYYY-MM-DD k:m:s')!
	assert zero.hour == 0 && zero.minute == 0 && zero.second == 0
}

const invalid_unpadded_clocks = ['25:0:0', '0:60:0', '0:0:60', '123:0:0', '0:123:0', '0:0:123',
	':0:0', '0::0', '0:0:', 'x:0:0', '0:x:0', '0:0:x']!
const padded_clock_layouts = ['kk:m:s', 'k:mm:s', 'k:m:ss']!

fn test_unpadded_clock_rejects_invalid_values() {
	for input in invalid_unpadded_clocks {
		if value := time.parse_format(input, 'k:m:s') {
			assert false, '${input}: ${value}'
		}
	}
	for layout in padded_clock_layouts {
		if value := time.parse_format('3:4:5', layout) {
			assert false, '${layout}: ${value}'
		}
	}
}

fn test_custom_format_pads_four_digit_years() {
	for year, expected in {
		0:     '0000'
		1:     '0001'
		9:     '0009'
		99:    '0099'
		100:   '0100'
		999:   '0999'
		1000:  '1000'
		2024:  '2024'
		9999:  '9999'
		10000: '10000'
	} {
		t := time.Time{ year: year, month: 1, day: 1 }
		assert t.custom_format('YYYY') == expected
		assert t.custom_format('YYYY-MM-DD') == '${expected}-01-01'
	}
}

fn test_custom_format_pads_last_two_year_digits() {
	for year, expected in {
		0:     '00'
		1:     '01'
		99:    '99'
		100:   '00'
		999:   '99'
		2024:  '24'
		12345: '45'
	} {
		assert time.Time{ year: year }.custom_format('YY') == expected
	}
}

fn test_custom_format_small_year_roundtrip() {
	for year in [0, 1, 100, 999] {
		t := time.new(year: year, month: 1, day: 1)
		assert time.parse_format(t.custom_format('YYYY-MM-DD'), 'YYYY-MM-DD')!.year == year
	}
}

fn test_custom_format_preserves_negative_years() {
	for year, expected in {
		-1:     '-1|'
		-99:    '-99|9'
		-100:   '-100|00'
		-999:   '-999|99'
		-2024:  '-2024|02'
		-99999: '-99999|99'
	} {
		t := time.Time{ year: year }
		assert t.custom_format('YYYY|YY') == expected
		assert t.custom_format('N YYYY|YY') == 'AD ${expected}'
		assert t.custom_format('NN YYYY|YY') == 'Anno Domini ${expected}'
	}
}

fn test_custom_format() {
	date := time.now()
	assert date.custom_format('YYYY-MM-DD HH:mm') == date.format()
	assert date.custom_format('MMM') == date.smonth()

	test_str := 'M MM Mo MMM MMMM\nD DD DDD DDDD\nd dd ddd dddd\nYY YYYY a A\nH HH h hh k kk i ii e\nm mm s ss Z ZZ ZZZ\nDo DDDo Q Qo QQ\nN NN w wo ww\nM/D/YYYY N-HH:mm:ss Qo?a'

	println(date.custom_format(test_str))
}

fn test_custom_format_offset_of_utc_and_local_time() {
	t := time.unix(1_704_067_200)
	assert t.is_utc()
	assert t.custom_format('YYYY-MM-DDTHH:mm:ss Z ZZ ZZZ') == '2024-01-01T00:00:00 +0 +0000 +00:00'

	hours := time.offset() / 3600
	local_z := if time.offset() < 0 { '-${-hours}' } else { '+${hours}' }
	assert t.as_local().custom_format('Z') == local_z
}

fn test_hours() {
	assert time.parse('2023-08-04 00:00:45')!.custom_format('ii A i a hh A h a') == '00 AM 0 am 12 AM 12 am'
	assert time.parse('2023-08-04 01:00:45')!.custom_format('ii A i a hh A h a') == '01 AM 1 am 01 AM 1 am'
	assert time.parse('2023-08-04 02:00:45')!.custom_format('ii A i a hh A h a') == '02 AM 2 am 02 AM 2 am'
	assert time.parse('2023-08-04 03:00:45')!.custom_format('ii A i a hh A h a') == '03 AM 3 am 03 AM 3 am'
	assert time.parse('2023-08-04 04:00:45')!.custom_format('ii A i a hh A h a') == '04 AM 4 am 04 AM 4 am'
	assert time.parse('2023-08-04 05:00:45')!.custom_format('ii A i a hh A h a') == '05 AM 5 am 05 AM 5 am'
	assert time.parse('2023-08-04 06:00:45')!.custom_format('ii A i a hh A h a') == '06 AM 6 am 06 AM 6 am'
	assert time.parse('2023-08-04 07:00:45')!.custom_format('ii A i a hh A h a') == '07 AM 7 am 07 AM 7 am'
	assert time.parse('2023-08-04 08:00:45')!.custom_format('ii A i a hh A h a') == '08 AM 8 am 08 AM 8 am'
	assert time.parse('2023-08-04 09:00:45')!.custom_format('ii A i a hh A h a') == '09 AM 9 am 09 AM 9 am'
	assert time.parse('2023-08-04 10:00:45')!.custom_format('ii A i a hh A h a') == '10 AM 10 am 10 AM 10 am'
	assert time.parse('2023-08-04 11:00:45')!.custom_format('ii A i a hh A h a') == '11 AM 11 am 11 AM 11 am'
	assert time.parse('2023-08-04 12:00:45')!.custom_format('ii A i a hh A h a') == '12 PM 12 pm 12 PM 12 pm'
	assert time.parse('2023-08-04 13:00:45')!.custom_format('ii A i a hh A h a') == '01 PM 1 pm 01 PM 1 pm'
	assert time.parse('2023-08-04 14:00:45')!.custom_format('ii A i a hh A h a') == '02 PM 2 pm 02 PM 2 pm'
	assert time.parse('2023-08-04 15:00:45')!.custom_format('ii A i a hh A h a') == '03 PM 3 pm 03 PM 3 pm'
	assert time.parse('2023-08-04 16:00:45')!.custom_format('ii A i a hh A h a') == '04 PM 4 pm 04 PM 4 pm'
	assert time.parse('2023-08-04 17:00:45')!.custom_format('ii A i a hh A h a') == '05 PM 5 pm 05 PM 5 pm'
	assert time.parse('2023-08-04 18:00:45')!.custom_format('ii A i a hh A h a') == '06 PM 6 pm 06 PM 6 pm'
	assert time.parse('2023-08-04 19:00:45')!.custom_format('ii A i a hh A h a') == '07 PM 7 pm 07 PM 7 pm'
	assert time.parse('2023-08-04 20:00:45')!.custom_format('ii A i a hh A h a') == '08 PM 8 pm 08 PM 8 pm'
	assert time.parse('2023-08-04 21:00:45')!.custom_format('ii A i a hh A h a') == '09 PM 9 pm 09 PM 9 pm'
	assert time.parse('2023-08-04 22:00:45')!.custom_format('ii A i a hh A h a') == '10 PM 10 pm 10 PM 10 pm'
	assert time.parse('2023-08-04 23:00:45')!.custom_format('ii A i a hh A h a') == '11 PM 11 pm 11 PM 11 pm'
}

fn test_hours_k_and_kk() {
	test_time := time.Time{
		year:       2024
		month:      7
		day:        15
		hour:       14
		minute:     30
		second:     45
		nanosecond: 123456789
	}
	assert test_time.custom_format('MM.DD.YYYY k:mm:ss') == '07.15.2024 14:30:45'
	assert test_time.custom_format('MM.DD.YYYY kk:mm:ss') == '07.15.2024 14:30:45'
}

fn test_zero_date() {
	zero_date := time.Time{}
	res :=
		zero_date.custom_format('M MM Mo MMM MMMM |1| D DD DDD DDDD |2| d dd ddd dddd |3| YY YYYY a A |4| H HH h hh k kk i ii e |5| m mm s ss |6| Do DDDo Q Qo QQ |7| N NN |8| M/D/YYYY N-HH:mm:ss Qo?a')
	assert res == '0 00 0th Jan January |1| 0 00 0 000 |2| 5 Fr Fri Friday |3| 00 0000 am AM |4| 0 00 12 12 24 24 0 00 e |5| 0 00 0 00 |6| 0th 0th 1 1st 01 |7| AD Anno Domini |8| 0/0/0000 AD-00:00:00 1st?am'
}

fn test_quarter() {
	pattern := '2025-xx-27t12:34:56z'
	expect := [1, 1, 1, 2, 2, 2, 3, 3, 3, 4, 4, 4]
	mut want := []int{len: 12}
	for n in 0 .. 12 {
		tt := time.parse_rfc3339(pattern.replace('xx', '${n + 1:02}'))!
		want[n] = tt.custom_format('Q').int()
	}
	assert want == expect

	turing := time.parse_format('1912-06-23', 'YYYY-MM-DD')! // Alan Turing was born
	assert turing.custom_format('Qo') == '2nd'
	mccarthy := time.parse_format('1927-09-04', 'YYYY-MM-DD')! // John McCarthy was born
	assert mccarthy.custom_format('QQ') == '03'
}

// A fixed instant well outside the current year, so the branches of
// `clean()`/`clean12()` that consult `now()` take the same path on every run.
fn fixed_instant() time.Time {
	return time.new(time.Time{
		year:       2001
		month:      2
		day:        3
		hour:       4
		minute:     5
		second:     6
		nanosecond: 0
	})
}

fn test_clean_falls_back_to_format_for_a_year_that_is_not_the_current_one() {
	t := fixed_instant()
	assert t.clean() == t.format()
	assert t.clean12() == t.format()
	assert t.clean() == '2001-02-03 04:05'
}

fn test_clean_uses_a_short_form_inside_the_current_year() {
	year := time.now().year
	// Two dates in the current year: at most one of them can be today, and the
	// branch taken for a date that *is* today is asserted separately below.
	dates := [
		time.new(time.Time{
			year:   year
			month:  2
			day:    14
			hour:   9
			minute: 7
			second: 0
		}),
		time.new(time.Time{
			year:   year
			month:  8
			day:    23
			hour:   16
			minute: 45
			second: 0
		}),
	]
	for t in dates {
		if t.day == time.now().day {
			continue
		}
		assert t.clean() == '${t.smonth()} ${t.day} ${t.hour:02d}:${t.minute:02d}'
		assert t.clean12().len > 0
	}
}

fn test_clean_uses_a_time_only_form_for_today() {
	now := time.now()
	t := time.new(time.Time{
		year:   now.year
		month:  now.month
		day:    now.day
		hour:   1
		minute: 2
		second: 0
	})
	assert t.clean() == '01:02'
	assert t.clean12() == '1:02 a.m.'
}

fn test_to_json_quotes_the_rfc3339_form() {
	t := fixed_instant()
	assert t.to_json() == '"' + t.format_rfc3339() + '"'
	assert t.to_json() == '"2001-02-03T04:05:06.000Z"'
}

fn test_from_json_number_accepts_a_unix_timestamp_string() {
	t := fixed_instant()
	mut decoded := time.Time{}
	decoded.from_json_number('${t.unix()}')!
	assert decoded.unix() == t.unix()
	assert decoded.unix_nano() == t.unix_nano()
}

fn test_from_json_string_accepts_rfc3339_and_a_unix_timestamp() {
	t := fixed_instant()

	mut decoded := time.Time{}
	decoded.from_json_string(t.format_rfc3339())!
	assert decoded.unix() == t.unix()
	assert decoded.unix_nano() == t.unix_nano()

	mut from_unix := time.Time{}
	from_unix.from_json_string('${t.unix()}')!
	assert from_unix.unix() == t.unix()

	mut bad := time.Time{}
	bad.from_json_string('not a time') or {
		assert err.msg() == 'Expected iso8601/rfc3339/unix time but got: not a time'
		return
	}
	assert false, 'from_json_string() should have rejected a non-time string'
}

fn test_from_json_string_round_trips_the_quoted_form() {
	t := fixed_instant()
	mut decoded := time.Time{}
	decoded.from_json_string(t.to_json())!
	assert decoded.unix() == t.unix()
	assert decoded.unix_nano() == t.unix_nano()
}

fn test_stopwatch_restart_zeros_the_elapsed_time() {
	mut sw := time.new_stopwatch()
	sw.end = sw.start + u64(10 * time.millisecond)
	sw.pause()
	assert sw.elapsed() == 10 * time.millisecond
	sw.restart()
	assert sw.end == 0
	sw.stop()
	// The previous paused interval must be cleared, regardless of scheduling
	// delays between restarting and stopping the watch.
	assert sw.elapsed() == time.Duration(i64(sw.end - sw.start))
}

fn test_ticks_advances() {
	first := time.ticks()
	// A millisecond count can have a coarser resolution, as GetTickCount64
	// does on Windows. Bound the wait with an independent monotonic clock
	// so a broken ticks() implementation still fails instead of hanging.
	deadline := time.sys_mono_now() + time.second
	mut second := first
	for second <= first && time.sys_mono_now() < deadline {
		time.sleep(time.millisecond)
		second = time.ticks()
	}
	assert second > first
}

fn test_long_weekday_str_names_the_day() {
	assert fixed_instant().long_weekday_str() == 'Saturday'
	assert time.new(time.Time{
		year:  2024
		month: 2
		day:   29
	}).long_weekday_str() == 'Thursday'
}

fn test_duration_sys_milliseconds_truncates_to_whole_milliseconds() {
	assert time.Duration(2 * time.second).sys_milliseconds() == 2000
	assert time.Duration(3 * time.millisecond).sys_milliseconds() == 3
	// Below a whole millisecond truncates towards zero.
	assert time.Duration(999 * time.microsecond).sys_milliseconds() == 0
	// Durations meant as "wait for ever" are signalled with -1. The boundary
	// itself is still a normal timeout, so only strictly larger values map to -1.
	assert time.Duration(2147483647 * time.millisecond).sys_milliseconds() == 2147483647
	assert time.Duration(2147483648 * time.millisecond).sys_milliseconds() == -1
	// A negative timeout is reported as 0, matching Unix poll() semantics.
	assert time.Duration(-1 * time.second).sys_milliseconds() == 0
}
