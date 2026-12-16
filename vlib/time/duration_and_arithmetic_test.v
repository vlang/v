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
