// vfmt off
// (v fmt removes the parentheses around a name)
import time
import math.bits as mb

const minute = (time).seconds_per_minute + 1
const seconds = (time).seconds_per_minute

struct Pair {
mut:
	first int
}

fn (p Pair) double() int {
	return (p).first * 2
}

struct Holder {
	seconds int = (time).seconds_per_minute
}

fn generic_seconds[T](value T) T {
	return value + (time).seconds_per_minute
}

// Issue #38919: `(module).name` is `module.name`.
fn test_parenthesized_import_name() {
	assert (time).seconds_per_minute == 60
	assert ((time)).seconds_per_minute == 60
	assert '${(time).seconds_per_minute}' == '60'
	assert (mb).two32 == 0x100000000
	assert minute == 61
	assert [seconds]int{}.len == 60
	assert Holder{}.seconds == 60
	assert generic_seconds(1) == 61
}

fn test_parenthesized_import_name_of_functions_and_types() {
	assert (time).is_leap_year(2024)
	is_leap := (time).is_leap_year
	assert !is_leap(2023)
	assert (time).Duration(5) == time.Duration(5)
	assert (time).FormatDelimiter.dot == time.FormatDelimiter.dot
	assert (time.FormatDelimiter).dot == time.FormatDelimiter.dot
	assert ((time).FormatDelimiter).dot == time.FormatDelimiter.dot
}

fn test_parenthesized_local_name() {
	mut p := Pair{3}
	assert (p).first == 3
	assert (p).double() == 6
	(p).first = 4
	assert ((p)).first == 4
	for time in [Pair{7}] {
		assert (time).first == 7
	}
}
