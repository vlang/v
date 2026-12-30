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

struct Sizes {
mut:
	paren      [(time).seconds_per_minute + 1]u8
	plain      [time.seconds_per_minute + 1]u8
	spaced     [time . seconds_per_minute + 1]u8
	second     [1 + ((time)).seconds_per_minute]u8
	precedence [2 * ((time).seconds_per_minute - (3 - 1))]u8
	nested     [(time).http_date_len - 27][(time).http_date_len * (time).http_date_len]u8
	cast       [int((time).http_date_len) + 1]u8
	shift      [1 << ((time).http_date_len - 24)]u8
	negated    [-(-(time).http_date_len)]u8
	enum_value [int((time).FormatDelimiter.dot) + 1]u8
}

type Line = [(time).http_date_len + 1]int

struct GenericSizes[T] {
	items [(time).http_date_len + 1]T
}

fn line_len(line [(time).http_date_len + 1]int) int {
	return line.len
}

fn new_line() [time.http_date_len + 1]int {
	return [(time).http_date_len + 1]int{init: index}
}

fn test_parenthesized_import_name_in_compound_array_length() {
	mut sizes := Sizes{}
	assert sizes.paren.len == 61
	assert sizes.spaced.len == 61
	assert sizes.second.len == 61
	assert sizes.precedence.len == 116
	assert sizes.nested.len == 2
	assert sizes.nested[0].len == 841
	assert sizes.cast.len == 30
	assert sizes.shift.len == 32
	assert sizes.negated.len == 29
	assert sizes.enum_value.len == int(time.FormatDelimiter.dot) + 1
	// Both spellings are the same type.
	sizes.plain[60] = 5
	sizes.paren = sizes.plain
	assert sizes.paren[60] == 5
	assert typeof(sizes.paren).name == typeof(sizes.plain).name
	assert GenericSizes[u8]{}.items.len == 30
}

fn test_parenthesized_import_name_in_compound_array_length_of_literals() {
	a := [(time).http_date_len + 1]int{}
	assert a.len == 30
	assert [(time).http_date_len - 1 - 1]int{}.len == 27
	assert [(time).http_date_len - (1 - 1)]int{}.len == 29
	assert [((time).http_date_len + 1) * 2]int{}.len == 60
	assert [((time).http_date_len)]int{}.len == 29
	matrix := [(time).http_date_len + 1][2 * (time).http_date_len]int{}
	assert matrix.len == 30
	assert matrix[0].len == 58
	line := Line(new_line())
	assert line[29] == 29
	assert line_len(new_line()) == 30
}
