module main

import os
import strings
import time
import v.util.vtest.native_fixture

// CompareValue is one value of an integer type: its source text, and its 64-bit two's complement.
struct CompareValue {
	text string
	bits u64
}

struct CompareType {
	name        string
	width       int
	is_unsigned bool
	values      []CompareValue
}

const compare_types = [
	CompareType{'i8', 8, false, signed_values(8)},
	CompareType{'u8', 8, true, unsigned_values(8)},
	CompareType{'i16', 16, false, signed_values(16)},
	CompareType{'u16', 16, true, unsigned_values(16)},
	CompareType{'i32', 32, false, signed_values(32)},
	CompareType{'u32', 32, true, unsigned_values(32)},
	// C's int has 32 bits, so the values stay in that range.
	CompareType{'int', 64, false, signed_values(32)},
	CompareType{'i64', 64, false, signed_values(64)},
	CompareType{'u64', 64, true, unsigned_values(64)},
	CompareType{'rune', 32, true, unsigned_values(32)},
	CompareType{'uint', 64, true, unsigned_values(64)},
	CompareType{'isize', 64, false, signed_values(64)},
]

const compare_operators = ['==', '!=', '<', '<=', '>', '>=']

// unequal_pairs are the pairs of a signed and an unsigned type that V refuses to compare with == and !=.
const unequal_pairs = ['i8 u16', 'i8 u32', 'i8 u64', 'i8 uint', 'i16 u32', 'i16 u64', 'i16 uint',
	'i32 u64', 'i32 uint']

fn signed_values(width int) []CompareValue {
	high := (u64(1) << (width - 1)) - 1
	// The lowest i64 has no literal of its own, so one above it stands for it.
	low := if width == 64 { high } else { high + 1 }
	return [CompareValue{'-${low}', 0 - low}, CompareValue{'-1', 0 - u64(1)}, CompareValue{'0', 0},
		CompareValue{'1', 1}, CompareValue{high.str(), high}]
}

fn unsigned_values(width int) []CompareValue {
	middle := u64(1) << (width - 1)
	high := middle + (middle - 1)
	return [CompareValue{'0', 0}, CompareValue{'1', 1}, CompareValue{middle.str(), middle},
		CompareValue{high.str(), high}]
}

// c_width returns the width of the type after C's integer promotion; C's int has 32 bits.
fn (t CompareType) c_width() int {
	return if t.width < 32 || t.name == 'int' { 32 } else { t.width }
}

// compare_order returns -1, 0 or 1 for `left` against `right`: by value, or for a translated file
// after both are converted to C's common type.
fn compare_order(left_type CompareType, left u64, right_type CompareType, right u64, translated bool) int {
	mut a := left
	mut b := right
	mut a_negative := !left_type.is_unsigned && a >> 63 == 1
	mut b_negative := !right_type.is_unsigned && b >> 63 == 1
	if translated {
		width := int_max(left_type.c_width(), right_type.c_width())
		if (left_type.is_unsigned && left_type.width == width)
			|| (right_type.is_unsigned && right_type.width == width) {
			a_negative = false
			b_negative = false
			if width == 32 {
				a &= 0xffff_ffff
				b &= 0xffff_ffff
			}
		}
	}
	if a_negative != b_negative {
		return if a_negative { -1 } else { 1 }
	}
	return if a == b {
		0
	} else if a < b {
		-1
	} else {
		1
	}
}

fn compare_result(operator string, order int) bool {
	return match operator {
		'==' { order == 0 }
		'!=' { order != 0 }
		'<' { order < 0 }
		'<=' { order <= 0 }
		'>' { order > 0 }
		else { order >= 0 }
	}
}

// comparison_source returns a program that prints one line for each comparison with a wrong result
// and then the number it made, and that number. It compares every value of every type with every
// other, plain (`a < b`) and, unless `a` has its highest value, as a sum (`a + 1 < b`).
fn comparison_source(translated bool) (string, int) {
	mut out := strings.new_builder(512 * 1024)
	if translated {
		out.writeln('@[translated]')
	}
	out.write_string('module main\n\n')
	mut body := strings.new_builder(512 * 1024)
	mut count := 0
	for left_type in compare_types {
		for right_type in compare_types {
			name := '${left_type.name}_${right_type.name}'
			pair := if left_type.is_unsigned {
				'${right_type.name} ${left_type.name}'
			} else {
				'${left_type.name} ${right_type.name}'
			}
			operators := if pair in unequal_pairs {
				compare_operators[2..]
			} else {
				compare_operators
			}
			// Compile each typed expression once. Each call supplies one expected byte per operator.
			for added in [u64(0), 1] {
				sum := if added == 1 { ' + 1' } else { '' }
				check := 'check_${name}_${added}'
				out.writeln('fn ${check}(a ${left_type.name}, b ${right_type.name}, left string, right string, want string) int {')
				for i, operator in operators {
					out.writeln('	if (a${sum} ${operator} b) != (want[${i}] == `1`) {')
					out.writeln("		println(left + ' ${operator} ' + right)")
					out.writeln('	}')
				}
				out.writeln('	return ${operators.len}\n}\n')
				for left in left_type.values {
					if added == 1 && left.text == left_type.values.last().text {
						continue
					}
					for right in right_type.values {
						order := compare_order(left_type, left.bits + added, right_type, right.bits, translated)
						mut want := ''
						for operator in operators {
							want += if compare_result(operator, order) { '1' } else { '0' }
						}
						body.writeln("	n += ${check}(${left_type.name}(${left.text}), ${right_type.name}(${right.text}), '${left_type.name} ${left.text}${sum}', '${right_type.name} ${right.text}', '${want}')")
						count += operators.len
					}
				}
			}
		}
	}
	out.write_string('fn main() {\n\tmut n := 0\n${body.str()}\tprintln(n)\n}\n')
	return out.str(), count
}

fn native_backend() string {
	$if linux && amd64 {
		return 'amd64'
	}
	$if macos && arm64 {
		return 'arm64'
	}
	return ''
}

const comparison_compiler = os.join_path(os.vtmp_dir(), 'native_mixed_sign_compiler_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rm(comparison_compiler) or {}
}

fn run_natively(name string, source string) string {
	return run_native_comparisons(name, [source])[0]
}

fn run_native_comparisons(name string, sources []string) []string {
	backend := native_backend()
	compiler := native_fixture.compiler_path(backend, @VEXE, comparison_compiler)
	mut paths := []string{}
	defer {
		for path in paths {
			os.rm('${path}.v') or {}
			os.rm(path) or {}
		}
	}
	for i, source in sources {
		path := os.join_path(os.vtmp_dir(), 'native_mixed_sign_${name}_${i}_${os.getpid()}')
		paths << path
		os.write_file('${path}.v', source) or { panic(err) }
	}
	// Keep the generated program independent of the outer VFLAGS.
	mut builds := []thread os.Result{}
	for path in paths {
		builds << spawn os.exec(['env', 'VFLAGS=', compiler, '-b', backend, '-nocache', '-o', path,
			'${path}.v'])
	}
	mut outputs := []string{}
	for i, built in builds.wait() {
		assert built.exit_code == 0, built.output
		ran := os.exec([paths[i]])
		assert ran.exit_code == 0, ran.output
		outputs << ran.output.trim_space()
	}
	return outputs
}

fn test_native_comparison_of_every_integer_type_pair_is_by_value() {
	if native_backend() == '' {
		return
	}
	source, count := comparison_source(false)
	assert run_natively('v', source) == count.str()
}

fn test_native_comparison_in_a_translated_file_converts_as_c_does() {
	if native_backend() == '' {
		return
	}
	source, count := comparison_source(true)
	assert run_natively('c', source) == count.str()
}

// In C the constants and literals below are an int, except `low`, `i64_minus`, `one`, the
// literal above the i64 range, and a sum with that literal or with `u`, which is unsigned.
fn test_native_comparison_with_constants_in_a_translated_file_converts_as_c_does() {
	if native_backend() == '' {
		return
	}
	assert run_natively('constants', "@[translated]
module main

import viltrum.http2

const minus = -1
const low = -2147483648
const sum = 1 - 2
const group = (1 - 2)
const copy = minus
const i64_minus = i64(-1)
const one = u32(1)

type Number = int

fn check(text string, got bool, want bool) {
	if got != want {
		println(text)
	}
}

fn run(u u32, b u8, n int) {
	check('u > minus', u > minus, false)
	check('u > low', u > low, true)
	check('u > sum', u > sum, false)
	check('u > group', u > group, false)
	check('u > copy', u > copy, false)
	check('u > i64_minus', u > i64_minus, true)
	check('u > -1', u > -1, false)
	check('b > minus', b > minus, true)
	check('n > one', n > one, true)
	check('n > character', n > `a`, false)
	check('u > alias', u > Number(n), false)
	check('u > module constant', u > http2.hpack_bad, false)
	check('n < big sum', i64(n) < 0xffff_ffff_ffff_ffff - 1, false)
	check('one < big sum', i64(one) < 0xffff_ffff_ffff_ffff - 1, true)
	check('one < sum with big', i64(one) < 1 + 0xffff_ffff_ffff_fff0, true)
	check('n < sum with u', i32(n) < 1 + u, false)
}

fn run_named_like_a_constant(u u32, minus i64) {
	check('u > parameter', u > minus, true)
}

fn main() {
	run(1, 1, -1)
	run_named_like_a_constant(1, -1)
	println('done')
}
") == 'done'
}

// A literal above the i64 range is unsigned in C, which converts a negative operand to compare it.
// The last line is `narrow - 1` with an i8 of -128: 127 in a normal file, -129 in a translated one.
fn test_native_comparison_with_a_literal_above_i64_converts_as_c_does() {
	if native_backend() == '' {
		return
	}
	program := "module main

const minus_one = i64(u64(0xffff_ffff_ffff_ffff))
const five = 5
const translated = TRANSLATED

enum Low {
	neg = -1
}

struct Pair {
	first  int
	second int
}

fn check(text string, got bool, want bool) {
	if got != want {
		println(text)
	}
}

fn run(wide i64, half i32, narrow i8, n int, u u32) {
	positive := wide > 0
	check('wide <', wide < 0xffff_ffff_ffff_ffff, positive)
	check('wide ==', wide == 0xffff_ffff_ffff_ffff, !positive)
	check('> wide', 18446744073709551615 > wide, positive)
	check('wide < edge', wide < 0x8000_0000_0000_0000, positive)
	check('wide < i64 max', wide < 0x7fff_ffff_ffff_ffff, true)
	check('wide < cast', wide < i64(u64(0xffff_ffff_ffff_ffff)), false)
	check('wide < constant', wide < minus_one, false)
	check('u > cast', u > i64(u64(0xffff_ffff_ffff_ffff)), true)
	check('constant < u', minus_one < u, true)
	check('minus one < difference', i64(-1) < u - five, true)
	check('difference > minus one', u - five > i64(-1), true)
	check('minus one < size', i64(-1) < sizeof(u8) - 9, !translated)
	check('two to the 32 < size', i64(0x1_0000_0000) < sizeof(u8) - 2, translated)
	check('size > two to the 32', sizeof(u8) - 2 > i64(0x1_0000_0000), translated)
	check('size == big', sizeof(u8) - 2 == u64(0xffff_ffff_ffff_fffe) + u64(1), true)
	check('u32 + int == big', u32(1) + int(-3) == u64(0xffff_ffff_ffff_fffe), !translated)
	check('u32 + int > two to the 32', u32(1) + int(-3) > u64(0x1_0000_0000), !translated)
	check('two to the 32 < u32 ^ int', u64(0x1_0000_0000) < u32(1) ^ int(-3), !translated)
	check('u32 + int > u32', u32(1) + int(-3) > u32(5), translated)
	check('u32 - constant > two to the 32', u32(1) - five > u64(0x1_0000_0000), false)
	check('u < offset', u32(0xffff_ffff) < __offsetof(Pair, first) - 1, true)
	check('u < size', u32(0xffff_ffff) < sizeof(u8) - 2, true)
	check('big == size', u64(0xffff_ffff_ffff_ffff) == sizeof(u8) - 2, true)
	check('u > enum', u > i64(Low.neg), true)
	check('half <', half < 0xffff_ffff_ffff_ffff, positive)
	check('n <', n < (0xffff_ffff_ffff_ffff), positive)
	check('narrow - 1 <', narrow - 1 < 0xffff_ffff_ffff_ffff, true)
	check('wide < xor', wide < (0x8000_0000_0000_0000 ^ 1), positive)
	check('wide < or', wide < (0x8000_0000_0000_0000 | 1), positive)
	check('wide < and', wide < (0x8000_0000_0000_0000 & -2), positive)
	check('wide < complement', wide < ~0x8000_0000_0000_0000, positive)
}

fn main() {
	run(5, 5, 5, 5, 1)
	run(-1, -1, -128, -1, 1)
	println('done')
}
"
	outputs := run_native_comparisons('above', [
		program.replace('TRANSLATED', 'false'),
		'@[translated]\n' + program.replace('TRANSLATED', 'true'),
	])
	assert outputs[0] == 'done'
	assert outputs[1] == 'done'
}

// An enum compares as the type after its `as`, or as C's int. The C backend leaves a char, which is
// a signed 8-bit type here, to C's conversion in a normal file too.
fn test_native_comparison_with_an_enum_or_a_char_converts_as_c_does() {
	if native_backend() == '' {
		return
	}
	enums := "@[translated]
module main

enum Plain {
	neg = -1
}

enum Small as i8 {
	neg = -1
}

enum Wide as i64 {
	neg = -1
}

type Long = i64

enum Aliased as Long {
	neg = -1
}

enum High as u32 {
	top = 0xffff_ffff
}

type WideAlias = Wide

type Count = int

struct Fields {
	wide  WideAlias
	count Count
}

fn check(text string, got bool, want bool) {
	if got != want {
		println(text)
	}
}

fn run(u u32, b u8, plain Plain, small Small, wide Wide, aliased Aliased, high High, s Fields) {
	check('u < plain', u < plain, true)
	check('u < Plain.neg', u < Plain.neg, true)
	check('u < small', u < small, true)
	check('u < wide', u < wide, false)
	check('u < aliased', u < aliased, false)
	check('u < s.wide', u < s.wide, false)
	check('u < s.count', u < s.count, true)
	check('b < plain', b < plain, false)
	check('b < small', b < small, false)
	check('b < high', b < high, true)
}

fn main() {
	run(1, 1, .neg, .neg, .neg, .neg, .top, Fields{WideAlias(Wide.neg), -1})
	println('done')
}
"
	assert run_natively('enums', enums) == 'done'
	chars := "module main

type Letter = char

struct Text {
	letter Letter
}

fn check(text string, got bool, want bool) {
	if got != want {
		println(text)
	}
}

fn run(u u32, big u64, b u8, c char, s Text) {
	check('u < c', u < c, true)
	check('c > u', c > u, true)
	check('u < s.letter', u < s.letter, true)
	check('big < c', big < c, true)
	check('b < c', b < c, false)
}

fn main() {
	run(1, 1, 1, char(-1), Text{Letter(char(-1))})
	println('done')
}
"
	outputs := run_native_comparisons('chars', [chars, '@[translated]\n' + chars])
	assert outputs[0] == 'done'
	assert outputs[1] == 'done'
	sums := '@[translated]
module main

fn run(c char, n int, u u32) {
	println(c + 1 < u)
	println(u > c - 1)
	println(n + c < u)
}

fn main() {
	run(char(-3), -1, 0)
}
'
	assert run_natively('char_sums', sums) == 'false\nfalse\nfalse'
}

// Every row here gave the wrong result on a version of this rule that took C's type of an operand
// from its type natively: there a constant has 64 bits, and a rune literal is unsigned.
fn test_native_comparison_with_an_expression_of_constants_converts_as_c_does() {
	if native_backend() == '' {
		return
	}
	assert run_natively('expressions', "@[translated]
module main

const two = 2
const negated = -two
const shifted = 1 << 4
const product = 2 * -1

fn check(text string, got bool, want bool) {
	if got != want {
		println(text)
	}
}

fn run(u u32, l i64, b u8, w u16) {
	check('u > -two', u > -two, false)
	check('u > ~two', u > ~two, false)
	check('u > negated', u > negated, false)
	check('u > product', u > product, false)
	check('u > difference', u > shifted - 17, false)
	check('u > quotient', u > shifted / -3, false)
	check('u > rest', u > -two % 2 - 1, false)
	check('u > and', u > (-two & -4), false)
	check('u > or', u > (-two | 1), false)
	check('u > xor', u > (two ^ -1), false)
	check('u > shift', u > (-two >> 1), false)
	check('-two < u', -two < u, false)
	check('u > -0xffff_ffff', u > -0xffff_ffff, false)
	check('l < rune sum', l < `a` - 100, false)
	check('rune product < l', `a` * -2 < l, true)
	letter := `a`
	check('u < rune or', u < (letter | negated), true)
	check('l < -b', l < -b, false)
	check('l < ~b', l < ~b, false)
	check('l < -w', l < -w, false)
	check('-b == -1', -b == -1, true)
	check('b + two', i64(b + two) == 3, true)
}

fn sums(b u8, w u16, s i8) {
	check('b + two wraps', i64(b + two) == 257, true)
	check('w * two', i64(w * two) == 131070, true)
	check('b + b', i64(b + b) == 510, true)
	check('w * b', i64(w * b) == 16711425, true)
	check('s - b', i64(s - b) == -383, true)
	check('-s', i64(-s) == 128, true)
	check('~b', i64(~b) == -256, true)
}

fn main() {
	run(1, -1, 1, 1)
	sums(255, 65535, -128)
	println('done')
}
") == 'done'
}

// A sum with a constant has the type that the checker gives the sum with the constant's value.
fn test_native_sum_with_a_constant_wraps_as_in_the_c_backend() {
	if native_backend() == '' {
		return
	}
	assert run_natively('sums', "module main

const three = 3
const copy = three
const sum = 1 + 2
const large = 600
const minus = -3
const typed = u8(3)
const wide = i64(3)

enum High as u32 {
	top = 0xffff_ffff
}

fn check(text string, got i64, want i64) {
	if got != want {
		println('\${text}: \${got}')
	}
}

fn run(b u8, s i8, w u16, u u32, high High, l i64) {
	check('b + three', b + three, 2)
	check('three + b', three + b, 2)
	check('copy + b', copy + b, 2)
	check('sum + b', sum + b, 2)
	check('b + typed', b + typed, 2)
	check('typed + b', typed + b, 2)
	check('wide + b', wide + b, 258)
	check('-b', -b, 1)
	check('~b', ~b, 0)
	check('b + wide', b + wide, 258)
	check('b + large', b + large, 855)
	check('large + b', large + b, 855)
	check('b - minus', b - minus, 258)
	check('minus * s', minus * s, -44)
	check('three * w', three * w, 65533)
	check('nested', (three + b) + 1, 3)
	check('nested large', three + (b + large), 858)
	check('high', i64(high), 4294967295)
	check('-1 < 32-bit literal', if l - 6 < 0xffff_ffff { 1 } else { 0 }, 1)
	check('u > high', if u > i64(high) { 1 } else { 0 }, 0)
	check('l < spaced', if l < 18_446_744_073_709_551_615 { 1 } else { 0 }, 1)
	check('-1 < difference', if -l < 0xffff_ffff_ffff_ffff - 0x8000_0000_0000_0000 { 1 } else { 0 }, 0)
}

fn run_constants(z u8, b u8, s i8, t i8, u u32, h u8) {
	check('z + (minus)', z + (minus), -3)
	check('(minus) + z', (minus) + z, -3)
	check('b - -three', b - -three, 258)
	check('b + (three)', b + (three), 2)
	check('minus * 2 + s', (minus * 2) + s, 122)
	check('(t + u) | h', (t + u) | h, 128)
	check('(t - u) & h', (t - u) & h, 128)
	check('(t + u) ^ h', (t + u) ^ h, 128)
}

const all_bits = 0xffff_ffff
const minus_one = i8(-1)
const one_unit = 1

fn run_sums(u u32, n int, r rune, i i32, m u64, big u64, one u32) {
	check('u + n < big', if u + n < big { 1 } else { 0 }, 0)
	check('r + n > big', if r + n > big { 1 } else { 0 }, 1)
	check('n / r > u', if n / `\x01` > u { 1 } else { 0 }, 1)
	check('i * m > big', if i * m > big { 1 } else { 0 }, 1)
	check('big - rune < one', if big - `0` < one { 1 } else { 0 }, 0)
	check('i32 wraps', if -i - 1 - (1 + 1) < u { 1 } else { 0 }, 0)
	small := i8(one)
	check('i8 < literals', if small < 0xffff_ffff_ffff_ffff - 1 { 1 } else { 0 }, 0)
	check('i8 < quotient', if small < 0xffff_ffff_ffff_ffff / 1 { 1 } else { 0 }, 0)
	check('i8 < literal', if small < 0xffff_ffff_ffff_ffff { 1 } else { 0 }, 1)
	check('i8 < literal - const', if small < 0xffff_ffff_ffff_ffff - one_unit { 1 } else { 0 }, 1)
	wide := u16(one + 65534)
	check('1000 + (u16 & const)', if 1000 + (wide & all_bits) == 66535 { 1 } else { 0 }, 1)
	byte_value := u8(one + 127)
	check('const ^ u8 > u64', if minus_one ^ byte_value > big + 1 { 1 } else { 0 }, 1)
}

fn run_named_like_a_constant(b u8, three i64) {
	check('b + shadowed', b + three, 258)
}

fn main() {
	run_named_like_a_constant(255, 3)
	run_constants(0, 255, -128, -1, 1, 128)
	run_sums(0, -1, rune(0), 2147483647, 0xffff_ffff_ffff_fffe, 0, 1)
	run(255, 100, 65535, 0xffff_ffff, .top, 5)
	println('done')
}
") == 'done'
}

// The C backend compares an integer such as an i24 or an u40 by value in a translated file too.
fn test_native_comparison_with_an_integer_of_another_width_is_by_value() {
	if native_backend() == '' {
		return
	}
	program := "module main

const minus_three = -3
const translated = TRANSLATED

fn check(text string, got bool, want bool) {
	if got != want {
		println(text)
	}
}

fn run(s i24, u u40, big u64, minus i64, tiny u12) {
	check('s < big', s < big, true)
	check('big > s', big > s, true)
	check('u > minus', u > minus, true)
	check('minus < u', minus < u, true)
	check('u > constant', u > minus_three, true)
	check('s < or', s < (0x8000_0000_0000_0000 | 1), translated)
	check('or > s', (0x8000_0000_0000_0000 | 1) > s, translated)
	check('-tiny < 0', -tiny < 0, false)
	check('~tiny < 0', ~tiny < 0, false)
}

fn main() {
	run(-5, 5, 0xffff_ffff_ffff_fffb, -1, 5)
	println('done')
}
"
	outputs := run_native_comparisons('width', [
		program.replace('TRANSLATED', 'false'),
		'@[translated]\n' + program.replace('TRANSLATED', 'true'),
	])
	assert outputs[0] == 'done'
	assert outputs[1] == 'done'
}

// A long sum keeps C's type in a translated file: `u + 1 + 1 ...` with u u32 is unsigned.
fn test_native_comparison_with_a_long_sum() {
	if native_backend() == '' {
		return
	}
	// A deeper expression is an error (`expr level > 100`).
	sum := 'u' + ' + 1'.repeat(90)
	program := "module main

fn run(minus i32, u u32) {
	println(minus < ${sum})
	println(${sum} > minus)
}

fn main() {
	run(-1, 1)
}
"
	outputs := run_native_comparisons('long_sum', [program, '@[translated]\n' + program])
	assert outputs[0] == 'true\ntrue'
	assert outputs[1] == 'false\nfalse'
}

// A constant keeps C's type however many other constants define it.
fn test_native_comparison_with_a_long_chain_of_constants() {
	if native_backend() == '' {
		return
	}
	mut program := 'module main\n\nconst c0 = 1\n'
	for i in 1 .. 101 {
		program += 'const c${i} = c${i - 1} + 1\n'
	}
	program += '
fn run(minus i32, u u32, big u64) {
	println(minus < u + c100)
	println(u + c100 > minus)
	println(u - c100 > big)
}

fn main() {
	run(-1, 1, 4294967296)
}
'
	outputs := run_native_comparisons('chain', [program, '@[translated]\n' + program])
	assert outputs[0] == 'true\ntrue\nfalse'
	assert outputs[1] == 'false\nfalse\nfalse'
}

// In C a rune literal and a constant such as `zero` are an int, so a digit below it gives a negative difference.
fn test_native_operation_with_a_rune_constant() {
	if native_backend() == '' {
		return
	}
	program := '
const zero = `0`
const next = zero + 1
const minus = -zero

fn run(c u8, i i32, s i8, w u16, m u64, r rune, n int, t i12) {
	println("minus: \${int(c - zero)} \${i64(i - zero)} \${i64(s - next)}")
	println("below 0: \${c - zero < 0} \${0 > c - zero} \${(c - zero) * 2 < 0} \${s % zero < 0} \${zero / s < 0}")
	println("others: \${i64(s + minus)} \${i64(s * zero)} \${i64(s & minus)} \${i64(s | zero)} \${i64(s ^ zero)}")
	println("literal: \${int(c - `0`)} \${`0` - 100 < w}")
	println("by u64: \${i64(m / minus)}")
	println("variable: \${r / n < 0}")
	println("i12: \${i64(t - zero)} \${i64(t - `0`)} \${i64(zero * t)} \${t - zero < 0} \${(t - zero) * 2 < 0}")
	println("by a literal: \${i64(s / `0`)}")
}

fn main() {
	run(5, 5, -2, 65535, 200, 97, -2, -2)
}
'
	expected := 'minus: -43 -43 -51
below 0: true true true true true
others: -50 -96 -48 -2 -50
literal: -43 true
by u64: 0
variable: false
i12: 4294967246 4294967246 4294967200 false false
by a literal: '
	// The C backend divides by a rune literal in 32 unsigned bits.
	outputs := run_native_comparisons('rune_constant', [program,
		'@[translated]\nmodule main\n' + program])
	assert outputs[0] == expected + '89478485'
	assert outputs[1] == expected + '0'
}
