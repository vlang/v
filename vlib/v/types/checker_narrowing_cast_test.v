module types

import v.parser
import v.pref

fn narrowing_cast_checker(name string, source string) &TypeChecker {
	path := 'narrowing_cast_${name}.v'
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text(path, source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc
}

fn test_narrowing_integer_cast_warns() {
	tc := narrowing_cast_checker('warns', 'module main
type Count = u64
fn main() {
	count := u64(42)
	_ = int(count)
	pid := i64(1234)
	_ = u32(pid)
	_ = u64(pid)
	_ = i32(Count(count))
}
')
	assert tc.errors.len == 0, tc.errors.str()
	for msg in [
		'casting `u64` to `int` can lose information: not all `u64` values fit in `int`',
		'casting `i64` to `u32` can lose information: not all `i64` values fit in `u32`',
		'casting `i64` to `u64` can lose information: not all `i64` values fit in `u64`',
		'casting `Count` to `i32` can lose information: not all `Count` values fit in `i32`',
	] {
		assert tc.notices.any(it.msg == msg && it.severity == 'warning:'), '${msg}: ${tc.notices.str()}'
	}
	assert tc.checking_nodes.all(!it)
}

fn test_widening_integer_cast_does_not_warn() {
	tc := narrowing_cast_checker('widens', 'module main
fn main() {
	small := u32(7)
	_ = i64(small)
	_ = u64(small)
	neg := i32(-3)
	_ = i64(neg)
	b := u8(1)
	_ = int(b)
	big := i64(9)
	_ = i64(big)
}
')
	assert tc.errors.len == 0, tc.errors.str()
	assert !tc.notices.any(it.msg.contains('can lose information')), tc.notices.str()
	assert tc.checking_nodes.all(!it)
}

fn test_literal_integer_cast_keeps_its_own_diagnostics() {
	tc := narrowing_cast_checker('literals', 'module main
fn main() {
	_ = int(5)
	_ = u8(200)
	_ = i16(1000)
	_ = u8(256)
}
')
	assert tc.errors.any(it.msg == 'value `256` overflows `u8`'), tc.errors.str()
	assert !tc.notices.any(it.msg.contains('can lose information')), tc.notices.str()
	assert tc.checking_nodes.all(!it)
}
