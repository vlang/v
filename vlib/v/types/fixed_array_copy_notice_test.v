module types

import os
import v.parser
import v.pref

fn fixed_copy_notice_check(source string) &TypeChecker {
	path := os.join_path(os.vtmp_dir(), 'fixed_array_copy_notice_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	return tc
}

fn test_mutable_fixed_array_value_copies_do_not_request_mutable_references() {
	tc := fixed_copy_notice_check('type Samples = [4]u16
struct Plain { value int }
fn from_parameter(inverse [4]u16) u16 {
	mut expected := inverse
	expected[0] = 9
	return expected[0]
}
fn branches(flag bool, initial [4]u16) u16 {
	mut first := if flag { initial } else { initial }
	mut second := match flag { true { initial } else { initial } }
	first[0] = 9
	second[0] = 10
	return first[0] + second[0]
}
fn main() {
	initial := [u16(1), 2, 3, 4]!
	mut actual := initial
	actual[0] = 11
	aliased := Samples(initial)
	mut alias_copy := aliased
	alias_copy[0] = 12
	nested := [2][2]u16{}
	mut nested_copy := nested
	nested_copy[0][0] = 13
	plain := [Plain{1}, Plain{2}]!
	mut plain_copy := plain
	plain_copy[0] = Plain{3}
	_ = from_parameter(initial)
	_ = branches(true, initial)
}
')
	assert tc.errors.len == 0, tc.errors.str()
	assert !tc.notices.any(it.msg.contains('left-side of assignment expects a mutable reference')), tc.notices.str()
}

fn test_reference_bearing_fixed_array_copies_keep_alias_notices() {
	for declaration in [
		'initial := [[1], [2]]!',
		'initial := [{"one": 1}, {"two": 2}]!',
		'item := Item{}; initial := [&item, &item]!',
		'initial := [Holder{values: [1]}, Holder{values: [2]}]!',
	] {
		tc := fixed_copy_notice_check('struct Item { value int }
struct Holder { values []int }
fn main() {
	${declaration}
	mut actual := initial
	_ = actual
}
')
		if declaration.contains('&item') {
			assert tc.errors.len == 1, tc.errors.str()
			assert tc.errors[0].msg.contains('pointer element type is prohibited'), tc.errors.str()
		} else {
			assert tc.errors.len == 0, tc.errors.str()
		}
		assert tc.notices.any(it.msg.contains('left-side of assignment expects a mutable reference')
			&& it.msg.contains('`initial`')), tc.notices.str()
	}
}

fn test_dynamic_collection_and_pointer_alias_diagnostics_are_unchanged() {
	array := fixed_copy_notice_check('fn main() {
	initial := [1, 2]
	mut actual := initial
	_ = actual
}
')
	assert array.notices.any(it.msg.contains('left-side of assignment expects a mutable reference')
		&& it.msg.contains('`initial`')), array.notices.str()
	map_copy := fixed_copy_notice_check('fn main() {
	initial := {"one": 1}
	mut actual := initial
	_ = actual
}
')
	assert map_copy.errors.any(it.msg.contains('cannot copy map')), map_copy.errors.str()
	assert map_copy.notices.any(it.msg.contains('left-side of assignment expects a mutable reference')
		&& it.msg.contains('`initial`')), map_copy.notices.str()
	pointer := fixed_copy_notice_check('fn main() {
	initial := [1, 2]!
	view := &initial
	mut actual := view
	_ = actual
}
')
	assert pointer.notices.any(it.msg.contains('`view` is immutable, cannot have a mutable reference')), pointer.notices.str()
}
