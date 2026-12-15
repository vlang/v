module eval

import os

fn review_narrowing_matches_native(source string, expected string) {
	dir := os.join_path(os.vtmp_dir(), 'eval_review_narrowing_${os.getpid()}_${source.len}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'narrowing.v')
	os.write_file(path, source + r'
const folded = $comptime(calculate())
fn main() {
	assert folded == calculate()
	println(folded)
}
') or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', path])
	assert compiled.exit_code == 0, compiled.output
	assert compiled.output == expected
	mut e := create()
	e.run_text(source + '\nfn main() { println(calculate()) }') or { panic(err) }
	assert e.stdout() == compiled.output
}

fn test_eval_narrow_integer_storage_boundaries_match_native_and_comptime() {
	for typ, numbers in {
		'u8':  [200, 100, 44]
		'i8':  [120, 10, -126]
		'u16': [60000, 10000, 4464]
		'i16': [30000, 10000, -25536]
	} {
		source := r'
fn absent() ?_TYPE_ { return none }
fn failed() !_TYPE_ { return error("absent") }
fn calculate() []int {
	a := _TYPE_(_A_)
	b := _TYPE_(_B_)
	big := a > b
	direct := a + b
	from_if := if big { a + b } else { a }
	from_else := if !big { a } else { a + b }
	from_match := match big { true { a + b } else { a } }
	from_match_else := match !big { true { a } else { a + b } }
	from_or := absent() or { a + b }
	from_result := failed() or { a + b }
	assert typeof(from_if).name == "_TYPE_"
	assert typeof(from_match).name == "_TYPE_"
	assert typeof(from_or).name == "_TYPE_"
	assert typeof(from_result).name == "_TYPE_"
	assert sizeof(from_if) == sizeof(_TYPE_)
	assert sizeof(from_match) == sizeof(_TYPE_)
	assert sizeof(from_or) == sizeof(_TYPE_)
	assert sizeof(from_result) == sizeof(_TYPE_)
	subject := match a + b { _WRAPPED_ { 1 } else { 2 } }
	mut statement_subject := 0
	match a + b { _WRAPPED_ { statement_subject = 1 } else { statement_subject = 2 } }
	inline_membership := (a + b) in [_TYPE_(_WRAPPED_)]
	values := [_TYPE_(_WRAPPED_)]
	array_membership := (a + b) in values
	fixed := [_TYPE_(_WRAPPED_)]!
	fixed_membership := (a + b) in fixed
	if_if := if big { if big { a + b } else { a } } else { a }
	if_match := if big { match big { true { a + b } else { a } } } else { a }
	match_if := match big { true { if big { a + b } else { a } } else { a } }
	match_match := match big { true { match big { true { a + b } else { a } } } else { a } }
	return [int(direct), int(from_if), int(from_else), int(from_match), int(from_match_else),
		int(from_or), int(from_result), subject, statement_subject, int(inline_membership),
		int(array_membership), int(fixed_membership), int(if_if), int(if_match), int(match_if),
		int(match_match), int(absent() or { a + b }), int(failed() or { a + b }),
		int(from_if / 2), int(a + b), int((a + b) + 1)]
}
'.replace('_TYPE_', typ).replace('_A_', numbers[0].str()).replace('_B_', numbers[1].str()).replace('_WRAPPED_',
			numbers[2].str())
		wrapped := numbers[2]
		expected := [wrapped, wrapped, wrapped, wrapped, wrapped, wrapped, wrapped, 1, 1, 1, 1,
			1, wrapped, wrapped, wrapped, wrapped, wrapped, wrapped, wrapped / 2,
			numbers[0] + numbers[1], numbers[0] + numbers[1] + 1]
		review_narrowing_matches_native(source, expected.str() + '\n')
	}
}

fn test_eval_conditional_narrowing_keeps_branch_and_context_types() {
	review_narrowing_matches_native(r'
enum Mode as u8 { off on }
fn choose(flag bool) Mode {
	return if flag {
		match flag { true { .on } else { .off } }
	} else {
		if flag { .on } else { .off }
	}
}
fn calculate() []int {
	a := u8(200)
	b := u8(100)
	wide := u16(1000)
	byte_first := if a > b { a + b } else { wide }
	wide_first := if a < b { wide } else { a + b }
	widened_match := match a > b { true { a + b } else { wide } }
	reversed_match := match a < b { true { wide } else { a + b } }
	assert typeof(byte_first).name == "u8"
	assert typeof(wide_first).name == "u16"
	assert typeof(widened_match).name == "u16"
	assert typeof(reversed_match).name == "u16"
	assert choose(true) == .on
	assert choose(false) == .off
	return [int(byte_first), int(wide_first), int(widened_match), int(reversed_match)]
}
', '[44, 300, 300, 300]\n')
}

fn test_eval_conditional_type_queries_do_not_execute_operands_at_comptime() {
	review_narrowing_matches_native(r'
struct Calls {
mut:
	conditions int
	values int
}
fn condition(mut calls Calls) bool { calls.conditions++; return true }
fn byte_value(mut calls Calls) u8 { calls.values++; return u8(200) }
fn optional_byte(mut calls Calls) ?u8 { calls.values++; return none }
fn calculate() []int {
	mut calls := Calls{}
	assert typeof(if condition(mut calls) { byte_value(mut calls) } else { u8(0) }).name == "u8"
	assert typeof(match condition(mut calls) { true { byte_value(mut calls) } else { u8(0) } }).name == "u8"
	assert typeof(unsafe { local := byte_value(mut calls); local }).name == "u8"
	assert typeof(optional_byte(mut calls) or { byte_value(mut calls) }).name == "u8"
	assert calls.conditions == 0
	assert calls.values == 0
	first := if condition(mut calls) { local := byte_value(mut calls); local + u8(100) } else { u8(0) }
	second := match condition(mut calls) { true { local := byte_value(mut calls); local + u8(100) } else { u8(0) } }
	third := optional_byte(mut calls) or { byte_value(mut calls) + u8(100) }
	assert sizeof(first) == sizeof(u8)
	assert sizeof(second) == sizeof(u8)
	assert sizeof(third) == sizeof(u8)
	return [int(first), int(second), int(third), calls.conditions, calls.values]
}
', '[44, 44, 44, 2, 4]\n')
}

fn test_eval_if_branch_left_shift_is_not_an_array_append() {
	review_narrowing_matches_native(r'
fn mask(bits int) u32 {
	return if bits == 0 { u32(0) } else { u32(0xffffffff) << (32 - bits) }
}
fn via_match(bits int) int {
	return match bits {
		0 { 1 }
		else { 1 << bits }
	}
}
fn build() []int {
	mut values := []int{}
	values << 1
	values << 2
	return values
}
fn calculate() u32 {
	assert build() == [1, 2]
	return mask(8) + u32(via_match(2))
}
', '4278190084\n')
}

fn test_eval_f32_conditional_storage_still_matches_native() {
	review_narrowing_matches_native(r'
fn absent() ?f32 { return none }
fn calculate() []int {
	a := f32(16777216.0)
	b := f32(1.0)
	from_if := if a > b { a + b } else { a }
	from_match := match a > b { true { a + b } else { a } }
	from_or := absent() or { a + b }
	assert typeof(from_if).name == "f32"
	assert typeof(from_match).name == "f32"
	assert typeof(from_or).name == "f32"
	return [int(from_if), int(from_match), int(from_or)]
}
', '[16777216, 16777216, 16777216]\n')
}

fn test_eval_numeric_membership_preserves_materialization_boundaries() {
	review_narrowing_matches_native(r'
struct Calls {
mut:
	count int
}
fn wide_value(mut calls Calls) u16 { calls.count++; return u16(300) }
fn narrow_values(mut calls Calls) []u8 { calls.count++; return [u8(44)] }
fn calculate() []int {
	wide := u16(300)
	narrow := u8(44)
	a := u8(200)
	b := u8(100)
	stored_narrow := [u8(44)]
	stored_wide := [u16(300)]
	mut calls := Calls{}
	literal_call := wide_value(mut calls) in [narrow]
	stored_call := wide_value(mut calls) in stored_narrow
	container_call := wide in narrow_values(mut calls)
	matched := match wide_value(mut calls) { 300 { 1 } else { 0 } }
	short := wide in [u16(300), wide_value(mut calls)]
	mut statement_match := 0
	match u8(200) + u8(100) { 44 { statement_match = 1 } else { statement_match = 0 } }
	return [int(wide in [narrow]), int(wide in stored_narrow), int((a + b) in [u16(300)]),
		int((a + b) in stored_wide), int(wide in [narrow, u16(300)]), int((a + b) in [44]),
		int(wide in [narrow]!), int((a + b) in [u16(300)]!), int((wide) in stored_narrow),
		int(u16(300) in stored_narrow), int((u16(200) + u16(100)) in [narrow]),
		int((u16(200) + u16(100)) in stored_narrow), int(literal_call), int(stored_call),
		int(container_call), matched, statement_match, int(wide in [a + b]),
		int(wide in [u16(0), a + b]), int(narrow in [a + b]),
		int(narrow in [u16(0), a + b]), int((a + b) in [u16(44)]), int(short), calls.count]
}
', '[0, 0, 0, 1, 1, 1, 1, 1, 1, 0, 0, 1, 0, 1, 1, 1, 1, 0, 0, 1, 1, 1, 1, 4]\n')
}
