module verify

import os

// Loops that count in a field of a local struct, such as the position of a scanner.

fn fields_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{ kind: kind, executable: solver, timeout_ms: 20000 }
}

const reader_struct = 'struct Reader {
	text string
mut:
	pos int
}
'

// open_fields gives the goals of a method that are not proved, for both sizes of `int`.
fn open_fields(source string, config SolverConfig) ![]string {
	mut left := []string{}
	for bits in [32, 64] {
		program := generate_partial('fields.v', reader_struct + source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len > 0
		mut open := []string{}
		for goal in program.obligations {
			if check(goal, config)!.status != .proved { open << goal.description }
		}
		if bits == 64 {
			assert open == left, open.str()
		}
		left = open.clone()
	}
	return left
}

fn test_a_position_in_a_field_stays_in_bounds() {
	config := fields_config() or { return }
	assert open_fields('fn (mut s Reader) word() string {
	if s.pos < 0 || s.pos > s.text.len { return "" }
	start := s.pos
	for s.pos < s.text.len && s.text[s.pos] != ` ` {
		s.pos++
	}
	assert s.pos >= start && s.pos <= s.text.len
	return s.text[start..s.pos]
}', config)! == []
	assert open_fields('fn back(mut s Reader) int {
	if s.pos >= s.text.len { return 0 }
	first := s.pos
	for s.pos >= 0 && s.text[s.pos] == ` ` {
		s.pos -= 1
	}
	assert s.pos <= first
	return s.pos
}', config)! == []
}

fn test_false_claims_about_fields_are_not_proved() {
	config := fields_config() or { return }
	blanks := 'fn (mut s Reader) blanks() {
	for s.pos < s.text.len && s.text[s.pos] == ` ` { s.pos++ }
}
'
	// The position can be negative at the start if something can set it to that.
	assert open_fields(blanks + 'fn (mut s Reader) set(n int) { s.pos = n }', config)! == [
		'element index is in bounds: s.text[s.pos]',
	]
	// Otherwise it is at least zero, see `private_fields.v`.
	assert open_fields(blanks, config)! == []
	// After the loop it can be at the end.
	assert open_fields('fn (mut s Reader) next() u8 {
	if s.pos < 0 || s.pos > s.text.len { return 0 }
	for s.pos < s.text.len && s.text[s.pos] == ` ` { s.pos++ }
	return s.text[s.pos]
}', config)! == ['element index is in bounds: s.text[s.pos]']
	assert open_fields('fn (mut s Reader) last() {
	if s.pos < 0 || s.pos > s.text.len { return }
	for s.pos < s.text.len { s.pos++ }
	assert s.pos < s.text.len
}', config)! == ['assertion: assert s.pos < s.text.len']
	// An iteration that does not move.
	stuck := open_fields('fn (mut s Reader) stuck() {
	if s.pos < 0 { return }
	for s.pos < s.text.len {
		if s.text[s.pos] == ` ` { continue }
		s.pos++
	}
}', config)!
	assert stuck == [closer_claim + ': s.pos < s.text.len']
}

// A loop that gives the struct away, or writes it, gets no bounds for its fields.
fn test_no_bounds_for_fields_that_a_loop_can_change_elsewhere() {
	for body in ['s.reset() s.pos++', 'restart(mut s) s.pos++', 's = Reader{ text: s.text } s.pos++',
		's.pos = s.pos + 1', 'p := &s.pos unsafe { *p = 3 } s.pos++'] {
		program := generate_partial('fields.v', reader_struct + 'fn (mut s Reader) reset() { s.pos = -1 }
fn restart(mut s Reader) { s.pos = -1 }
fn walk(start Reader) {
	mut s := start
	for s.pos < s.text.len { ${body} }
}',
			64)!
		assert program.skipped.all(it.function_name != 'walk') || body.contains('&'), program.skipped.str()
		assert !program.obligations.any(it.function_name == 'walk'
			&& (it.description.contains('its first value')
				|| it.description.contains('past the bound'))), body
	}
}
