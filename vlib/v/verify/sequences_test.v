module verify

import os

fn sequence_solver() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	if executable != '' { return SolverConfig{ kind: kind, executable: executable } }
	path := os.find_abs_path_of_executable(kind.str()) or { return none }
	return SolverConfig{ kind: kind, executable: path }
}

fn test_array_and_string_parameter_bounds_are_guarded() ! {
	config := sequence_solver() or { return }
	source := 'fn read(values []int, index int) int
		requires index >= 0 && index < values.len
		ensures result == values[index]
		{ return values[index] }
		fn guarded(text string) bool { return text.len == 0 || text[0] <= u8(255) }
		fn fixed(values [4]u16, index u8) u16
		requires index < 4
		ensures result == values[index]
		{ return values[index] }'
	program := generate('sequences.v', source, 64)!
	assert program.functions == 3
	assert program.obligations.any(it.query().contains('QF_AUFBV'))
	assert program.obligations.any(it.inputs.any(it.name == 'values.len'))
	assert program.obligations.any(it.inputs.any(it.name == 'values[index]'))
	assert program.obligations.all(it.inputs.all(it.type_name !in ['array', 'string']))
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved, obligation.description
	}
	negative := generate('array_counterexample.v', 'fn f(values []u8, index int)
		requires index >= 0 && index < values.len
		{ assert values[index] == 0 }', 64)!
	failed := negative.obligations.filter(it.description.starts_with('assertion:'))
	assert failed.len == 1
	result := check(failed[0], config)!
	assert result.status == .disproved
	assert result.detail.contains('values[index] =')
}

fn test_unchecked_index_reports_counterexample_lengths_and_indices() ! {
	config := sequence_solver() or { return }
	program := generate('bounds.v', 'fn unchecked(values []u8, index int) u8 { return values[index] }
		fn fixed(values [3]bool, index u64) bool { return values[index] }', 64)!
	assert program.obligations.len == 2
	for obligation in program.obligations {
		result := check(obligation, config)!
		assert result.status == .disproved
		assert result.detail.contains('index =')
		if obligation.function_name == 'unchecked' {
			assert result.detail.contains('values.len =')
		}
	}
}

fn test_immutable_literals_aliases_and_modular_reads_keep_contents() ! {
	config := sequence_solver() or { return }
	source := 'fn first(values []u8) u8
		requires values.len > 0
		ensures result == values[0]
		{ return values[0] }
		fn client() {
			values := [u8(7), 8, 9]
			alias := values
			assert alias.len == 3
			assert alias[2] == 9
			assert first(values) == 7
			text := "é"
			assert text.len == 2
			assert text[0] == u8(195)
			assert text[1] == u8(169)
		}'
	program := generate('contents.v', source, 64)!
	assert program.obligations.any(it.function_name == 'client' && 'first' in it.dependencies)
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved, obligation.description
	}
}

fn test_string_order_uses_unsigned_bytes_then_length() ! {
	config := sequence_solver() or { return }
	source := "pub fn prefix(s string) {
	assert s >= ''
	assert s <= s
	if s.len == 1 && s[0] == 97 { assert s < 'ab' }
	if s.len > 1 && s[0] == 97 { assert 'a' < s }
	if s.len > 0 && s[0] >= 128 { assert s > '\\x7f' }
	if s == 'az' { assert s < 'ba' }
}
pub fn selected(flag bool, s string) {
	key := if flag { 'ab' } else { 'ac' }
	if s == 'ab' { assert s <= key }
	assert (s < 'cat') == ('cat' > s)
	assert (s <= 'cat' && s >= 'cat') == (s == 'cat')
	assert 'a\\x00b' < 'a\\x00c'
}
pub fn low(s string) bool
	requires s < 'dog'
	ensures result
{
	return s <= 'dog'
}"
	for bits in [32, 64] {
		program := generate_partial('order.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion')).len == 10
		assert program.obligations.any(it.description.starts_with('postcondition'))
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_string_order_counterexamples_and_contradictory_bounds() ! {
	config := sequence_solver() or { return }
	source := "pub fn short(s string) {
	if s.len == 1 { assert s < 'abc' }
}
pub fn strict(s string) {
	if s == 'abc' { assert s > 'abc' }
}
pub fn impossible(s string) bool
	requires s < 'abc' && s >= 'abc'
{
	return true
}"
	for bits in [32, 64] {
		program := generate_partial('order.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 3
		assert program.obligations.filter(it.kind == .precondition_satisfiable).len == 1
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .disproved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_symbolic_string_order_agrees_with_equality_and_prefixes() ! {
	config := sequence_solver() or { return }
	source := 'pub fn chain(a string, b string, c string) bool
	requires a < b && b <= c
	ensures result
{
	return c > a
}
pub fn order(a string, b string) {
	defer { assert (a < b) == (b > a) }
	assert (a <= b && b <= a) == (a == b)
	if a.len > 1 && b.len > 1 && a[0] == b[0] && a[1] > b[1] {
		assert a > b
	}
}
pub fn prefix(s string, i int) {
	if i >= 0 && i < s.len { assert s[..i] < s }
}'
	for bits in [32, 64] {
		program := generate_partial('order.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion')).len == 4
		assert program.obligations.any(it.description.starts_with('postcondition'))
		for goal in program.obligations {
			assert goal.query().contains('(set-logic QF_AUFBV)')
			result := check(goal, config)!
			assert result.status == .proved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_string_order_chains_include_exact_comparisons() ! {
	config := sequence_solver() or { return }
	source := "pub fn chain(a string, b string) {
	if a < b && b <= 'abc' { assert a < 'abc' }
	if a == b && b < 'abc' { assert a < 'abc' }
	if a >= 'abc' && 'a\\x62c' > b { assert b < a }
}
pub fn between(a string, b string) bool
	requires 'amz' >= a && b >= 'anz'
	ensures result
{
	return b > a
}
pub fn room(a string, b string) bool
	requires 'abc' < a && a < b && b < 'adc'
{
	return true
}
pub fn selected(a string, b string, flag bool) {
	key := if flag { 'abc' } else { 'adc' }
	if a < key && key <= b { assert a < b }
}
pub fn deferred(a string, b string) {
	defer { if a <= 'amz' && 'anz' <= b { assert a < b } }
	if b >= 'a\\x80z' && a <= 'a\\x7fz' { assert b > a }
}
pub fn inserted(a string, b string, c string) {
	if b == 'azz' && a == 'aaz' {
		assert a < b
		if c == 'amz' {
			assert a < c
			assert c < b
		}
	}
}"
	for bits in [32, 64] {
		program := generate_partial('mixed.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion')).len == 9
		assert program.obligations.filter(it.kind == .precondition_satisfiable).len == 2
		assert program.obligations.any(it.description.starts_with('postcondition'))
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_mixed_string_order_rejects_cycles_and_preserves_counterexamples() ! {
	config := sequence_solver() or { return }
	source := "pub fn overlap(a string, b string) {
	if a < 'adc' && 'abc' < b { assert a < b }
}
pub fn equal(a string, b string) {
	if a <= 'abc' && 'abc' <= b { assert a < b }
}
pub fn reversed(a string, b string) {
	if b == 'azz' && a == 'aaz' { assert b < a }
}
pub fn cycle(a string, b string) bool
	requires a < b && b <= 'abc' && 'abc' <= a
{
	return true
}"
	for bits in [32, 64] {
		program := generate_partial('mixed.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 4
		assert program.obligations.filter(it.kind == .precondition_satisfiable).len == 1
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .disproved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_repeated_string_order_preserves_the_comparison_budget() ! {
	config := sequence_solver() or { return }
	repeated := '\t_ = a < b\n'.repeat(max_text_observations + 1)
	source := 'pub fn repeat(a string, b string, c string) {
${repeated}
	if a < b && c <= a { assert c < b }
}'
	program := generate_partial('order.v', source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.len == 1
	assert check(program.obligations[0], config)!.status == .proved
}

fn test_symbolic_string_order_preserves_mismatches_and_rejects_cycles() ! {
	config := sequence_solver() or { return }
	source := 'pub fn short(a string, b string) {
	if a.len < b.len { assert a < b }
}
pub fn same_prefix(a string, b string) {
	if a.len == 3 && b.len == 3 && a[0] == b[0] && a[2] == b[2] {
		assert a <= b
	}
}
pub fn changed(a string, b string, c string) {
	mut x := a
	if x < b {
		x = c
		assert x < b
	}
}
pub fn cycle(a string, b string, c string) bool
	requires a < b && b <= c && c <= a
{
	return true
}'
	for bits in [32, 64] {
		program := generate_partial('order.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.description.starts_with('assertion')
			|| it.kind == .precondition_satisfiable)
		assert goals.len == 4
		for goal in goals {
			result := check(goal, config)!
			assert result.status == .disproved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_array_loops_over_if_and_match() ! {
	config := sequence_solver() or { return }
	source := 'pub fn fixed(flag bool) {
	mut a := [1, 2]!
	mut b := [3, 4]!
	mut choose := flag
	mut total := 0
	for x in (if choose { a } else { b }) {
		choose = !choose
		a[1] = 7
		b[1] = 8
		total += x
	}
	assert total == if flag { 3 } else { 7 }
}
pub fn pick(key int) {
	mut k := key
	mut total := 0
	for x in match k { 0 { [1, 2] } else { [4, 5, 6] } } {
		total += x
		k = 1
	}
	assert total == if key == 0 { 3 } else { 15 }
	mut count := 0
	for _ in if key == 0 { [1] } else { [2, 3] } { count++ }
	assert count == if key == 0 { 1 } else { 2 }
}
pub fn symbolic(key int, a []int, b []int) {
	for i, x in match key { 0 { a } else { b } } {
		if key == 0 { assert x == a[i] } else { assert x == b[i] }
	}
}
pub fn writes(flag bool) {
	mut a := [1, 2]
	mut b := [3, 4, 5]
	mut n := 0
	for i, _ in if flag { a } else { b } {
		a[0] = i
		b[0] = i
		n++
	}
	assert n == if flag { 2 } else { 3 }
}'
	for bits in [32, 64] {
		program := generate_partial('selected_array.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['fixed', 'pick', 'symbolic', 'writes'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_selected_array_loops_check_shared_writes_and_bounds() ! {
	config := sequence_solver() or { return }
	source := 'pub fn shared_buffer(flag bool) {
	mut a := [1, 2]
	mut b := [3, 4]
	for i, x in if flag { a } else { b } {
		a[1] = 7
		b[1] = 8
		if i == 1 { assert x == 2 || x == 4 }
	}
}
pub fn bounds(key int, a []int) {
	for _ in match key { 0 { [a[0]] } else { [2] } } {}
}
pub fn wrong(flag bool) {
	for x in if flag { [1]! } else { [2]! } { assert x == 1 }
}'
	for bits in [32, 64] {
		program := generate_partial('selected_array.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name == 'bounds' {
					'element index is in bounds'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['bounds', 'shared_buffer', 'wrong']
	}
}

fn test_string_loop_selects_a_branch_once() ! {
	config := sequence_solver() or { return }
	source := "pub fn choose(flag bool) {
	mut take := flag
	mut a := 'ab'
	mut b := 'xy'
	mut last := u8(0)
	for c in (if take { a } else { b }) {
		take = !take
		a = ''
		b = ''
		last = c
	}
	assert last == if flag { u8(98) } else { u8(121) }
}
pub fn pick(key int) {
	mut k := key
	mut last := u8(0)
	for c in match k {
		0 { 'a' }
		1 { 'é' }
		else { '' }
	} {
		last = c
		k = 0
	}
	assert last == if key == 0 { u8(97) } else if key == 1 { u8(169) } else { u8(0) }
}
pub fn symbolic(flag bool, a string, b string) {
	for i, c in if flag { a } else { b } {
		if flag { assert c == a[i] }
		else { assert c == b[i] }
	}
}
pub fn mixed(k int, s string) {
	for i, c in match k {
		0 { 'abc' }
		1 { '' }
		else { s }
	} {
		if k == 0 { assert c == 'abc'[i] }
		else { assert c == s[i] }
	}
}
pub fn writes(flag bool) {
	mut counts := [0]
	for _ in if flag { 'ab' } else { 'x' } {
		counts[0]++
	}
	assert counts[0] == if flag { 2 } else { 1 }
}
pub fn guarded(flag bool, s string) {
	if flag && s.len < 2 { return }
	for i, c in if flag { s[..2] } else { 'xy' } {
		if flag { assert c == s[i] }
		else { assert c == 'xy'[i] }
	}
}"
	for bits in [32, 64] {
		program := generate_partial('selected_string.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['choose', 'pick', 'symbolic', 'mixed', 'writes', 'guarded'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_string_loop_branch_counterexamples() ! {
	config := sequence_solver() or { return }
	source := "pub fn wrong(flag bool) {
	for c in if flag { 'a' } else { 'b' } { assert c == 97 }
}
pub fn bounds(key int, s string) {
	for _ in match key { 0 { s[..1] } else { '' } } {}
}
pub fn changed(flag bool) {
	mut s := 'ab'
	for i, c in if flag { s } else { 'cd' } {
		s = 'xy'
		if i == 1 { assert c == s[i] }
	}
}"
	for bits in [32, 64] {
		program := generate_partial('selected_string.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name == 'bounds' {
					'slice bounds are in range'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['bounds', 'changed', 'wrong']
	}
}

fn test_concatenated_string_loops_capture_the_bytes_once() ! {
	config := sequence_solver() or { return }
	source := "pub fn joined() {
	mut left := 'ab'
	mut right := 'cd'
	mut sum := 0
	for i, c in ((left + right)) {
		sum += int(c)
		if i == 0 {
			left = ''
			right = 'z'
		}
	}
	assert sum == 394
}
pub fn bytes() {
	mut sum := 0
	for c in 'a' + 'é' + '\\x00' {
		sum += int(c)
	}
	assert sum == 461
	for _ in '' + '' { assert false }
}
pub fn sliced() {
	mut s := 'abcd'
	mut last := u8(0)
	for c in s[1..3] + s[3..] {
		s = ''
		last = c
	}
	assert last == 100
}
pub fn symbolic(a string, b string) {
	if a.len >= max_int - b.len { return }
	for i, c in a + b {
		if i < a.len { assert c == a[i] }
		else { assert c == b[i - a.len] }
	}
}
pub fn suffix(s string) {
	if s.len >= max_int - 1 { return }
	for i, c in s + '!' {
		if i == s.len { assert c == 33 }
		else { assert c == s[i] }
	}
}
pub fn binding() {
	mut s := 'ab'
	mut last := u8(0)
	for c in (s) {
		last = c
		s = 'xy'
	}
	assert last == 121
}"
	for bits in [32, 64] {
		program := generate_partial('joined.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['joined', 'bytes', 'sliced', 'symbolic', 'suffix', 'binding'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_concatenated_string_loops_keep_safety_checks() ! {
	config := sequence_solver() or { return }
	source := "pub fn wrong() {
	mut suffix := 'cd'
	for i, c in 'ab' + suffix {
		suffix = 'xy'
		if i == 2 { assert c == suffix[0] }
	}
}
pub fn length(a string, b string) {
	for _ in a + b {}
}
pub fn bounds(a string) {
	for _ in a[..1] + 'b' {}
}"
	for bits in [32, 64] {
		program := generate_partial('joined.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := match goal.function_name {
					'length' { 'sequence length is in range' }
					'bounds' { 'slice bounds are in range' }
					else { 'assertion:' }
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['bounds', 'length', 'wrong']
	}
}

fn test_mutable_string_loops_read_current_length_and_bytes() ! {
	config := sequence_solver() or { return }
	source := "pub fn replace() {
	mut s := 'abc'
	mut sum := 0
	for i, c in s {
		if i == 0 { s = 'xyz' }
		sum += int(c)
	}
	assert sum == 340
}
pub fn shorten(flag bool) {
	mut s := 'ab'
	mut last := u8(0)
	for i, c in s {
		last = c
		if i == 0 && flag { s = '' }
	}
	assert last == if flag { u8(97) } else { u8(98) }
}
pub fn extend() {
	mut s := 'a'
	mut last := u8(0)
	for i, c in s {
		if i == 0 {
			s = 'xyz'
			continue
		}
		last = c
	}
	assert last == 122
}
pub fn empty() {
	mut s := ''
	for _ in s { s = 'x' }
	assert s == ''
	mut sum := 0
	for c in 'ab' { sum += int(c) }
	assert sum == 195
}
pub fn symbolic(x string) {
	mut s := x
	for i, c in s { assert c == s[i] }
	// Use up the expansion budget before checking a loop that changes s.len.
	for _ in 0 .. 64 {}
	for i, c in s {
		assert c == s[i]
		s = ''
	}
}"
	for bits in [32, 64] {
		program := generate_partial('mutable_strings.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['replace', 'shorten', 'extend', 'empty', 'symbolic'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_mutable_string_loops_reject_stale_bytes_and_bounds() ! {
	config := sequence_solver() or { return }
	source := "pub fn stale() {
	mut s := 'ab'
	for i, c in s {
		if i == 0 { s = 'xy' }
		if i == 1 { assert c == 98 }
	}
}
pub fn extra() {
	mut s := 'a'
	mut last := u8(0)
	for c in s {
		last = c
		s = 'xy'
	}
	assert last == 97
}
pub fn cleared(x string) {
	mut s := x
	for _ in 0 .. 64 {}
	for i, _ in s {
		s = ''
		_ = s[i]
	}
}"
	for bits in [32, 64] {
		program := generate_partial('stale_strings.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name == 'cleared' {
					'element index is in bounds'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['cleared', 'extra', 'stale']
	}
}

fn test_float_array_literals() ! {
	config := sequence_solver() or { return }
	source := 'pub fn plain() {
	mut a := [1.0, 2.0]
	assert a.first() == 1.0
	assert a.last() == 2.0
	assert a[0] + a[1] == 3.0
	a[0] = 0.25
	a << 4.0
	assert a.first() == 0.25
	assert a.last() == 4.0
	assert a[1] == 2.0
}
pub fn precise() {
	a := [f32(1.5), -0.25, 2]!
	assert a[0] == f32(1.5)
	assert a[1] == f32(-0.25)
	assert a.last() == f32(2)
	part := a[1..3]
	assert part[0] == f32(-0.25)
	b := [16777217.0, f32(2)]
	assert f64(b.first()) == 16777216.0
	c := [f32(1), f64(16777217.0)]
	assert c.last() == 16777217.0
	d := [1, 0.25, -0.5]
	assert d[0] == 1.0
	assert d.last() == -0.5
}
pub fn variable(x f64, y f32) {
	a := [x, -0.0]
	if x > 0.0 { assert a[0] > 0.0 }
	assert a.last() == 0.0
	b := [y, x]
	if x == 16777217.0 { assert b[1] == 16777217.0 }
	if y == f32(0.5) { assert b[0] == 0.5 }
}'
	for bits in [32, 64] {
		program := generate_partial('float_arrays.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 18
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_float_array_literal_counterexamples() ! {
	config := sequence_solver() or { return }
	source := 'pub fn wrong() {
	a := [1.0, 2.0]
	assert a.last() == 1.0
}
pub fn rounded() {
	a := [f32(0), 16777217.0]
	assert f64(a.last()) == 16777217.0
}
pub fn nan(x f64) {
	a := [x, 2.0]
	assert a[0] == x
}
pub fn bounds(i int) f64 {
	a := [1.0, 2.0]!
	return a[i]
}
pub fn zero() f64 {
	a := [1.0, -0.0]
	return 1.0 / a.last()
}'
	for bits in [32, 64] {
		program := generate_partial('float_arrays.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := match goal.function_name {
					'bounds' { 'element index is in bounds:' }
					'zero' { 'floating-point divisor is nonzero:' }
					else { 'assertion:' }
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['bounds', 'nan', 'rounded', 'wrong', 'zero']
	}
}

fn test_fixed_array_literals_use_the_declared_storage_type() ! {
	config := sequence_solver() or { return }
	source := 'type Reading = f32
fn stored() {
	a := [3]f32[16777217.0, 16777217, -16777217.0]
	assert f64(a[0]) == 16777216.0
	assert f64(a[1]) == 16777216.0
	assert f64(a[2]) == -16777216.0
	b := [1]Reading[16777217.0]
	part := b[..]
	assert f64(part[0]) == 16777216.0
	c := [1]f64[16777217]
	assert c[0] == 16777217.0
}
fn unrounded() {
	a := [1]f32[f64(16777217.0)]
	assert f64(a[0]) == 16777217.0
}
fn large() {
	a := [1]f64[0xffffffffffffffff]
	assert a[0] < 1.0e19
}
fn narrow() {
	mut a := [1]u8[255]
	a[0]++
	assert int(a[0]) == 256
}'
	for bits in [32, 64] {
		program := generate_partial('fixed_storage.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 8
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description.all_before(':')}'
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['large assertion', 'narrow addition does not overflow', 'narrow assertion',
			'unrounded assertion']
	}
}

fn test_local_struct_array_reads() ! {
	config := sequence_solver() or { return }
	source := 'struct Point {
mut:
	x int
}
struct Entry {
	p Point
	name string
	data [2]int
}
fn select_entry(a Entry, b Entry, i u64) {
	items := [a, b]
	assert items.first().p.x == a.p.x
	assert items.last().data[1] == b.data[1]
	if i < 2 {
		entry := items[i]
		if i == 0 {
			assert entry == a
		} else {
			assert entry == b
		}
	}
}
fn copies() {
	mut a := Point{1}
	items := [a, Point{2}]!
	a.x = 3
	mut b := items[0]
	b.x = 4
	assert items.first().x == 1
	assert items.last().x == 2
	assert items[0].x != b.x
}
fn found(a Point, b Point, c Point) {
	items := [a, b, a]
	assert items[items.index(b)] == b
	if c in items {
		assert items[items.last_index(c)].x == c.x
	}
}'
	for bits in [32, 64] {
		program := generate_partial('reads.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 9
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_struct_array_spreads_keep_copied_fields() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
struct Entry {
	item Item
	name string
	data [2]int
}
fn entries(a Entry, b Entry, i int) {
	items := [a, b]
	tail := [b, a]!
	part := [a, ...items, b, ...tail]
	assert part.len == 6
	assert part.first() == a
	assert part.last() == a
	if i >= 0 && i < items.len {
		assert part[i+1].name == items[i].name
		assert part[i+1].item == items[i].item
		assert part[i+1].data[1] == items[i].data[1]
	}
}
fn copies() {
	items := [Item{1}, Item{2}]
	part := [...items]
	combined := [...[Item{0}, ...items], ...[Item{3}]!]
	assert combined.last().x == 3
	assert combined[1].x == 1
	again := [...part.clone(), ...items]
	unsafe { items[1].x = 4 }
	assert part[1].x == 2
	unsafe { part[0].x = 5 }
	assert again.first().x == 1
	assert again.last_index(Item{2}) == 3
}
fn loop_copy() {
	items := [Item{1}, Item{2}]
	mut sum := 0
	for i, item in [Item{0}, ...items] {
		if i == 0 { unsafe { items[1].x = 9 } }
		sum += item.x
	}
	assert sum == 3
}
fn slices(lo int, hi int) {
	items := [Item{1}, Item{2}, Item{3}]
	if lo < 0 || hi < lo || hi > 3 { return }
	part := [...items[lo..hi], Item{4}, ...items[..lo]]
	assert part.len == hi+1
	assert part[hi-lo].x == 4
	assert part.index(Item{4}) == hi-lo
	if lo > 0 { assert part.last().x == lo }
	if hi > lo { assert part[0].x == lo+1 }
	assert items[0].x == 1
}'
	for bits in [32, 64] {
		program := generate_partial('spreads.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['entries', 'copies', 'loop_copy', 'slices'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_struct_spreads_keep_length_and_alias_without_saved_fields() ! {
	config := sequence_solver() or { return }
	tail := ', Item{1}'.repeat(max_copied_elements)
	source := 'struct Item {
	x int
}
type Draft = Item
fn (a []Draft) reverse() []Draft { return []Draft{} }
fn (a []Draft) clone() []Draft { return [Draft{9}] }
fn slices(a []Item, lo int, hi int) {
	if lo < 0 || hi < lo || hi > a.len { return }
	items := [...a[lo..hi], ...a[..lo]]
	assert items.len == hi
	back := items.reverse()
	if hi > 0 { _ = back[hi-1] }
}
fn guarded(a []Draft) {
	items := [...a]
	assert items.len == a.len
	saved := items.clone()
	if saved.len > 0 { _ = saved[0] }
}
fn large() {
	a := [Item{0}${tail}]
	items := [...a, Draft{2}]
	back := items.reverse()
	assert back.len == a.len + 1
	_ = back[a.len]
}
fn combined() {
	a := [Item{0}, Item{1}, Item{2}]
	b := [...a, ...a, ...a]
	items := [...b, ...b]
	assert items.len == 18
}
fn empty() {
	items := [...[]Draft{}, Item{1}]
	assert items.len == 1
	back := items.reverse()
	_ = back.last()
}
fn overflow(a []Item) {
	items := [...a, Item{1}]
	_ = items.len
}
fn bounds(a []Item) {
	items := [...a]
	_ = items[a.len]
}
fn initializer(n int) {
	a := [Item{0}${tail}]
	items := [...a, Item{10/n}]
	_ = items.len
}'
	for bits in [32, 64] {
		program := generate_partial('spread_lengths.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['slices', 'guarded', 'large'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('element index is in bounds')), name
		}
		assert program.obligations.any(it.function_name == 'combined'
			&& it.description.starts_with('assertion'))
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['bounds element index is in bounds', 'empty array is not empty',
			'initializer division divisor is nonzero', 'overflow sequence length is in range'], failures.str()
	}
}

fn test_empty_struct_spreads_keep_the_other_fields_and_first_type() ! {
	config := sequence_solver() or { return }
	empties := '...empty, '.repeat(max_copied_elements + 1)
	source := 'struct Item {
	x int
}
type Draft = Item
fn (a []Draft) reverse() []Draft { return []Draft{} }
fn prefix(a []Item) {
	items := [...a[..0], Draft{3}, Draft{4}]
	back := items.reverse()
	assert back[0].x == 4
	assert back.last().x == 3
}
fn symbolic(a []Item, i int) {
	if i < 0 || i > a.len { return }
	items := [Item{1}, ...a[i..i], Item{2}]
	assert items[1].x == 2
	assert items.index(Item{1}) == 0
}
fn repeated() {
	empty := []Item{}
	items := [${empties}Item{7}]
	assert items.first().x == 7
}
fn nested() {
	empty := [...[]Item{}, ...[]Item{}]
	assert empty.len == 0
	items := [...empty, Draft{2}]
	joined := [...items, Draft{3}]
	back := joined.reverse()
	assert back.last().x == 2
}
fn override(a []Draft) {
	items := [...a[..0], Item{3}]
	back := items.reverse()
	_ = back.last()
}
fn all_empty() {
	items := [...[]Item{}, ...[]Item{}]
	_ = items.first()
}
fn bounds(a []Item, i int) {
	items := [...a[i..i], Item{1}]
	_ = items[0]
}
fn nonempty(a []Item) {
	if a.len != 1 { return }
	items := [...a[..1], Item{2}]
	assert items[0].x == 2
}'
	for bits in [32, 64] {
		program := generate_partial('empty_spreads.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['prefix', 'symbolic', 'repeated', 'nested'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion')), name
		}
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['all_empty array is not empty', 'bounds slice bound is not negative',
			'bounds slice bounds are in range', 'nonempty assertion', 'override array is not empty'], failures.str()
	}
}

fn test_struct_array_spreads_reject_unsafe_reads() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
fn stale() {
	items := [Item{1}, Item{2}]
	part := [...items]
	unsafe { part[0].x = 4 }
	assert part.first().x == 1
}
fn wrong() {
	items := [Item{1}, Item{2}]
	part := [...items]
	unsafe { items[1].x = 4 }
	assert part[1].x == 4
}
fn bounds(lo int, hi int) {
	items := [Item{1}, Item{2}]
	part := [Item{0}, ...items[lo..hi]]
	_ = part.first()
}
fn zero() {
	items := [Item{1}, Item{0}]
	part := [Item{3}, ...items]
	_ = 6 / part.last().x
}
fn initializer(x int) {
	items := [Item{1}]
	part := [...items, Item{6 / x}]
	_ = part.len
}'
	for bits in [32, 64] {
		program := generate_partial('spread_errors.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		failures.sort()
		assert failures == ['bounds', 'bounds', 'bounds', 'initializer', 'stale', 'wrong', 'zero'], failures.str()
	}
}

fn test_reversed_struct_arrays_keep_fields_and_slice_offsets() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
struct Entry {
	item Item
	name string
	data [2]int
}
fn entries(a Entry, b Entry, i int) {
	items := [a, b, a, b]
	part := items.reverse()
	assert part.index(b) == 0
	assert part.last_index(a) == 3
	if i >= 0 && i < 4 {
		assert part[i].name == items[3-i].name
		assert part[i].item == items[3-i].item
		assert part[i].data[1] == items[3-i].data[1]
	}
}
fn copies() {
	items := [Item{1}, Item{2}]
	again := items.reverse().reverse()
	part := [...items.reverse(), Item{3}]
	assert part.first().x == 2
	single := items[1..].reverse()
	unsafe { items[1].x = 9 }
	assert single.first().x == 2
	assert again[1].x == 2
	other := [Item{3}, Item{4}]
	copy := other.reverse()
	unsafe { copy[0].x = 5 }
	assert other.last().x == 4
}
fn loop_copy() {
	items := [Item{1}, Item{2}]
	mut sum := 0
	for i, item in items.reverse() {
		if i == 0 { unsafe { items[0].x = 9 } }
		sum = sum * 10 + item.x
	}
	assert sum == 21
}
fn slices(lo int, hi int) {
	items := [Item{1}, Item{2}, Item{3}]
	if lo < 0 || hi < lo || hi > 3 { return }
	part := items[lo..hi].reverse()
	assert part.len == hi-lo
	if hi > lo {
		assert part.first().x == hi
		assert part.last().x == lo+1
		assert part.index(Item{hi}) == 0
		assert part.last_index(Item{lo+1}) == hi-lo-1
	} else {
		assert Item{1} !in part
	}
}'
	for bits in [32, 64] {
		program := generate_partial('reverse.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['entries', 'copies', 'loop_copy', 'slices'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_reversed_struct_arrays_reject_unsafe_reads() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
fn wrong() {
	part := [Item{1}, Item{2}].reverse().clone()
	assert part.first().x == 1
}
fn stale() {
	items := [Item{1}, Item{2}]
	part := items.reverse()
	unsafe { part[0].x = 3 }
	assert part[0].x == 2
}
fn empty() {
	items := [Item{1}, Item{2}]
	part := items[1..1].reverse()
	_ = part.last()
}
fn bounds(i int) {
	items := [Item{1}, Item{2}]
	part := items[i..].reverse()
	_ = part.len
}
fn initializer(n int) {
	part := [Item{1}, Item{5 / n}].reverse()
	_ = part.len
}'
	for bits in [32, 64] {
		program := generate_partial('reverse_errors.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		failures.sort()
		assert failures == ['bounds', 'bounds', 'empty', 'initializer', 'stale', 'wrong'], failures.str()
	}
}

fn test_cloned_struct_arrays_keep_fields_and_slice_offsets() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
struct Entry {
	item Item
	name string
	data [2]int
}
struct Other { x int }
fn (a Other) + (b Other) Other { return Other{b.x} }
fn copies(a Entry, b Entry) {
	items := [a, b, a]
	part := items.clone()
	assert part.first().item.x == a.item.x
	assert part.last().name == a.name
	assert part[1].data[1] == b.data[1]
	assert part.index(a) == 0
	assert part.last_index(a) == 2
	assert b in part
	for i, entry in part.clone() { assert entry.name == items[i].name }
}
fn nested(lo int, hi int, k int) {
	items := [Item{1}, Item{2}, Item{3}, Item{4}]
	if lo < 0 || hi <= lo || hi > items.len || k < 0 || k >= hi-lo { return }
	view := items[lo..hi].clone()
	part := view[k..].clone()
	assert part.first().x == lo+k+1
	assert part.last().x == hi
	assert part.index(Item{lo+k+1}) == 0
	assert part.last_index(Item{hi}) == part.len-1
	assert items[lo] == view[0]
	empty := items[1..1].clone()
	assert Item{1} !in empty
}
fn independent() {
	items := [Item{1}, Item{2}].clone()
	part := items.clone().clone()
	unsafe { items[1].x = 4 }
	assert part[1].x == 2
	mut sum := 0
	for i, item in part.clone() {
		if i == 0 { unsafe { part[1].x = 3 } }
		sum += item.x
	}
	assert sum == 3
}'
	for bits in [32, 64] {
		program := generate_partial('clones.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['copies', 'nested', 'independent'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_struct_array_clones_reject_unsafe_reads() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
fn escaped() {
	items := [Item{1}, Item{2}]
	part := items.clone()
	mut other := unsafe { part }
	other[0].x = 3
	assert part.first().x == 1
}
fn stale() {
	items := [Item{1}, Item{2}]
	unsafe { items[1].x = 4 }
	part := items.clone()
	assert part[1].x == 2
}
fn wrong() {
	items := [Item{1}, Item{2}]
	part := items.clone()
	unsafe { items[1].x = 4 }
	assert part[1].x == 4
}
fn bounds(i int) {
	items := [Item{1}, Item{0}]
	part := items[i..].clone()
	_ = part.first()
}
fn zero() {
	items := [Item{1}, Item{0}]
	part := items.clone()
	_ = 6 / part.last().x
}'
	for bits in [32, 64] {
		program := generate_partial('clone_errors.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		failures.sort()
		assert failures == ['bounds', 'bounds', 'bounds', 'escaped', 'stale', 'wrong', 'zero'], failures.str()
	}
}

fn test_struct_array_copies_match_the_declared_element_alias() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
type Draft = Item
type Revision = Draft
type Other = Item
fn (a []Draft) reverse() []Draft { return []Draft{} }
fn (a []Draft) clone() []Draft { return [Draft{9}] }
fn guarded(a Draft, b Draft, i int) {
	items := [a, b]
	part := items.reverse()
	saved := items.clone()
	assert part.len >= 0
	if i >= 0 && i < saved.len {
		_ = saved[i]
		_ = saved.first()
		_ = saved.last()
	}
}
fn typed(items []Draft) {
	part := items.reverse()
	if part.len > 0 { _ = part[0] }
}
fn fixed_slice(lo int) {
	items := [Draft{1}, Draft{2}]!
	if lo < 0 || lo > items.len { return }
	tail := items[lo..]
	part := tail.clone()
	if part.len > 0 { _ = part[0] }
}
fn builtin_copies() {
	items := [Item{1}, Item{2}]
	part := items.reverse()
	assert part[0].x == 2
	a := Revision{1}
	b := Revision{2}
	revisions := [a, b]
	back := revisions.reverse()
	saved := back.clone()
	assert saved[1].x == 1
	more := [Other{3}, Other{4}]
	all := [Other{5}, ...more, ...more]
	flipped := all.reverse()
	assert flipped.first().x == 4
	assert flipped.last().x == 5
}
fn empty() {
	items := [Draft{1}, Draft{2}]
	part := items.reverse()
	_ = part.last()
}
fn wrong_length() {
	items := [Draft{1}, Draft{2}]
	part := [Draft{3}, ...items]
	saved := part.clone()
	assert saved.len == 3
}
fn wrong_field() {
	items := [Draft{1}, Draft{2}]
	part := items.clone()
	if part.len > 0 { assert part[0].x == 1 }
}'
	for bits in [32, 64] {
		program := generate_partial('array_aliases.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['guarded', 'typed', 'fixed_slice', 'builtin_copies'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('element index is in bounds')), name
		}
		assert program.obligations.count(it.function_name == 'guarded'
			&& it.description.starts_with('array is not empty')) == 2
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		failures.sort()
		assert failures == ['empty', 'wrong_field', 'wrong_length'], failures.str()
	}
}

fn test_mixed_struct_array_copies_use_the_first_operand_or_explicit_type() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
type Draft = Item
fn (a []Draft) reverse() []Draft { return []Draft{} }
fn (a []Draft) clone() []Draft { return [Draft{9}] }
fn mixed(a Item, b Draft) {
	items := [a, b]
	back := items.reverse()
	assert back[0].x == b.x
	drafts := [b, a]
	saved := drafts.clone()
	if saved.len > 0 { _ = saved.first() }
}
fn spread() {
	items := [Item{1}]
	drafts := [Draft{2}]
	joined := [...items, ...drafts]
	back := joined.reverse()
	assert back[0].x == 2
	more := [Item{3}, ...drafts]
	saved := more.clone()
	assert saved.last().x == 2
	empty_prefix := [...items[..0], Draft{3}, Draft{4}]
	flipped := empty_prefix.reverse()
	assert flipped[0].x == 4
}
fn fixed(lo int) {
	items := [Item{1}, Draft{2}]!
	if lo < 0 || lo >= items.len { return }
	part := items[lo..]
	back := part.reverse()
	assert back.first().x == 2
}
fn typed(flag bool) {
	items := [2]Item[if flag { Draft{1} } else { Draft{3} }, Item{2}]
	part := items[..]
	saved := part.clone()
	assert saved[1].x == 2
}
fn empty() {
	items := [Draft{1}, Item{2}]
	part := items.reverse()
	_ = part.last()
}
fn typed_empty(flag bool) {
	items := [2]Draft[if flag { Item{1} } else { Item{3} }, Item{2}]
	part := items[..]
	back := part.reverse()
	_ = back.first()
}
fn wrong_length() {
	drafts := [Draft{1}]
	items := [...drafts[..0], Item{2}, Item{3}]
	part := items.clone()
	assert part.len == 2
}
fn wrong_order() {
	items := [Item{1}, Draft{2}]
	back := items.reverse()
	assert back[0].x == 1
}'
	for bits in [32, 64] {
		program := generate_partial('mixed_array_aliases.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['mixed', 'spread', 'fixed', 'typed'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assert')), name
		}
		for name in ['mixed', 'empty'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('array is not empty')), name
		}
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		failures.sort()
		assert failures == ['empty', 'typed_empty', 'wrong_length', 'wrong_order'], failures.str()
	}
}

fn test_struct_array_copy_dispatch_survives_unknown_fields() ! {
	config := sequence_solver() or { return }
	tail := ', Item{2}'.repeat(max_copied_elements)
	source := 'struct Item {
mut:
	x int
}
type Draft = Item
fn (a []Draft) reverse() []Draft { return []Draft{} }
fn (a []Draft) clone() []Draft { return [Draft{9}] }
fn change(mut x Item) Item {
	x.x = 7
	return Item{4}
}
fn copies(lo int) {
	mut x := Item{1}
	items := [Item{2}, change(mut x)]!
	if lo < 0 || lo > items.len { return }
	part := items[lo..]
	back := part.reverse()
	assert back.len == 2 - lo
	saved := back.clone()
	if lo < 2 { _ = saved[0] }
}
fn guarded() {
	mut x := Item{1}
	items := [Draft{1}, change(mut x)]
	saved := items.clone()
	if saved.len > 0 { _ = saved.last() }
}
fn large() {
	items := [Item{1}${tail}]
	back := items.reverse()
	assert back.len == items.len
	_ = back[items.len - 1]
}
fn empty() {
	items := [Draft{1}${tail}]
	back := items.reverse()
	_ = back.last()
}
fn changed(flag bool) {
	mut x := Item{1}
	items := [2]Item[if flag {
		x.x = 3
		Draft{1}
	} else {
		Draft{2}
	}, x]
	part := items[..]
	back := part.reverse()
	if flag && back.len > 0 { assert back[0].x == 1 }
}'
	for bits in [32, 64] {
		program := generate_partial('copy_types.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['copies', 'large', 'changed'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('element index is in bounds')), name
		}
		for name in ['guarded', 'empty'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('array is not empty')), name
		}
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				if goal.function_name == 'changed' {
					assert goal.description.starts_with('assertion'), goal.description
				}
				failures << goal.function_name
			}
		}
		failures.sort()
		assert failures == ['changed', 'empty'], failures.str()
	}
}

fn test_struct_array_alias_and_base_overrides_have_distinct_results() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
type Draft = Item
fn (a []Item) reverse() int { return 9 }
fn (a []Draft) reverse() []Draft { return [Draft{7}] }
fn check() {
	items := [Item{1}, Item{2}]
	n := items.reverse()
	assert n == n
	drafts := [Draft{1}, Draft{2}]
	part := drafts.reverse()
	if part.len > 0 { _ = part[0] }
}'
	for bits in [32, 64] {
		program := generate_partial('distinct.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 2
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.description
		}
	}
}

fn test_struct_array_copy_methods_use_the_declared_result_type() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
struct Other {
	x int
}
fn (a []Item) reverse() []Item { return []Item{} }
fn (a []Item) clone() []int { return [9] }
fn guarded(i int) {
	items := [Item{1}, Item{2}]
	part := items.reverse()
	saved := items.clone()
	assert part.len >= 0
	if i >= 0 && i < part.len {
		_ = part[i]
		_ = part.first()
		_ = part.last()
	}
	if saved.len > 0 {
		_ = saved[0]
	}
}
fn typed(items []Item) {
	part := items.reverse()
	if part.len > 0 { _ = part[part.len-1] }
}
fn builtin_copy() {
	items := [Other{1}, Other{2}]
	part := items.reverse()
	saved := items.clone()
	assert part.len == 2
	assert part[0].x == 2
	assert saved.first().x == 1
}
fn empty() {
	items := [Item{1}, Item{2}]
	part := items.reverse()
	if items.len > 0 { _ = part.first() }
}
fn unchecked(i int) {
	items := [Item{1}, Item{2}]
	part := items.clone()
	_ = part[i]
}'
	for bits in [32, 64] {
		program := generate_partial('copy_methods.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['guarded', 'typed', 'builtin_copy'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('element index is in bounds')), name
		}
		assert program.obligations.count(it.function_name == 'guarded'
			&& it.description.starts_with('array is not empty')) == 2
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		failures.sort()
		assert failures == ['empty', 'unchecked'], failures.str()
	}
}

fn test_struct_array_copy_override_does_not_keep_stale_fields() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
fn (a []Item) reverse() []Item {
	if a.len > 0 { unsafe { a[0].x = 8 } }
	return [Item{7}]
}
fn stale() {
	items := [Item{1}, Item{2}]
	part := items.reverse()
	_ = part.len
	assert items.first().x == 1
}'
	for bits in [32, 64] {
		program := generate_partial('copy_write.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.description.starts_with('assertion:'))
		assert goals.len == 1
		assert check(goals[0], config)!.status == .disproved
	}
}

fn test_struct_array_copy_overrides_can_change_length_and_fields() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
fn (a []Item) clone() []Item { return [Item{9}] }
fn length() {
	items := [Item{1}, Item{2}]
	part := items.clone()
	assert part.len == 2
}
fn check() {
	items := [Item{1}, Item{2}]
	part := items.clone()
	assert part[0].x == 1
}
fn (a []Item) reverse() []Item { return [Item{9}] }
fn reverse_length() {
	items := [Item{1}, Item{2}]
	part := items.reverse()
	assert part.len == 2
}
fn reverse_value() {
	items := [Item{1}, Item{2}]
	part := items.reverse()
	assert part[0].x == 2
}'
	for bits in [32, 64] {
		program := generate_partial('override.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.description.starts_with('assertion:'))
		assert goals.len == 4
		for goal in goals {
			assert check(goal, config)!.status == .disproved, goal.description
		}
	}
}

fn test_struct_array_copies_through_nested_slices() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
fn nested(i int, j int) {
	if i < 0 || i > 3 || j < 0 || j > 3 - i { return }
	a := [Item{1}, Item{2}, Item{3}]
	b := [Item{0}, ...a[i..][..j], Item{4}]
	assert b[j+1].x == 4
	if j > 0 { assert b[j].x == a[i+j-1].x }
}
fn copies(i int) {
	if i < 0 || i > 2 { return }
	a := [Item{1}, Item{2}, Item{3}, Item{4}]
	b := a[i..][1..].reverse()
	assert b.first().x == 4
	assert b.last().x == a[i+1].x
	c := a.reverse()[1..].clone()
	assert c.first().x == 3
}
fn literals() {
	a := [Item{1}, Item{2}, Item{3}][1..].reverse()
	assert a.index(Item{2}) == 1
	b := [Item{1}, Item{2}]![1..].clone()
	assert b[0].x == 2
	c := [...b, Item{3}][1..].clone()
	assert c.first().x == 3
}
fn inner() {
	a := [Item{1}, Item{2}]
	b := a[3..][..0].clone()
	_ = b.len
}
fn outer() {
	a := [Item{1}, Item{2}]
	b := [...a[1..][..2], Item{0}]
	_ = b.len
}
fn empty() {
	b := [Item{3}, Item{4}][1..][1..].reverse()
	_ = b.first()
}
fn stale() {
	mut a := [Item{1}, Item{2}]
	a[1] = Item{3}
	b := a[1..][..1].clone()
	assert b[0].x == 2
}'
	for bits in [32, 64] {
		program := generate_partial('nested_slices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['nested', 'copies', 'literals'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion')), name
		}
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['empty array is not empty', 'inner slice bounds are in range',
			'outer slice bounds are in range', 'stale assertion'], failures.str()
	}
}

fn test_nested_struct_slices_keep_copy_overrides() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
type Draft = Item
fn (a []Draft) reverse() []Item { return []Item{} }
fn builtin() {
	a := [Item{1}, Item{2}]
	b := a[1..][..1].reverse()
	assert b.first().x == 2
}
fn custom() {
	a := [Draft{1}, Draft{2}]
	b := a[1..][..1].reverse()
	_ = b.first()
}'
	for bits in [32, 64] {
		program := generate_partial('slice_override.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		assert failures == ['custom array is not empty'], failures.str()
	}
}

fn test_fixed_struct_slices_dispatch_on_the_dynamic_element_type() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
type Draft = Item
fn (a []Draft) reverse() []Item { return []Item{} }
fn (a []Draft) clone() []Item { return []Item{} }
fn mixed(i int) {
	if i < 0 || i > 1 { return }
	a := [Item{1}, Draft{2}, Item{3}]!
	b := a[i..][1..].reverse()
	assert b.first().x == 3
	assert b.last().x == a[i+1].x
	c := a[1..].clone()
	assert c[0].x == 2
}
fn literals(flag bool) {
	b := [Item{1}, Item{2}]![..].reverse()
	assert b.first().x == 2
	c := [2]Item[if flag { Draft{1} } else { Draft{3} }, Item{2}][1..].clone()
	assert c.first().x == 2
}
fn parameter(a [3]Item) {
	b := a[1..].clone()
	assert b.len == 2
}
fn custom() {
	a := [Draft{1}, Item{2}]!
	b := a[..][..1].clone()
	_ = b.first()
}
fn explicit(flag bool) {
	a := [2]Draft[if flag { Item{1} } else { Item{3} }, Item{2}]
	b := a[..].reverse()
	_ = b.last()
}
fn temporary() {
	b := [Draft{1}, Draft{2}]![..].reverse()
	_ = b.first()
}
fn bounds() {
	a := [Item{1}, Item{2}]!
	b := a[1..][..2].clone()
	_ = b.len
}'
	for bits in [32, 64] {
		program := generate_partial('fixed_slice_methods.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['mixed', 'literals', 'parameter'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion')), name
		}
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['bounds slice bounds are in range', 'custom array is not empty',
			'explicit array is not empty', 'temporary array is not empty'], failures.str()
	}
}

fn test_struct_array_literal_copy_dispatch() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
type Draft = Item
fn (a []Draft) reverse() []Item { return []Item{} }
fn (a []Draft) clone() []Item { return []Item{} }
fn copies(a Item, b Draft) {
	saved := [a, b].clone()
	assert saved[1].x == b.x
	back := [Item{1}, Draft{2}].reverse()
	assert back.first().x == 2
	tail := [Item{1}, Draft{2}][1..].clone()
	assert tail.first().x == 2
}
fn spreads() {
	a := [Item{1}, Item{2}]!
	b := [...a, Draft{3}][1..].reverse()
	assert b.last().x == 2
	c := [...[]Item{}, Draft{4}].clone()
	assert c.first().x == 4
}
fn initialized() {
	a := []Item{len: 3}.reverse()
	assert a.len == 3
}
fn custom() {
	a := [Draft{1}, Item{2}].clone()
	_ = a.first()
}
fn leading() {
	a := [Draft{1}]
	b := [...a[..0], Item{2}].reverse()
	_ = b.last()
}
fn empty() {
	a := []Draft{}.clone()
	_ = a.first()
}
fn overflow(a []Draft) {
	b := [...a, Item{2}].reverse()
	_ = b.len
}
fn bounds() {
	a := [Item{1}][..2].clone()
	_ = a.len
}'
	for bits in [32, 64] {
		program := generate_partial('literal_copy_methods.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['copies', 'spreads', 'initialized'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion')), name
		}
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['bounds slice bounds are in range', 'custom array is not empty',
			'empty array is not empty', 'leading array is not empty',
			'overflow sequence length is in range'], failures.str()
	}
}

fn test_chained_struct_array_copies_use_each_methods_result_type() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
type Draft = Item
type Revision = Item
fn (a []Draft) clone() []Item { return []Item{} }
fn (a []Revision) reverse() []Draft { return [Draft{9}] }
fn copies(i int) {
	if i < 0 || i > 1 { return }
	a := [Item{1}, Item{2}, Item{3}]
	b := a.reverse()[i..].clone().reverse()
	assert b.first().x == 1
	assert b.last().x == a[2-i].x
	c := [...a.clone(), Draft{4}].reverse()
	assert c.first().x == 4
}
fn guarded(a []Revision) {
	b := a.reverse().clone()
	assert b.len >= 0
	if b.len > 0 { _ = b.first() }
}
fn changed() {
	a := [Revision{1}]
	b := a.reverse().clone()
	_ = b.last()
}
fn inner() {
	a := [Draft{1}]
	b := a.clone().reverse()
	_ = b.first()
}
fn outer() {
	a := [Draft{1}]
	b := [...a, Item{2}].reverse()[1..].clone()
	_ = b.last()
}
fn bounds() {
	a := [Item{1}]
	b := a.clone()[..2].reverse()
	_ = b.len
}'
	for bits in [32, 64] {
		program := generate_partial('chained_copies.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['copies', 'guarded'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion')), name
		}
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['bounds slice bounds are in range', 'changed array is not empty',
			'inner array is not empty', 'outer array is not empty'], failures.str()
	}
}

fn test_struct_array_copies_on_call_results() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
type Draft = Item
struct Source {
	id int
}
fn (items []Draft) clone() []Item { return []Item{} }
fn (items []Draft) reverse() []Item { return []Item{} }
fn entries(x int) []Item { return [Item{x}] }
fn drafts() []Draft { return [Draft{7}] }
fn (s Source) items() []Item { return [Item{s.id}] }
fn (s Source) clone() []Draft { return [Draft{s.id}] }
fn guarded(s Source) {
	a := entries(3)[..0].clone().reverse()
	assert a.len == 0
	b := s.items()[..0].reverse()
	assert b.len == 0
	c := drafts().clone()
	assert c.len >= 0
	if c.len > 0 { _ = c.first() }
}
fn empty() {
	a := drafts().reverse()
	_ = a.first()
}
fn nested(s Source) {
	a := s.clone().clone()
	_ = a.last()
}
fn divisor(i int) {
	a := entries(4 / i).reverse()
	_ = a.len
}'
	for bits in [32, 64] {
		program := generate_partial('copy_results.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.function_name == 'guarded'
			&& it.description.starts_with('assertion')) == 3
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['divisor division divisor is nonzero', 'empty array is not empty',
			'nested array is not empty'], failures.str()
	}
}

fn test_struct_array_field_copies_use_the_current_length_and_declared_element() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
type Draft = Item
struct Box {
	drafts []Draft
mut:
	items []Item
}
struct Shelf {
	box Box
}
fn (a []Draft) clone() []Item { return []Item{} }
fn (a []Draft) reverse() []Item { return []Item{} }
fn guarded(s &Shelf) {
	a := s.box.items.clone().reverse()
	assert a.len >= 0
	if a.len > 0 { _ = a.first() }
	b := s.box.drafts.reverse().clone()
	if b.len > 0 { _ = b[0] }
	c := s.box.items[..0].clone()
	assert c.len == 0
}
fn empty(b Box) {
	a := b.items.clone()
	_ = a.first()
}
fn changed(mut b Box) {
	if b.items.len == 0 { return }
	b.items = []Item{}
	a := b.items.reverse()
	_ = a.last()
}
fn custom(b Box) {
	if b.drafts.len == 0 { return }
	a := b.drafts.clone()
	_ = a.first()
}'
	for bits in [32, 64] {
		program := generate_partial('field_copies.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.any(it.function_name == 'guarded'
			&& it.description.starts_with('array is not empty'))
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['changed array is not empty', 'custom array is not empty',
			'empty array is not empty'], failures.str()
	}
}

fn test_local_struct_literal_array_field_lengths() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
struct Box {
mut:
	items []Item
}
struct Rows {
	ids []int
	values []int
}
fn checked(items []Item, i int, flag bool) {
	if i < 0 || i > items.len { return }
	if flag {
		b := Box{items: [Item{1}]}
		assert b.items.len == 1
	} else {
		b := Box{items: []Item{}}
		assert b.items.len == 0
	}
	rows := Rows{[1, 2], [3]}
	assert rows.ids.len == 2
	assert rows.values.len == 1
	part := Box{items: items[i..]}
	back := part.items.reverse()
	assert back.len == items.len - i
}
fn shared_write() {
	items := [Item{1}]
	mut b := Box{items: items}
	b.items[0] = Item{7}
	assert items[0].x == 1
}
fn replaced() {
	mut b := Box{items: [Item{1}]}
	b.items = []Item{}
	a := b.items.clone()
	_ = a.first()
}
fn bounds(items []Item) {
	b := Box{items: items[..2]}
	_ = b.items.len
}'
	for bits in [32, 64] {
		program := generate_partial('field_lengths.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.function_name == 'checked'
			&& it.description.starts_with('assertion')) == 5
		assert program.obligations.any(it.function_name == 'shared_write'
			&& it.description.starts_with('element index is in bounds'))
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['bounds slice bounds are in range', 'replaced array is not empty',
			'shared_write assertion'], failures.str()
	}
}

fn test_default_array_lengths_in_local_struct_literals() ! {
	config := sequence_solver() or { return }
	source := 'const row_size = 2
struct Item {
	x int
}
struct Box {
mut:
	plain []Item
	items []Item = [Item{1}, Item{2}]
	slots []int = []int{len: row_size + 2, init: 5}
	spare []u8 = []u8{cap: 8}
}
fn defaults() {
	b := Box{}
	assert b.plain.len == 0
	assert b.items.len == 2
	assert b.slots.len == 4
	assert b.spare.len == 0
	part := b.items[1..].clone()
	assert part.len == 1
	_ = part.last()
}
fn explicit(items []Item) {
	b := Box{items: items}
	assert b.items.len == items.len
	c := Box{items: []Item{}}
	assert c.items.len == 0
}
fn empty() {
	b := Box{}
	_ = b.plain[0]
}
fn stale() {
	mut b := Box{}
	b.items = []Item{}
	_ = b.items[0]
}
fn next() int { return 2 }
struct Computed {
	items []int = [next()]
	slots []int = []int{len: next()}
}
fn effects(mut values []int) {
	if values.len == 0 { return }
	old := values[0]
	b := Computed{}
	assert b.items.len == 1
	if values.len > 0 { assert values[0] == old }
}
fn unknown() {
	b := Computed{}
	assert b.slots.len == 0
}'
	for bits in [32, 64] {
		program := generate_partial('array_defaults.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.function_name == 'defaults'
			&& it.description.starts_with('assertion')) == 5
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['effects assertion', 'empty element index is in bounds',
			'stale element index is in bounds', 'unknown assertion'], failures.str()
	}
}

fn test_spread_defaults_and_array_field_endpoints() ! {
	config := sequence_solver() or { return }
	source := 'const sizes = [2, 3]!
const width = 2
struct Pack {
mut:
	items []int = [0, ...[1, ...sizes], ...[4, 5]!]
	slots []int = [...[]int{len: width + 1, init: 4}, 5]
	spare []int = [...[]int{cap: 8}, ...[]int{}]
	rows [][]int = [[1, 2], ...[[3, 4], [5]]]
}
fn checked() {
	p := Pack{}
	assert p.items.len == 6
	assert p.slots.len == 4
	assert p.spare.len == 0
	assert p.rows.len == 3
	x := p.items.first()
	_ = p.slots.last()
	assert x == p.items[0]
}
fn changed() {
	mut p := Pack{}
	_ = p.items.first()
	p.items = []int{}
	_ = p.items.last()
}
fn empty() {
	p := Pack{}
	_ = p.spare.last()
}
fn override() {
	p := Pack{items: []int{}}
	_ = p.items.first()
}
fn guarded(p Pack) {
	if p.items.len > 0 { _ = p.items.first() }
}
fn unchecked(p Pack) {
	_ = p.items.last()
}
fn make_ids() []int { return [1, 2] }
struct Unknown {
	items []int = [0, ...[1, ...make_ids()]]
}
fn unknown() {
	p := Unknown{}
	assert p.items.len == 3
}'
	for bits in [32, 64] {
		program := generate_partial('spread_defaults.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.function_name == 'checked'
			&& it.description.starts_with('assertion')) == 5
		assert program.obligations.count(it.description.starts_with('array is not empty')) == 8
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['changed array is not empty', 'empty array is not empty',
			'override array is not empty', 'unchecked array is not empty', 'unknown assertion'], failures.str()
	}
}

fn test_array_field_endpoints_with_other_receivers() ! {
	config := sequence_solver() or { return }
	source := 'struct Entry {
	id int
}
struct Draft {
	id int
}
fn (a []Draft) first() Draft { return Draft{42} }
fn (a []Draft) last() Draft { return Draft{17} }
type Numbers = []int
fn (a Numbers) last() int { return 17 }
struct Batch {
mut:
	ids []int
	rows []Entry
	drafts []Draft
	other Numbers
}
fn checked(b Batch) {
	if b.ids.len == 0 { return }
	x := b.ids.first()
	y := b.ids.last()
	assert x == b.ids[0]
	assert y == b.ids[b.ids.len - 1]
}
fn guarded(b Batch) {
	if b.rows.len > 0 { _ = b.rows.first() }
}
fn custom(b Batch) {
	_ = b.drafts.first()
	_ = b.drafts.last()
	_ = b.other.last()
}
fn empty() {
	b := Batch{}
	_ = b.rows.last()
}
fn unchecked(b Batch) { _ = b.ids.first() }
fn changed() {
	mut b := Batch{ids: [1, 2]}
	_ = b.ids.last()
	b.ids = []int{}
	_ = b.ids.last()
}'
	for bits in [32, 64] {
		program := generate_partial('field_endpoints.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert !program.obligations.any(it.function_name == 'custom')
		assert program.obligations.count(it.description.starts_with('array is not empty')) == 7
		assert program.obligations.count(it.description.starts_with('assertion')) == 2
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				assert goal.description.starts_with('array is not empty'), goal.description
				failures << goal.function_name
			}
		}
		failures.sort()
		assert failures == ['changed', 'empty', 'unchecked'], failures.str()
	}
}

fn test_nested_array_field_lengths_across_calls() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	left Page
	right Page
	ids []int
}
fn inspect(b Book) { _ = b.left.ids.len }
fn paths() {
	b := Book{left: Page{ids: [1, 2]}, right: Page{ids: [3]}, ids: [4, 5, 6]}
	inspect(b)
	assert b.left.ids.len == 2
	assert b.right.ids.len == 1
	assert b.ids.len == 3
	_ = b.left.ids[1]
	_ = b.right.ids.last()
}
fn suffix(ids []int, i int) {
	if i < 0 || i > ids.len { return }
	b := Book{left: Page{ids: ids[i..]}, right: Page{ids: ids}}
	inspect(b)
	assert b.left.ids.len == ids.len - i
	assert b.right.ids.len == ids.len
	if i < ids.len { _ = b.left.ids.first() }
}
fn empty() {
	b := Book{left: Page{ids: [1]}, right: Page{}}
	_ = b.right.ids.first()
}
fn replace(mut page Page) { page.ids = []int{} }
fn changed() {
	mut b := Book{left: Page{ids: [1]}}
	replace(mut b.left)
	_ = b.left.ids[0]
}
fn address() {
	b := Book{left: Page{ids: [1, 2]}}
	mut p := unsafe { &b }
	p.left.ids = []int{}
	_ = b.left.ids.last()
}
fn clear(mut ids []int) int {
	ids.clear()
	return 1
}
fn order() {
	mut ids := [1, 2]
	b := Book{left: Page{ids: ids}, ids: [clear(mut ids)]}
	assert b.left.ids.len == 2
}
fn clear_ref(input &[]int) int {
	unsafe {
		mut ids := input
		ids.clear()
	}
	return 1
}
fn order_ref() {
	ids := [1, 2]
	b := Book{left: Page{ids: ids}, ids: [clear_ref(&ids)]}
	assert b.left.ids.len == 2
}
fn touch(mut a []int) { if a.len > 0 { a[0] = 7 } }
fn shared() {
	mut ids := [1, 2]
	b := Book{left: Page{ids: ids}}
	old := b.left.ids[0]
	touch(mut ids)
	assert b.left.ids.len == 2
	assert b.left.ids[0] == old
}'
	for bits in [32, 64] {
		program := generate_partial('nested_lengths.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 9
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['address array is not empty: b.left.ids.last()',
			'changed element index is in bounds: b.left.ids[0]',
			'empty array is not empty: b.right.ids.first()',
			'order assertion: assert b.left.ids.len == 2',
			'order_ref assertion: assert b.left.ids.len == 2',
			'shared assertion: assert b.left.ids[0] == old'], failures.str()
	}
}

fn test_omitted_nested_array_defaults() ! {
	config := sequence_solver() or { return }
	source := 'const width = 2
struct Page {
mut:
	ids []int = [1, 2]
	slots []int = []int{len: width + 2}
	spare []int = []int{cap: 6}
	empty []u8
}
struct Book {
mut:
	left Page
	right Page
}
struct Shelf {
	book Book
}
fn inspect(b Book) { _ = b.left.ids.len }
fn defaults() {
	b := Book{}
	inspect(b)
	assert b.left.ids.len == 2
	assert b.right.slots.len == 4
	assert b.left.spare.len == 0
	assert b.right.empty.len == 0
	_ = b.left.ids.last()
	_ = b.right.slots[3]
	s := Shelf{}
	assert s.book.left.ids.len == 2
	_ = s.book.right.ids.first()
}
fn mixed() {
	b := Book{left: Page{ids: []int{}, slots: []int{cap: 8}}}
	assert b.left.ids.len == 0
	assert b.left.slots.len == 0
	assert b.right.ids.len == 2
	_ = b.left.ids.first()
}
fn explicit(page Page) {
	b := Book{left: page}
	assert b.left.ids.len == 2
}
fn empty() {
	b := Book{}
	_ = b.left.spare.last()
}
fn replace(mut p Page) { p.ids = []int{} }
fn stale() {
	mut b := Book{}
	replace(mut b.right)
	_ = b.right.ids.first()
}
fn next() int { return 2 }
struct Computed {
	ids []int = [next()]
	slots []int = []int{len: next()}
}
struct Outer {
	page Computed
}
fn effects(mut values []int) {
	if values.len == 0 { return }
	old := values[0]
	b := Outer{}
	assert b.page.ids.len == 1
	if values.len > 0 { assert values[0] == old }
}
fn unknown() {
	b := Outer{}
	assert b.page.slots.len == 0
}'
	for bits in [32, 64] {
		program := generate_partial('omitted_nested.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 12
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['effects assertion: assert values[0] == old',
			'empty array is not empty: b.left.spare.last()',
			'explicit assertion: assert b.left.ids.len == 2',
			'mixed array is not empty: b.left.ids.first()',
			'stale array is not empty: b.right.ids.first()',
			'unknown assertion: assert b.page.slots.len == 0'], failures.str()
	}
}

fn test_plain_struct_array_defaults_preserve_sibling_lengths() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	id int
}
struct Page {
	items []Item = [Item{1}, Item{id: 2}]
	ids []int
}
struct Book {
	page Page
	ids []int
}
fn local() {
	mut ids := [1,2]
	p := Page{ids: ids}
	assert p.ids.len == 2
	part := p.ids[1..].clone()
	assert part.len == 1
	ids << 3
	assert p.ids.len == 2
	_ = p.ids.last()
}
fn nested(ids []int, i int) {
	if i < 0 || i >= ids.len { return }
	b := Book{ids: ids[i..]}
	assert b.page.items.len == 2
	assert b.ids.len == ids.len - i
	_ = b.ids.first()
}
fn empty() {
	mut ids := [1]
	ids.clear()
	p := Page{ids: ids}
	_ = p.ids.last()
}
fn touch(mut ids []int) { if ids.len > 0 { ids[0] = 7 } }
fn shared() {
	mut ids := [1,2]
	p := Page{ids: ids}
	old := p.ids[0]
	touch(mut ids)
	assert p.ids.len == 2
	assert p.ids[0] == old
}
fn next() int { return 3 }
struct Direct {
	items []Item = [Item{1}, Item{next()}]
}
struct Generated {
	ids []int = [next()]
}
struct Indirect {
	items []Generated = [Generated{}]
}
fn direct(mut ids []int) {
	if ids.len == 0 { return }
	old := ids[0]
	p := Direct{}
	assert p.items.len == 2
	if ids.len > 0 { assert ids[0] == old }
}
fn indirect(mut ids []int) {
	if ids.len == 0 { return }
	old := ids[0]
	p := Indirect{}
	assert p.items.len == 1
	if ids.len > 0 { assert ids[0] == old }
}'
	for bits in [32, 64] {
		program := generate_partial('sibling_lengths.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 11
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['direct assertion: assert ids[0] == old',
			'empty array is not empty: p.ids.last()', 'indirect assertion: assert ids[0] == old',
			'shared assertion: assert p.ids[0] == old'], failures.str()
	}
}

fn test_mutable_array_field_lengths_after_unrelated_calls() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	page Page
}
fn touch(mut ids []int) { if ids.len > 0 { ids[0] = 7 } }
fn echo_int(n int) int { return n }
fn work() {}
fn shared() {
	mut ids := [1,2]
	mut p := Page{ids: ids}
	old := p.ids[0]
	touch(mut ids)
	assert p.ids.len == 2
	assert p.ids[0] == old
	p.ids = []int{}
}
fn nested(ids []int, i int) {
	if i < 0 || i >= ids.len { return }
	mut b := Book{page: Page{ids: ids[i..]}}
	work()
	n := echo_int(i)
	_ = echo_int(0)
	assert b.page.ids.len == ids.len - i
	_ = b.page.ids[0]
	b.page.ids = [n]
}
fn clear(mut p Page) { p.ids = []int{} }
fn passed() {
	mut p := Page{ids: [1,2]}
	clear(mut p)
	work()
	_ = p.ids.first()
}
fn replaced() {
	mut p := Page{ids: [1,2]}
	p.ids = []int{}
	work()
	_ = p.ids[0]
}
fn empty() {
	mut p := Page{}
	work()
	_ = p.ids.last()
	p.ids = [1]
}
fn by_address(p &Page) {
	unsafe {
		mut ptr := p
		ptr.ids = []int{}
	}
}
fn exposed() {
	mut p := Page{ids: [1,2]}
	ptr := &p
	by_address(ptr)
	work()
	_ = p.ids.last()
	p.ids = [1]
}'
	for bits in [32, 64] {
		program := generate_partial('mutable_field_lengths.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 3
		assert program.obligations.any(it.function_name == 'nested'
			&& it.description == 'element index is in bounds: b.page.ids[0]')
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['empty array is not empty: p.ids.last()',
			'exposed array is not empty: p.ids.last()', 'passed array is not empty: p.ids.first()',
			'replaced element index is in bounds: p.ids[0]', 'shared assertion: assert p.ids[0] == old'], failures.str()
	}
}

fn test_mutable_array_field_lengths_after_value_arguments() ! {
	config := sequence_solver() or { return }
	// The unsafe write through &Page tests that a later value argument
	// cannot restore the length lost when the caller's field was replaced.
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	page Page
}
fn inspect(p Page) { _ = p.ids.len }
fn count(i int, b Book) int { _ = i; return b.page.ids.len }
fn compare(a Book, b Book) bool { return a.page.ids.len == b.page.ids.len }
fn nested(ids []int, i int) {
	if i < 0 || i >= ids.len { return }
	mut b := Book{page: Page{ids: ids[i..]}}
	n := count(i, b)
	_ = compare(b, b)
	assert b.page.ids.len == ids.len - i
	_ = b.page.ids[0]
	b.page.ids = [n]
}
fn rewrite(p Page, mut ids []int) {
	_ = p.ids.len
	if ids.len > 0 { ids[0] = 8 }
}
fn shared() {
	mut ids := [1,2]
	mut p := Page{ids: ids}
	old := p.ids[0]
	rewrite(p, mut ids)
	assert p.ids.len == 2
	assert p.ids[0] == old
	p.ids = []int{}
}
fn clear_other(source Page, mut dest Page) {
	_ = source.ids.len
	dest.ids = []int{}
}
fn mixed() {
	mut a := Page{ids: [1,2]}
	mut b := Page{ids: [3]}
	clear_other(a, mut b)
	assert a.ids.len == 2
	inspect(b)
	_ = b.ids.first()
	a.ids = []int{}
}
fn repeated() {
	mut p := Page{ids: [1]}
	clear_other(p, mut p)
	_ = p.ids.first()
}
fn replaced() {
	mut p := Page{ids: [1]}
	p.ids = []int{}
	inspect(p)
	_ = p.ids[0]
}
fn by_address(p &Page) {
	unsafe {
		mut ptr := p
		ptr.ids = []int{}
	}
}
fn exposed() {
	mut p := Page{ids: [1,2]}
	by_address(&p)
	inspect(p)
	_ = p.ids.last()
	p.ids = [1]
}'
	for bits in [32, 64] {
		program := generate_partial('value_arguments.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 4
		assert program.obligations.any(it.function_name == 'nested'
			&& it.description == 'element index is in bounds: b.page.ids[0]')
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['exposed array is not empty: p.ids.last()',
			'mixed array is not empty: b.ids.first()', 'repeated array is not empty: p.ids.first()',
			'replaced element index is in bounds: p.ids[0]', 'shared assertion: assert p.ids[0] == old'], failures.str()
	}
}

fn test_mutable_array_field_lengths_after_length_arguments() ! {
	config := sequence_solver() or { return }
	// Include the built-in signature as the CLI does. An unresolved call
	// could receive an argument by address.
	printing := SourceFile{
		file:            'builtin/printing.v'
		module_name:     'builtin'
		signatures_only: true
		source:          'module builtin
pub fn println(s string) {}'
	}
	source := SourceFile{
		file:        'length_arguments.v'
		module_name: 'main'
		source:      'module main
struct Page {
mut:
	ids []int
}
struct Book {
mut:
	page Page
}
fn count(n int) int { return n }
fn checked(ids []int, i int) {
	if i < 0 || i >= ids.len { return }
	mut b := Book{page: Page{ids: ids[i..]}}
	n := count(b.page.ids.len)
	_ = b.page.ids[0]
	println(b.page.ids.len)
	assert b.page.ids.len == ids.len - i
	_ = b.page.ids.last()
	b.page.ids = [n]
}
fn printed() {
	mut p := Page{ids: [1,2]}
	println(p.ids.len)
	_ = p.ids[1]
	p.ids = []int{}
}
fn touch(n int, mut ids []int) {
	_ = n
	if ids.len > 0 { ids[0] = 8 }
}
fn changed() {
	mut ids := [1,2]
	mut p := Page{ids: ids}
	old := p.ids[0]
	touch(p.ids.len, mut ids)
	assert p.ids.len == 2
	assert p.ids[0] == old
	p.ids = []int{}
}
fn reset(n int, mut p Page) {
	_ = n
	p.ids = []int{}
}
fn passed() {
	mut p := Page{ids: [1]}
	reset(p.ids.len, mut p)
	_ = p.ids.first()
}
fn empty() {
	mut p := Page{}
	println(p.ids.len)
	_ = p.ids.first()
	p.ids = [1]
}
fn replaced() {
	mut p := Page{ids: [1]}
	p.ids = []int{}
	println(p.ids.len)
	_ = p.ids.last()
}'
	}
	for bits in [32, 64] {
		program := generate_sources([printing, source], bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 3
		assert program.obligations.any(it.function_name == 'printed'
			&& it.description == 'element index is in bounds: p.ids[1]')
		assert program.obligations.any(it.function_name == 'checked'
			&& it.description == 'array is not empty: b.page.ids.last()')
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['changed assertion: assert p.ids[0] == old',
			'empty array is not empty: p.ids.first()', 'passed array is not empty: p.ids.first()',
			'replaced array is not empty: p.ids.last()'], failures.str()
	}
}

fn test_mutable_array_field_lengths_after_element_arguments() ! {
	config := sequence_solver() or { return }
	printing := SourceFile{
		file:            'builtin/printing.v'
		module_name:     'builtin'
		signatures_only: true
		source:          'module builtin
pub fn println(s string) {}'
	}
	source := SourceFile{
		file:        'element_arguments.v'
		module_name: 'main'
		source:      'module main
struct Page {
mut:
	ids []int
}
fn printed() {
	mut p := Page{ids: [1,2]}
	println(p.ids[0])
	println(p.ids[1])
	assert p.ids.len == 2
	p.ids = []int{}
}
struct Book {
mut:
	page Page
}
fn use_id(n int) int { return n }
fn checked(ids []int, i int) {
	if i < 0 || i >= ids.len { return }
	mut b := Book{page: Page{ids: ids}}
	n := use_id(b.page.ids[i])
	_ = b.page.ids[0]
	assert b.page.ids.len == ids.len
	b.page.ids = [n]
}
fn touch(n int, mut ids []int) {
	_ = n
	if ids.len > 0 { ids[0] = 8 }
}
fn changed() {
	mut ids := [1,2]
	mut p := Page{ids: ids}
	old := p.ids[0]
	touch(p.ids[1], mut ids)
	assert p.ids.len == 2
	assert p.ids[0] == old
	p.ids = []int{}
}
fn reset(n int, mut p Page) {
	_ = n
	p.ids = []int{}
}
fn passed() {
	mut p := Page{ids: [1]}
	reset(p.ids[0], mut p)
	_ = p.ids.first()
}
fn empty() {
	mut p := Page{}
	println(p.ids[0])
	p.ids = [1]
}
fn replace(mut p Page) int {
	p.ids = []int{}
	return 0
}
fn computed() {
	mut p := Page{ids: [1]}
	println(p.ids[replace(mut p)])
	_ = p.ids.last()
}'
	}
	for bits in [32, 64] {
		program := generate_sources([printing, source], bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 4
		assert program.obligations.any(it.function_name == 'printed'
			&& it.description == 'element index is in bounds: p.ids[1]')
		assert program.obligations.any(it.function_name == 'checked'
			&& it.description == 'element index is in bounds: b.page.ids[i]')
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['changed assertion: assert p.ids[0] == old',
			'computed array is not empty: p.ids.last()',
			'computed element index is in bounds: p.ids[replace(mut p)]',
			'computed value does not depend on the evaluation order: p.ids',
			'empty element index is in bounds: p.ids[0]', 'passed array is not empty: p.ids.first()'], failures.str()
	}
}

fn test_mutable_array_field_lengths_after_index_arithmetic() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
fn use_id(n int) int { return n }
fn last_id() {
	mut p := Page{ids: [1,2]}
	_ = use_id(p.ids[p.ids.len - 1])
	_ = p.ids[0]
	assert p.ids.len == 2
	p.ids = []int{}
}
struct Book {
mut:
	page Page
}
fn checked(ids []int, i int) {
	if i < 0 || i >= ids.len { return }
	mut b := Book{page: Page{ids: ids}}
	n := use_id(b.page.ids[(b.page.ids.len - 1) - i])
	_ = b.page.ids[i]
	assert b.page.ids.len == ids.len
	b.page.ids = [n]
}
fn empty() {
	mut p := Page{}
	_ = use_id(p.ids[p.ids.len - 1])
	p.ids = [1]
}
fn reset(n int, mut p Page) {
	_ = n
	p.ids = []int{}
}
fn passed() {
	mut p := Page{ids: [1,2]}
	reset(p.ids[p.ids.len - 1], mut p)
	_ = p.ids.last()
}
fn divisor(i int) {
	mut p := Page{ids: [1]}
	_ = use_id(p.ids[0 / i])
	_ = p.ids[0]
	p.ids = []int{}
}
fn clear(mut p Page) []int {
	p.ids = []int{}
	return []int{}
}
fn hidden() {
	mut p := Page{ids: [1]}
	_ = use_id(p.ids[0 * clear(mut p).len])
	_ = p.ids.first()
}'
	for bits in [32, 64] {
		program := generate_partial('index_arithmetic.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 2
		assert program.obligations.any(it.function_name == 'last_id'
			&& it.description == 'element index is in bounds: p.ids[p.ids.len - 1]')
		assert program.obligations.any(it.function_name == 'checked'
			&& it.description == 'element index is in bounds: b.page.ids[i]')
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['divisor division divisor is nonzero', 'empty element index is in bounds',
			'hidden array is not empty', 'hidden value does not depend on the evaluation order',
			'passed array is not empty'], failures.str()
	}
}

fn test_mutable_array_field_lengths_after_endpoint_arguments() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
fn take(n int) int { return n }
fn pair(x int, y int) { _ = x; _ = y }
fn consecutive() {
	mut p := Page{ids: [1,2]}
	_ = take(p.ids.first())
	_ = take(p.ids.last())
	assert p.ids.len == 2
	_ = p.ids[1]
	p.ids = []int{}
}
struct Book {
mut:
	page Page
}
fn checked(ids []int, i int) {
	if i < 0 || i >= ids.len { return }
	mut b := Book{page: Page{ids: ids[i..]}}
	pair(b.page.ids.first(), b.page.ids.last())
	assert b.page.ids.len == ids.len - i
	_ = b.page.ids[0]
	b.page.ids = []int{}
}
fn empty() {
	mut p := Page{}
	_ = take(p.ids.last())
	p.ids = [1]
}
fn reset(n int, mut p Page) {
	_ = n
	p.ids = []int{}
}
fn passed() {
	mut p := Page{ids: [1,2]}
	reset(p.ids.first(), mut p)
	_ = p.ids.last()
}
fn replaced() {
	mut p := Page{ids: [1]}
	_ = take(p.ids.last())
	p.ids = []int{}
	_ = take(p.ids.first())
}
fn (mut p Page) first() int {
	p.ids = []int{}
	return 9
}
fn custom() {
	mut p := Page{ids: [1]}
	_ = take(p.first())
	_ = p.ids[0]
}'
	for bits in [32, 64] {
		program := generate_partial('endpoint_arguments.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 2
		assert program.obligations.any(it.function_name == 'checked'
			&& it.description == 'array is not empty: b.page.ids.first()')
		assert program.obligations.any(it.function_name == 'checked'
			&& it.description == 'array is not empty: b.page.ids.last()')
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['custom element index is in bounds: p.ids[0]',
			'empty array is not empty: p.ids.last()', 'passed array is not empty: p.ids.last()',
			'replaced array is not empty: p.ids.first()'], failures.str()
	}
}

fn test_array_field_endpoints_on_temporary_records() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
	ids []int
}
struct Book {
	page Page
}
fn page(n int) Page { return Page{ids: [n, 2]} }
fn book() Book { return Book{page: Page{ids: [7]}} }
fn checked() {
	_ = page(3).ids.first()
	_ = page(4).ids.last()
	_ = book().page.ids.first()
	_ = Page{ids: [1]}.ids.last()
}
fn empty() Page { return Page{} }
fn blank() Book { return Book{page: Page{ids: []int{}}} }
fn missing() { _ = empty().ids.first() }
fn nested() { _ = blank().page.ids.last() }
fn literal() { _ = Page{}.ids.last() }
fn wrap(ids []int) Page { return Page{ids: ids} }
fn unknown(ids []int) { _ = wrap(ids).ids.first() }
fn divisor(i int) { _ = page(1 / i).ids.last() }'
	for bits in [32, 64] {
		program := generate_partial('temporary_records.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 9
		// Looking up the returned literal must not evaluate its argument again.
		assert program.obligations.count(it.description.starts_with('division divisor is nonzero:')) == 1
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['divisor division divisor is nonzero', 'literal array is not empty',
			'missing array is not empty', 'nested array is not empty', 'unknown array is not empty'], failures.str()
	}
}

fn test_array_field_endpoints_on_temporary_spreads() ! {
	config := sequence_solver() or { return }
	source := 'const values = [1, 2]!
const width = 4
struct Page {
	ids []int
}
fn page(n int) Page { return Page{ids: [...[n, ...[2, 3]], ...[4, 5]!]} }
fn checked() {
	_ = page(1).ids.first()
	_ = Page{ids: [...[2, 3]!]}.ids.last()
	_ = Page{ids: [...[]int{cap: 2}, ...[]int{len: 2 * (1 + 1)}]}.ids.first()
	_ = Page{ids: [...[]int{}, 7]}.ids.last()
}
fn empty() { _ = Page{ids: [...[]int{cap: 2}, ...[]int{}]}.ids.first() }
fn zero() { _ = Page{ids: [...[]int{len: 2 - 2}]}.ids.last() }
fn wrap(values []int) Page { return Page{ids: [...values]} }
fn unknown(values []int) { _ = wrap(values).ids.last() }
fn shadow(width int) {
	if width == 0 { _ = Page{ids: [...[]int{len: width * 2}]}.ids.first() }
}
fn divisor(i int) { _ = Page{ids: [...[1 / i]]}.ids.last() }'
	for bits in [32, 64] {
		program := generate_partial('temporary_spreads.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 9
		assert program.obligations.count(it.description.starts_with('division divisor is nonzero:')) == 1
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		mut expected := ['divisor division divisor is nonzero', 'empty array is not empty',
			'shadow array is not empty', 'unknown array is not empty', 'zero array is not empty']
		if bits == 32 {
			// Literal-only arithmetic still opens a goal on 32-bit targets.
			// Its unknown result also affects multiplication and allocation.
			expected << ['checked the literal result fits its type',
				'checked multiplication does not overflow',
				'checked array length or capacity is not negative and below 2^31',
				'zero the literal result fits its type',
				'zero array length or capacity is not negative and below 2^31']
		}
		failures.sort()
		expected.sort()
		assert failures == expected, failures.str()
	}
}

fn test_array_field_spreads_preserve_minimum_length() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
fn page(ids []int) Page { return Page{ids: [...ids, 7]} }
fn load_ids() []int { return []int{} }
struct Book {
	ids []int = [1, ...load_ids()]
}
fn checked(ids []int) {
	_ = page(ids).ids.first()
	_ = Page{ids: [...[1, ...ids]]}.ids.last()
	p := Page{ids: [...ids, ...[2, 3]!, ...[]int{len: 1}]}
	assert p.ids.len >= 3
	_ = p.ids[2]
	_ = Book{}.ids.last()
}
fn exact(ids []int) {
	p := Page{ids: [1, ...ids]}
	assert p.ids.len == 1
}
fn short(ids []int) {
	p := Page{ids: [1, ...ids]}
	_ = p.ids[1]
}
fn empty(ids []int) { _ = Page{ids: [...ids, ...[]int{cap: 4}]}.ids.first() }
fn replaced(ids []int) {
	mut p := Page{ids: [1, ...ids]}
	_ = p.ids.first()
	p.ids = []int{}
	_ = p.ids.last()
}
fn divisor(ids []int, i int) { _ = Page{ids: [...ids, 1 / i]}.ids.last() }'
	for bits in [32, 64] {
		program := generate_partial('minimum_length.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 7
		assert program.obligations.count(it.description.starts_with('division divisor is nonzero:')) == 1
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				if goal.function_name == 'short' {
					assert result.counterexample.any(it.name == '[1, ...ids].len' && it.value == '1')
				}
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['divisor division divisor is nonzero', 'empty array is not empty',
			'exact assertion', 'replaced array is not empty', 'short element index is in bounds'], failures.str()
	}
}

fn test_array_field_spreads_copy_local_lengths() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
fn checked(ids []int, more []int) {
	p := Page{ids: [...ids]}
	if ids.len > 0 { _ = p.ids.first() }
	assert p.ids.len == ids.len
	if ids.len < 100 && more.len < 100 {
		q := Page{ids: [7, ...ids, ...[8, ...more], ...ids]}
		assert q.ids.len == 2 + ids.len * 2 + more.len
		_ = q.ids[ids.len + more.len]
	}
}
fn minimum(ids []int) {
	p := Page{ids: [1, ...ids, ...ids, ...ids, 2]}
	assert p.ids.len >= 2
}
fn saved() {
	mut ids := [1, 2]
	p := Page{ids: [...ids, 3]}
	ids << 4
	assert p.ids.len == 3
}
fn empty(ids []int) {
	p := Page{ids: [...ids]}
	_ = p.ids.first()
}
fn wrong(ids []int) {
	p := Page{ids: [7, ...ids]}
	assert p.ids.len == ids.len
}
fn replaced(ids []int) {
	mut p := Page{ids: [...ids]}
	p.ids = []int{}
	if ids.len > 0 { _ = p.ids.last() }
}
fn branch(ids []int, flag bool) {
	mut p := Page{ids: [1, ...ids]}
	if flag { p.ids = []int{} }
	_ = p.ids.last()
}
fn mixed(ids []int, other Page) {
	p := Page{ids: [...ids, ...other.ids]}
	assert p.ids.len == ids.len
}
fn clear(mut ids []int) int {
	ids.clear()
	return 7
}
fn changed() {
	mut ids := [1, 2]
	p := Page{ids: [clear(mut ids), ...ids]}
	assert p.ids.len == 3
}'
	for bits in [32, 64] {
		program := generate_partial('spread_lengths.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 4
		assert program.obligations.count(it.description.starts_with('assertion:')) == 7
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				if goal.function_name == 'mixed' {
					assert result.counterexample.any(it.name == '[...ids, ...other.ids].len' && it.value.i64() >= 0)
				}
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['branch array is not empty', 'changed assertion', 'empty array is not empty',
			'mixed assertion', 'replaced array is not empty', 'wrong assertion'], failures.str()
	}
}

fn test_array_field_lengths_in_record_copies() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	left Page
	right Page
}
fn checked(xs []int) {
	p := Page{ids: xs}
	b := Book{left: p, right: Page{ids: [7]}}
	if xs.len > 0 { _ = b.left.ids.last() }
	assert b.left.ids.len == xs.len
	assert b.right.ids.len == 1
}
fn selected() {
	b := Book{left: Page{ids: [1, 2]}, right: Page{}}
	dst := Book{left: b.right, right: (b.left)}
	assert dst.left.ids.len == 0
	assert dst.right.ids.len == 2
	_ = dst.right.ids[1]
}
fn saved() {
	mut p := Page{ids: [1, 2]}
	b := Book{left: p}
	p.ids = []int{}
	assert b.left.ids.len == 2
}
fn local() {
	b := Book{left: Page{ids: [7, 9]}, right: Page{}}
	dst := b
	p := dst.left
	assert p.ids.len == 2
	_ = dst.left.ids.first()
}
fn empty() {
	b := Book{left: Page{ids: [3]}, right: Page{}}
	dst := Book{left: b.right}
	_ = dst.left.ids.first()
}
fn replaced() {
	mut p := Page{ids: [1, 2]}
	p.ids = []int{}
	b := Book{left: p}
	_ = b.left.ids.last()
}
fn changed() {
	p := Page{ids: [1, 2]}
	mut b := Book{left: p}
	b.left.ids = []int{}
	_ = b.left.ids.last()
}
fn stale() {
	p := Page{ids: [1, 2]}
	mut b := Book{left: p}
	if p.ids[0] == 1 {
		b.left.ids[0] = 9
		assert p.ids[0] == 1
	}
}
struct Pair {
	page Page
	more []int
}
fn clear(mut src Page) int {
	src.ids = []int{}
	return 1
}
fn unordered() {
	mut src := Page{ids: [1, 2]}
	dst := Pair{more: []int{len: clear(mut src)}, page: src}
	assert dst.page.ids.len == 2
}
fn after_call() {
	mut p := Page{ids: [7]}
	clear(mut p)
	q := p
	_ = q.ids.first()
}'
	for bits in [32, 64] {
		program := generate_partial('record_copies.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 6
		assert program.obligations.count(it.description.starts_with('assertion:')) == 8
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['after_call array is not empty', 'changed array is not empty',
			'empty array is not empty', 'replaced array is not empty', 'stale assertion',
			'unordered array length or capacity is not negative and below 2^31', 'unordered assertion'], failures.str()
	}
}

fn test_array_field_lengths_after_storing_field_reads() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	page Page
}
fn nested() {
	mut b := Book{page: Page{ids: [1, 2, 3]}}
	b.page.ids[0] = b.page.ids[b.page.ids.len - 1]
	assert b.page.ids.len == 3
	b.page.ids[1] = (b.page.ids.first())
	assert b.page.ids.len == 3
	b.page.ids[2] = b.page.ids.len
	assert b.page.ids.len == 3
	b.page.ids[0] = b.page.ids.last()
	assert b.page.ids.len == 3
}
fn guarded(ids []int, i int) {
	if i < 0 || i >= ids.len { return }
	mut p := Page{ids: ids}
	p.ids[i] = p.ids.first()
	assert p.ids.len == ids.len
	p.ids[0] = p.ids[i]
	assert p.ids.len == ids.len
}
fn shared(mut src Page) {
	mut dst := src
	if src.ids.len == 2 {
		old := src.ids[0]
		dst.ids[0] = src.ids[1]
		assert dst.ids.len == 2
		assert src.ids.len == 2
		assert src.ids[0] == old
	}
}
fn take(src Page, i int) {
	mut dst := Page{ids: [0, 0]}
	if i >= 0 && i < src.ids.len {
		dst.ids[0] = src.ids[i]
		assert dst.ids.len == 2
		dst.ids[1] = src.ids.len
		assert dst.ids.len == 2
	}
}
fn (mut p Page) last() int {
	p.ids = []int{}
	return 9
}
fn custom() {
	mut p := Page{ids: [1]}
	p.ids[0] = p.last()
}
fn empty() {
	src := Page{}
	mut p := Page{ids: [1]}
	p.ids[0] = src.ids.first()
}
fn outside() {
	mut p := Page{ids: [1]}
	p.ids[0] = p.ids[1]
}
fn replaced() {
	mut p := Page{ids: [1,2]}
	p.ids[0] = p.ids[1]
	p.ids = []int{}
	_ = p.ids.first()
}
fn clear(mut p Page) int {
	p.ids = []int{}
	return 0
}
fn hidden() {
	mut p := Page{ids: [1]}
	src := Page{ids: [2]}
	p.ids[0] = src.ids[clear(mut p)]
}'
	for bits in [32, 64] {
		program := generate_partial('field_read_stores.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 11
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 5
		assert program.obligations.count(it.description.starts_with('element index is in bounds after the call:')) == 2
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == [
			'custom element index is in bounds after the call: p.ids[0] = p.last()',
			'empty array is not empty: src.ids.first()',
			'hidden element index is in bounds after the call: p.ids[0] = src.ids[clear(mut p)]',
			'hidden element index is in bounds: src.ids[clear(mut p)]',
			'outside element index is in bounds: p.ids[1]',
			'replaced array is not empty: p.ids.first()',
			'shared assertion: assert src.ids[0] == old',
		], failures.str()
	}
}

fn test_array_field_index_calls() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	page Page
}
fn change(mut p Page) u8 {
	if p.ids.len > 0 { p.ids[0] = 8 }
	p.ids = []int{}
	return 0
}
fn guarded(ids []int) {
	mut p := Page{ids: [1]}
	mut b := Book{page: Page{ids: ids}}
	if b.page.ids.len > 255 {
		_ = b.page.ids[change(mut p)]
		assert b.page.ids.len == ids.len
		_ = p.ids.first()
	}
}
fn store() {
	mut p := Page{ids: [1]}
	mut q := Page{ids: []int{len: 256}}
	q.ids[change(mut p)] = 9
}
fn shared() {
	mut p := Page{ids: [1]}
	dst := p
	old := dst.ids[0]
	now := dst.ids[change(mut p)]
	assert now == old
}
fn same() {
	mut p := Page{ids: []int{len: 256}}
	_ = p.ids[change(mut p)]
	_ = p.ids.last()
}
fn reset(input &Page) u8 {
	unsafe {
		mut p := input
		p.ids = []int{}
	}
	return 0
}
fn pointer() {
	mut p := Page{ids: []int{len: 256}}
	_ = p.ids[reset(&p)]
	_ = p.ids.first()
}'
	for bits in [32, 64] {
		program := generate_partial('field_index_calls.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('element index is in bounds:')) == 7
		assert program.obligations.count(it.description.starts_with('assertion:')) == 2
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == [
			'guarded array is not empty: p.ids.first()',
			'pointer array is not empty: p.ids.first()',
			'pointer value does not depend on the evaluation order: p.ids',
			'same array is not empty: p.ids.last()',
			'same value does not depend on the evaluation order: p.ids',
			'shared assertion: assert now == old',
			'shared element index is in bounds: dst.ids[change(mut p)]',
		], failures.str()
	}
}

fn test_array_field_lengths_after_index_call_stores() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	page Page
}
fn take(mut other Page) u8 {
	if other.ids.len > 0 { other.ids[0] = 8 }
	other.ids = []int{}
	return 7
}
fn guarded(ids []int, value int) {
	mut p := Page{ids: [1]}
	mut b := Book{page: Page{ids: ids}}
	if b.page.ids.len > 255 {
		b.page.ids[take(mut p)] = value
		assert b.page.ids.len == ids.len
		_ = b.page.ids[255]
	}
}
fn source() {
	mut p := Page{ids: [1]}
	mut dst := Page{ids: [4,5]}
	mut src := Page{ids: []int{len: 256}}
	dst.ids[dst.ids.len - 1] = src.ids[take(mut p)]
	assert dst.ids.len == 2
	assert src.ids.len == 256
	_ = dst.ids.first()
}
fn reuse() {
	mut other := Page{ids: [1]}
	mut page := Page{ids: []int{len: 256}}
	page.ids[take(mut other)] = page.ids.len
	assert page.ids.len == 256
	page.ids[0] = page.ids[take(mut other)]
	assert page.ids.len == 256
}
fn same() {
	mut p := Page{ids: []int{len: 256}}
	p.ids[take(mut p)] = 9
	_ = p.ids.first()
}
fn replaced() {
	mut p := Page{ids: [1]}
	mut dst := Page{ids: []int{len: 256}}
	dst.ids[take(mut p)] = 9
	_ = p.ids.first()
}
fn shared() {
	mut p := Page{ids: []int{len: 256}}
	mut dst := p
	old := dst.ids[0]
	dst.ids[take(mut p)] = 9
	assert dst.ids.len == 256
	assert dst.ids[0] == old
}
fn hidden() {
	mut p := Page{ids: [1]}
	src := Page{ids: []int{len: 256}}
	p.ids[0] = src.ids[take(mut p)]
}
fn mixed() {
	mut p := Page{ids: [1]}
	mut dst := Page{ids: [4]}
	src := Page{ids: []int{len: 256}}
	dst.ids[dst.ids.len - p.ids.len] = src.ids[take(mut p)]
}'
	for bits in [32, 64] {
		program := generate_partial('field_index_stores.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 7
		assert program.obligations.count(it.description.starts_with('element index is in bounds after the call:')) == 4
		assert program.obligations.any(it.function_name == 'mixed'
			&& it.description == 'element index is in bounds after the call: dst.ids[dst.ids.len - p.ids.len] = src.ids[take(mut p)]')
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == [
			'hidden element index is in bounds after the call: p.ids[0] = src.ids[take(mut p)]',
			'replaced array is not empty: p.ids.first()',
			'same array is not empty: p.ids.first()',
			'same value does not depend on the evaluation order: p.ids',
			'shared assertion: assert dst.ids[0] == old',
		], failures.str()
	}
}

fn test_array_field_lengths_in_store_indices() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	left Page
	right Page
}
fn clear(mut src Page) int {
	src.ids = []int{}
	return 7
}
fn nested() {
	mut b := Book{left: Page{ids: [1, 2]}, right: Page{ids: [3]}}
	mut src := Page{ids: [4]}
	b.left.ids[b.right.ids.len] = clear(mut src)
	b.left.ids[b.left.ids.len - 1] = clear(mut src)
	assert b.left.ids.len == 2
}
fn guarded(ids []int, offset int) {
	mut dst := Page{ids: ids}
	mut src := Page{ids: [8]}
	if offset > 0 && offset <= dst.ids.len {
		dst.ids[(dst.ids.len - offset)] = clear(mut src)
	}
}
fn mixed() {
	mut src := Page{ids: [9]}
	mut dst := Page{ids: [2, 3]}
	dst.ids[dst.ids.len - src.ids.len] = clear(mut src)
}
fn independent() {
	mut src := Page{ids: [9]}
	mut dst := Page{ids: [2, 3]}
	third := Page{ids: [1]}
	dst.ids[third.ids.len] = clear(mut src)
}
fn shared() {
	mut src := Page{ids: [9, 8]}
	mut dst := src
	old := src.ids[1]
	dst.ids[dst.ids.len - 1] = clear(mut src)
	assert dst.ids.len == 2
	assert dst.ids[1] == old
}
fn shrink() {
	mut dst := Page{ids: [1,2]}
	dst.ids[dst.ids.len - 1] = clear(mut dst)
}
fn empty() {
	mut dst := Page{}
	mut src := Page{}
	dst.ids[dst.ids.len - 1] = clear(mut src)
}
fn past() {
	mut dst := Page{ids: [2,3]}
	mut src := Page{}
	dst.ids[dst.ids.len] = clear(mut src)
}'
	for bits in [32, 64] {
		program := generate_partial('store_indices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('element index is in bounds after the call:')) == 9
		assert program.obligations.count(it.description.starts_with('element index is in bounds:')) == 11
		assert program.obligations.any(it.function_name == 'mixed'
			&& it.description == 'element index is in bounds after the call: dst.ids[dst.ids.len - src.ids.len] = clear(mut src)')
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == [
			'empty element index is in bounds: dst.ids[dst.ids.len - 1]',
			'past element index is in bounds: dst.ids[dst.ids.len]',
			'shared assertion: assert dst.ids[1] == old',
			'shrink element index is in bounds after the call: dst.ids[dst.ids.len - 1] = clear(mut dst)',
		], failures.str()
	}
}

fn test_array_field_saved_store_index() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	page Page
}
fn clear(mut src Page) int {
	src.ids = []int{}
	return 7
}
fn guarded(ids []int) {
	mut src := Page{ids: ids}
	mut dst := Book{page: Page{ids: [0,1,2]}}
	if src.ids.len > 0 && src.ids.len <= dst.page.ids.len {
		dst.page.ids[dst.page.ids.len - src.ids.len] = clear(mut src)
		assert dst.page.ids.len == 3
		_ = src.ids.first()
	}
}
fn outside() {
	mut src := Page{ids: [1]}
	mut dst := Page{ids: [4]}
	dst.ids[src.ids.len] = clear(mut src)
}
fn shared() {
	mut src := Page{ids: [1]}
	mut dst := src
	old := dst.ids[0]
	dst.ids[src.ids.len - 1] = clear(mut src)
	assert dst.ids.len == 1
	assert dst.ids[0] == old
}'
	for bits in [32, 64] {
		program := generate_partial('saved_store_index.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('element index is in bounds after the call:')) == 3
		assert program.obligations.count(it.description.starts_with('assertion:')) == 3
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == [
			'guarded array is not empty: src.ids.first()',
			'outside element index is in bounds: dst.ids[src.ids.len]',
			'shared assertion: assert dst.ids[0] == old',
		], failures.str()
	}
}

fn test_array_field_store_from_unrelated_call() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	page Page
}
fn clear(mut p Page) int {
	p.ids = []int{}
	return 7
}
fn update() {
	mut src := Page{ ids: [1] }
	mut dst := Page{ ids: [2] }
	dst.ids[0] = clear(mut src)
	assert dst.ids.len == 1
	_ = dst.ids.last()
}
fn nested(i int) {
	mut src := Page{ ids: [1] }
	mut b := Book{ page: Page{ ids: [2, 3] } }
	if i < 0 || i >= b.page.ids.len { return }
	b.page.ids[i] = clear(mut src)
	assert b.page.ids.len == 2
	_ = b.page.ids[i]
}
fn reset(p &Page) int {
	// Exercise a write through the saved address of the destination.
	unsafe {
		mut q := p
		q.ids = []int{}
	}
	return 9
}
fn same() {
	mut p := Page{ids: [1]}
	p.ids[0] = clear(mut p)
}
fn pointer() {
	mut p := Page{ids: [2]}
	ptr := &p
	p.ids[0] = reset(ptr)
}
fn changed() {
	mut p := Page{ids: [2]}
	mut q := Page{ids: [3]}
	p.ids[1 - q.ids.len] = clear(mut q)
}
fn stale() {
	mut p := Page{ids: [1]}
	mut q := Page{ids: [2]}
	clear(mut q)
	q.ids[0] = clear(mut p)
}
fn change(mut p Page) int {
	if p.ids.len > 0 { p.ids[0] = 8 }
	p.ids = []int{}
	return 9
}
fn shared() {
	mut p := Page{ids: [1,2]}
	mut q := p
	old := q.ids[0]
	q.ids[1] = change(mut p)
	assert q.ids.len == 2
	assert q.ids[0] == old
}
fn affected() {
	mut src := Page{ids: [1]}
	mut dst := Page{ids: [2]}
	dst.ids[0] = clear(mut src)
	_ = src.ids.first()
}'
	for bits in [32, 64] {
		program := generate_partial('field_store_call.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('element index is in bounds after the call:')) == 8
		assert program.obligations.count(it.description.starts_with('assertion:')) == 4
		assert program.obligations.any(it.function_name == 'changed'
			&& it.description == 'element index is in bounds after the call: p.ids[1 - q.ids.len] = clear(mut q)')
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['affected array is not empty',
			'pointer element index is in bounds after the call',
			'same element index is in bounds after the call', 'shared assertion',
			'stale element index is in bounds', 'stale element index is in bounds after the call'], failures.str()
	}
}

fn test_array_field_lengths_after_scalar_stores() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	page Page
}
fn local(i int, x int) {
	mut b := Book{page: Page{ids: [1,2]}}
	if i < 0 || i >= b.page.ids.len { return }
	b.page.ids[i] = x
	assert b.page.ids.len == 2
	b.page.ids[b.page.ids.len - 1] = 8
	_ = b.page.ids.last()
}
fn shared(mut src Page) {
	mut dst := src
	if src.ids.len > 0 && src.ids[0] == 1 {
		dst.ids[0] = 9
		assert src.ids.len == dst.ids.len
		assert src.ids[0] == 1
	}
}
fn replaced() {
	mut p := Page{ids: [1,2]}
	p.ids[1] = 2
	p.ids = []int{}
	_ = p.ids.first()
}
fn wrong() {
	mut p := Page{ids: [1]}
	p.ids[0] = 2
	_ = p.ids[1]
}
fn clear(mut p Page) int {
	p.ids = []int{}
	return 0
}
fn guard(flag bool) {
	mut p := Page{ids: [1]}
	if flag && clear(mut p) == 0 {
		_ = p.ids.first()
	}
}
fn rhs() {
	mut p := Page{ids: [1]}
	p.ids[0] = clear(mut p)
	_ = p.ids.first()
}'
	for bits in [32, 64] {
		program := generate_partial('scalar_stores.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('element index is in bounds:')) == 9
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 4
		assert program.obligations.count(it.description.starts_with('assertion:')) == 3
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['guard array is not empty: p.ids.first()',
			'replaced array is not empty: p.ids.first()', 'rhs array is not empty: p.ids.first()',
			'rhs element index is in bounds after the call: p.ids[0] = clear(mut p)',
			'shared assertion: assert src.ids[0] == 1', 'wrong element index is in bounds: p.ids[1]'], failures.str()
	}
}

fn test_array_field_lengths_in_parameter_copies() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
mut:
	left Page
	right Page
}
fn checked(src Page) {
	dst := src
	if src.ids.len > 0 { _ = dst.ids.first() }
	assert dst.ids.len == src.ids.len
}
fn guarded(src Page) {
	if src.ids.len > 0 {
		b := Book{left: src}
		_ = b.left.ids.last()
	}
}
fn swapped(src Book) {
	b := Book{left: src.right, right: (src.left)}
	assert b.left.ids.len == src.right.ids.len
	assert b.right.ids.len == src.left.ids.len
}
fn chain(src Book) {
	dst := src
	page := dst.left
	assert page.ids.len == src.left.ids.len
}
fn distinct(a Page, b Page) {
	p := a
	assert p.ids.len == b.ids.len
}
fn empty(src Page) {
	dst := src
	_ = dst.ids.first()
}
fn replaced(src Page) {
	mut dst := src
	dst.ids = []int{}
	if src.ids.len > 0 { _ = dst.ids.last() }
}
fn reported(src Page) {
	p := src
	if src.ids.len == 2 { assert p.ids.len != 2 }
}
fn clear(mut src Page) {
	src.ids = []int{}
}
fn changed(mut src Page) {
	if src.ids.len == 2 {
		clear(mut src)
		q := src
		_ = q.ids.last()
	}
}
fn saved(mut src Page) {
	if src.ids.len == 2 {
		q := src
		clear(mut src)
		assert q.ids.len == 2
	}
}
fn stale(mut src Page) {
	dst := src
	src.ids = []int{}
	assert dst.ids.len == src.ids.len
}'
	for bits in [32, 64] {
		program := generate_partial('parameter_copies.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 5
		assert program.obligations.count(it.description.starts_with('assertion:')) == 8
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				if goal.function_name == 'reported' {
					assert result.counterexample.any(it.name == 'src.ids.len' && it.value == '2')
				}
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['changed array is not empty', 'distinct assertion',
			'empty array is not empty', 'replaced array is not empty', 'reported assertion',
			'stale assertion'], failures.str()
	}
}

fn test_array_field_lengths_copied_directly_between_structs() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book { page Page }
fn checked(src Book) {
	dst := Page{ids: src.page.ids}
	assert dst.ids.len == src.page.ids.len
	if src.page.ids.len > 0 { _ = dst.ids.first() }
}
fn saved() {
	mut src := Page{ids: [3, 5]}
	dst := Page{ids: (src.ids)}
	src.ids = []int{}
	assert dst.ids.len == 2
	_ = dst.ids.last()
}
fn chain(src Page) {
	mid := Page{src.ids}
	dst := Book{page: Page{ids: mid.ids}}
	assert dst.page.ids.len == src.ids.len
}
fn empty(src Page) {
	dst := Page{ids: src.ids}
	_ = dst.ids.last()
}
fn replaced(src Page) {
	mut dst := Page{ids: src.ids}
	dst.ids = []int{}
	if src.ids.len > 0 { _ = dst.ids.first() }
}
fn distinct(a Page, b Page) {
	dst := Page{ids: a.ids}
	assert dst.ids.len == b.ids.len
}
fn reported(src Page) {
	dst := Page{ids: src.ids}
	if src.ids.len == 1 { assert dst.ids.len != 1 }
}
fn stale() {
	src := Page{ids: [1, 2]}
	mut dst := Page{ids: src.ids}
	if src.ids[0] == 1 {
		dst.ids[0] = 9
		assert src.ids[0] == 1
	}
}
struct Pair {
	ids []int
	more []int
}
fn clear(mut src Page) int {
	src.ids = []int{}
	return 1
}
fn changed() {
	mut src := Page{ids: [1, 2]}
	dst := Pair{more: []int{len: clear(mut src)}, ids: src.ids}
	assert dst.ids.len == 2
}
fn last(src Page) {
	if src.ids.len > 0 {
		dst := Page{ids: src.ids}
		_ = dst.ids.last()
	}
}
fn refilled() {
	mut src := Page{ids: []int{}}
	dst := Page{ids: src.ids}
	src.ids = [7]
	_ = dst.ids.first()
}'
	for bits in [32, 64] {
		program := generate_partial('field_copies.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 6
		assert program.obligations.count(it.description.starts_with('assertion:')) == 7
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				if goal.function_name == 'reported' {
					assert result.counterexample.any(it.name == 'src.ids.len' && it.value == '1')
				}
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == [
			'changed array length or capacity is not negative and below 2^31',
			'changed assertion',
			'distinct assertion',
			'empty array is not empty',
			'refilled array is not empty',
			'replaced array is not empty',
			'reported assertion',
			'stale assertion',
		], failures.str()
	}
}

fn test_array_field_spreads_copy_field_lengths() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Book {
	page Page
}
fn checked(src Book) {
	p := Page{ids: [...src.page.ids]}
	if src.page.ids.len > 0 { _ = p.ids.first() }
}
fn mixed(src Page, xs []int) {
	if src.ids.len < 100 && xs.len < 100 {
		p := Page{ids: [1, ...xs, ...[...src.ids, 2], ...src.ids]}
		assert p.ids.len == 2 + xs.len + 2 * src.ids.len
	}
}
fn saved() {
	mut src := Page{ids: [1, 2]}
	dst := Page{ids: [...src.ids]}
	src.ids = []int{}
	assert dst.ids.len == 2
}
fn replaced(src Page) {
	mut dst := Page{ids: [...src.ids]}
	dst.ids = []int{}
	if src.ids.len > 0 { _ = dst.ids.last() }
}
fn empty(src Page) {
	p := Page{ids: [...src.ids]}
	_ = p.ids.last()
}
fn distinct(a Page, b Page) {
	p := Page{ids: [...a.ids]}
	assert p.ids.len == b.ids.len
}
fn reported(src Page) {
	p := Page{ids: [...src.ids]}
	if src.ids.len == 1 { assert p.ids.len != 1 }
}'
	for bits in [32, 64] {
		program := generate_partial('field_spreads.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 3
		assert program.obligations.count(it.description.starts_with('assertion:')) == 4
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				if goal.function_name == 'reported' {
					assert result.counterexample.any(it.name == 'src.ids.len' && it.value == '1')
				}
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['distinct assertion', 'empty array is not empty',
			'replaced array is not empty', 'reported assertion'], failures.str()
	}
}

fn test_array_field_spreads_copy_slice_lengths() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
fn checked(src Page, lo int, hi int) {
	if lo >= 0 && lo < hi && hi <= src.ids.len {
		p := Page{ids: [...src.ids[lo..hi]]}
		assert p.ids.len == hi - lo
		_ = p.ids.last()
	}
}
fn mixed(xs []int, i int) {
	if i >= 0 && i <= xs.len && xs.len < 100 {
		p := Page{ids: [7, ...xs[..i], ...[...xs[i..], 9]]}
		assert p.ids.len == xs.len + 2
	}
}
fn saved() {
	mut src := Page{ids: [1, 2, 3]}
	dst := Page{ids: [...src.ids[1..]]}
	src.ids = []int{}
	assert dst.ids.len == 2
}
fn empty(xs []int) {
	p := Page{ids: [...xs[..0]]}
	_ = p.ids.first()
}
fn past(xs []int) {
	if xs.len > 0 {
		p := Page{ids: [...xs[1..]]}
		_ = p.ids[xs.len - 1]
	}
}
fn invalid(xs []int) {
	_ = Page{ids: [...xs[1..]]}
}
fn later(xs []int) {
	p := Page{ids: [...[]int{len: 1}, ...xs[1..], 7]}
	assert p.ids.len >= 2
}
fn tail(xs []int) {
	if xs.len >= 2 {
		dst := Page{ids: [...xs[1..]]}
		_ = dst.ids.last()
	}
}'
	for bits in [32, 64] {
		program := generate_partial('spread_slices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('slice bounds are in range:')) == 9
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 3
		assert program.obligations.count(it.description.starts_with('assertion:')) == 4
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['empty array is not empty', 'invalid slice bounds are in range',
			'later slice bounds are in range', 'past element index is in bounds'], failures.str()
	}
}

fn test_array_field_spreads_with_parentheses() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
fn checked(src Page) {
	p := Page{ids: [...(src.ids)]}
	if src.ids.len > 0 { _ = p.ids.first() }
}
fn mixed(xs []int, i int) {
	if i >= 0 && i <= xs.len && xs.len < 100 {
		p := Page{ids: [...(xs[..i]), ...([7, ...((xs[i..]))]), ...((xs))]}
		assert p.ids.len == 1 + 2 * xs.len
	}
}
fn saved() {
	mut src := Page{ids: [1, 2]}
	p := Page{ids: [...((src.ids))]}
	src.ids = []int{}
	assert p.ids.len == 2
}
fn empty(xs []int) {
	p := Page{ids: [...(xs[..0])]}
	_ = p.ids.last()
}
fn invalid(xs []int) {
	_ = Page{ids: [...([7, ...(xs[1..])])]}
}
fn different(xs []int, ys []int) {
	p := Page{ids: [...(xs)]}
	assert p.ids.len == ys.len
}'
	for bits in [32, 64] {
		program := generate_partial('spread_parens.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('slice bounds are in range:')) == 4
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 2
		assert program.obligations.count(it.description.starts_with('assertion:')) == 3
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['different assertion', 'empty array is not empty',
			'invalid slice bounds are in range'], failures.str()
	}
}

fn test_array_field_spreads_at_depth_limit() ! {
	config := sequence_solver() or { return }
	// One more list hides the literal [7] beyond the counting limit.
	depth := max_field_spread_depth - 1
	near := '[...'.repeat(depth) + '[...xs, ...[7]]' + ']'.repeat(depth)
	grouped := '('.repeat(depth + 2) + '[1, ...xs]' + ')'.repeat(depth + 2)
	source := 'struct Page { ids []int }
fn checked(xs []int) {
	if xs.len < 100 {
		a := Page{ids: ${near}}
		assert a.ids.len == xs.len + 1
		b := Page{ids: [...${grouped}]}
		assert b.ids.len == xs.len + 1
	}
}
fn wrong(xs []int) {
	p := Page{ids: [...${near}]}
	assert p.ids.len == xs.len
}'
	for bits in [32, 64] {
		program := generate_partial('spread_depth.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 3
		for goal in program.obligations {
			result := check(goal, config)!
			if goal.function_name == 'wrong' {
				assert result.status == .disproved, goal.description
			} else {
				assert result.status == .proved, goal.description
			}
		}
	}
}

fn test_array_field_spreads_with_array_initializers() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
}
struct Point { x int }
fn (a Point) + (b Point) Point { return Point{ x: a.x ^ b.x } }
fn sizes(xs []int, n int) {
	if n >= 0 && n < 100 && xs.len < 100 {
		p := Page{ids: [...[]int{len: n + 1, cap: n + 3}, ...xs, ...[]int{cap: n}]}
		assert p.ids.len == n + 1 + xs.len
	}
}
fn checked(xs []int, n int) {
	if n >= 0 && n < 100 && xs.len < 100 {
		p := Page{ids: [...xs, ...[]int{len: n}, ...[]int{len: 2}, ...[]int{cap: 5}]}
		assert p.ids.len == xs.len + n + 2
	}
}
fn mixed(src Page, n int) {
	if n > 0 && n <= src.ids.len && src.ids.len < 100 {
		p := Page{ids: [7, ...[...src.ids[n..], ...[]int{len: n, init: 3}]]}
		assert p.ids.len == src.ids.len + 1
	}
}
fn saved() {
	mut n := 2
	p := Page{ids: [...[]int{len: n}]}
	n = 0
	assert p.ids.len == 2
}
fn empty(xs []int) {
	p := Page{ids: [...xs[..0], ...[]int{cap: 4}]}
	_ = p.ids.last()
}
fn invalid(n int) {
	_ = Page{ids: [...[]int{len: n}]}
}
fn past(n int) {
	if n >= 0 && n < 100 {
		p := Page{ids: [...[]int{len: n}]}
		_ = p.ids[n]
	}
}
fn wrong(xs []int) {
	if xs.len < 100 {
		p := Page{ids: [...xs, ...[]int{len: 2}]}
		assert p.ids.len == xs.len + 4
	}
}
fn divided(xs []int, d int) {
	_ = Page{ids: [...xs, ...[]int{len: 1, init: 1 / d}]}
}
struct Bytes { ids []u8 }
fn oversized(xs []u8) {
	p := Bytes{ids: [...xs, ...[...[]u8{len: 2147483647}, u8(7)]]}
	assert p.ids.len == xs.len
}'
	for bits in [32, 64] {
		program := generate_partial('spread_initializers.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array length or capacity')) == 14
		assert program.obligations.count(it.description.starts_with('assertion:')) == 6
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['divided division divisor is nonzero', 'empty array is not empty',
			'invalid array length or capacity is not negative and below 2^31', 'oversized assertion',
			'past element index is in bounds', 'wrong assertion'], failures.str()
	}
}

fn test_array_field_lengths_with_stable_siblings() ! {
	config := sequence_solver() or { return }
	source := 'struct Page {
mut:
	ids []int
	more []int
	count int
}
fn checked(xs []int, n int) {
	if n >= 0 && n < 100 && xs.len < 100 {
		p := Page{ids: [...xs, ...[]int{len: n}], count: n + 1}
		assert p.ids.len == xs.len + n
		assert p.count == n + 1
	}
}
fn pair(xs []int, n int) {
	if n > 0 && n < 100 && n <= xs.len {
		p := Page{more: []int{len: n}, ids: [...xs[n..]]}
		assert p.ids.len == xs.len - n
		assert p.more.len == n
		_ = p.more.last()
	}
}
fn saved() {
	mut xs := [4, 5]
	p := Page{ids: [...xs], more: []int{cap: 3}}
	xs.clear()
	assert p.ids.len == 2
}
fn empty(xs []int) {
	p := Page{ids: [...xs[..0]], more: []int{len: 2}}
	_ = p.ids.first()
}
fn distinct(xs []int, n int) {
	if n >= 0 && n < 100 {
		p := Page{ids: [...xs], more: []int{len: n}}
		assert p.ids.len == p.more.len
	}
}
fn invalid(xs []int, n int) {
	_ = Page{ids: [...xs[n..]], more: []int{len: n}}
}
struct Book {
	left Page
	right Page
}
fn nested(xs []int, ys []int) {
	b := Book{left: Page{ids: [...xs]}, right: Page{ids: [...ys]}}
	assert b.left.ids.len == xs.len
	assert b.right.ids.len == ys.len
}
fn clear(mut xs []int) int {
	xs.clear()
	return 1
}
fn changed() {
	mut xs := [1, 2]
	p := Page{more: []int{len: clear(mut xs)}, ids: [...xs]}
	assert p.ids.len == 2
}'
	for bits in [32, 64] {
		program := generate_partial('sibling_lengths.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('slice bounds are in range:')) == 3
		assert program.obligations.count(it.description.starts_with('array length or capacity')) == 7
		assert program.obligations.count(it.description.starts_with('assertion:')) == 9
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == [
			'changed array length or capacity is not negative and below 2^31',
			'changed assertion',
			'distinct assertion',
			'empty array is not empty',
			'invalid array length or capacity is not negative and below 2^31',
			'invalid slice bound is not negative',
			'invalid slice bounds are in range',
		], failures.str()
	}
}

fn test_array_field_spreads_with_struct_elements() ! {
	config := sequence_solver() or { return }
	source := 'struct Entry { id int }
struct Page {
mut:
	items []Entry
	more []Entry
}
fn checked(xs []Entry, n int) {
	if xs.len < 100 {
		p := Page{items: [Entry{n}, ...xs, Entry{id: 8}]}
		assert p.items.len == xs.len + 2
		_ = p.items[xs.len + 1]
	}
}
fn pair(xs []Entry, n int) {
	if n >= 0 && n <= xs.len && xs.len < 100 {
		p := Page{items: [...xs[n..]], more: [Entry{n}, ...[...xs[..n], Entry{0}]]}
		assert p.items.len == xs.len - n
		assert p.more.len == n + 2
	}
}
fn saved() {
	mut xs := [Entry{1}, Entry{2}]
	p := Page{items: [...xs, Entry{3}]}
	xs.clear()
	assert p.items.len == 3
}
fn wrong(xs []Entry) {
	p := Page{items: [...xs, Entry{7}]}
	assert p.items.len == xs.len
}
fn invalid(xs []Entry, n int, d int) {
	_ = Page{items: [Entry{10 / d}, ...xs[n..]]}
}
fn empty(xs []Entry) {
	p := Page{items: [...xs[..0]], more: [Entry{1}]}
	_ = p.items.last()
}
fn clear(mut xs []Entry) int {
	xs.clear()
	return 1
}
fn changed() {
	mut xs := [Entry{2}]
	p := Page{items: [Entry{clear(mut xs)}, ...xs]}
	assert p.items.len == 2
}
fn sized(xs []Entry, n int) {
	if xs.len < 100 && n >= 0 && n < 100 {
		p := Page{items: [(Entry{1}), ...xs, ...[]Entry{len: n, init: Entry{index}}]}
		assert p.items.len == 1 + xs.len + n
	}
}
fn divided(xs []Entry, d int) {
	_ = Page{items: [...xs, ...[]Entry{len: 2, init: Entry{1 / d}}]}
}'
	for bits in [32, 64] {
		program := generate_partial('spread_entries.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('slice bounds are in range:')) == 4
		assert program.obligations.count(it.description.starts_with('array length or capacity')) == 2
		assert program.obligations.count(it.description.starts_with('assertion:')) == 7
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description.all_before(':')
			}
		}
		failures.sort()
		assert failures == ['changed assertion', 'divided division divisor is nonzero',
			'empty array is not empty', 'invalid division divisor is nonzero',
			'invalid slice bound is not negative', 'invalid slice bounds are in range',
			'wrong assertion'], failures.str()
	}
}

fn test_slicing_dynamic_fields_preserves_the_original_length() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	id int
}
struct Entries {
	items []Item = [Item{1}, Item{2}]
}
struct Page {
mut:
	ids []int
}
struct Book {
	page Entries
}
fn copies() {
	b := Book{}
	tail := b.page.items[1..].clone()
	assert tail.len == 1
	_ = tail.first()
	_ = b.page.items.last()
	back := b.page.items[..1].reverse()
	assert back.len == 1
	assert b.page.items.len == 2
}
fn inspect(p Page) { _ = p.ids.len }
fn clipped(i int) {
	p := Page{ids: [1,2,3]}
	part := p.ids#[1..i]
	assert part.len <= 3
	inspect(p)
	_ = p.ids[2]
}
fn suffix(ids []int, i int) {
	if i < 0 || i >= ids.len { return }
	p := Page{ids: ids}
	part := p.ids[i..].clone()
	assert part.len == ids.len - i
	_ = part.first()
	assert p.ids.len == ids.len
	_ = p.ids[i]
}
fn empty() {
	p := Page{}
	part := p.ids[..].clone()
	assert part.len == 0
	_ = p.ids.last()
}
fn clear(mut p Page) { p.ids = []int{} }
fn changed() {
	mut p := Page{ids: [1,2]}
	part := p.ids[1..].clone()
	clear(mut p)
	assert part.len == 1
	_ = p.ids.first()
}
fn exposed() {
	p := Page{ids: [1,2]}
	mut ptr := unsafe { &p }
	_ = p.ids[..].clone()
	ptr.ids = []int{}
	_ = p.ids.last()
}
fn touch(mut ids []int) { if ids.len > 0 { ids[0] = 7 } }
fn shared() {
	mut ids := [1,2]
	p := Page{ids: ids}
	old := p.ids[0]
	part := p.ids[1..].clone()
	touch(mut ids)
	assert part.len == 1
	assert p.ids.len == 2
	assert p.ids[0] == old
}'
	for bits in [32, 64] {
		program := generate_partial('field_slices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 11
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == ['changed array is not empty: p.ids.first()',
			'empty array is not empty: p.ids.last()', 'exposed array is not empty: p.ids.last()',
			'shared assertion: assert p.ids[0] == old'], failures.str()
	}
}

fn test_saved_struct_slices() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
fn saved(a Item, b Item, lo int, hi int) {
	items := [a, b, a, b]!
	part := items[1..3]
	assert part.first() == b
	assert part.last() == a
	assert part.index(b) == 0
	assert part.last_index(a) == 1
	empty := items[1..1]
	assert a !in empty
	assert empty.last_index(b) == -1
	if lo < 0 || hi < lo || hi > items.len { return }
	view := items[lo..hi]
	if lo == hi {
		assert a !in view
		assert view.index(a) == -1
		return
	}
	assert view.first() == items[lo]
	assert view.last() == items[hi-1]
	for j, item in view { assert item == items[lo+j] }
	assert view.index(items[lo]) == 0
	assert view.last_index(items[hi-1]) == view.len-1
}
fn copy() {
	items := [Item{1}, Item{2}, Item{3}]!
	mut start := 1
	part := items[start..]
	start = 0
	unsafe { items[1].x = 4 }
	assert part[start].x == 2
	assert part.last().x == 3
}'
	for bits in [32, 64] {
		program := generate_partial('saved.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.any(it.function_name == 'copy')
		assert program.obligations.any(it.function_name == 'saved')
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_struct_slice_search_only_compares_visited_elements() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
	x int
}
fn (a Item) == (b Item) bool { return 6 / a.x == b.x }
fn visited(start int) {
	if start < 1 || start > 2 { return }
	items := [Item{0}, Item{2}, Item{2}, Item{0}]!
	part := items[start..3]
	assert Item{3} in part
	assert part.index(Item{3}) == 0
	assert part.last_index(Item{3}) == part.len-1
	tail := items[start..]
	assert tail.index(Item{3}) == 0
	head := items[..start+1]
	assert head.last_index(Item{3}) == start
}
fn all(start int) {
	if start < 0 || start > 2 { return }
	items := [Item{2}, Item{0}, Item{3}]!
	part := items[start..]
	_ = part.contains(Item{3})
}'
	for bits in [32, 64] {
		program := generate_partial('visits.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 5
		mut failures := []string{}
		for goal in program.obligations {
			if goal.function_name !in ['visited', 'all'] { continue }
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		assert failures == ['all'], failures.str()
	}
}

fn test_saved_struct_slices_reject_unsafe_reads() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
fn bounds(i int) {
	items := [Item{1}, Item{2}]!
	part := items[i..]
	_ = part.first()
}
fn empty() {
	items := [Item{1}, Item{2}]!
	part := items[1..1]
	_ = part.last()
}
fn escaped() {
	items := [Item{1}, Item{2}]!
	part := items[1..]
	mut other := unsafe { part }
	other[0].x = 3
	assert part[0].x == 2
}
fn wrong() {
	items := [Item{1}, Item{0}]!
	part := items[1..]
	assert part[0].x == 1
}
fn zero() {
	items := [Item{1}, Item{0}]!
	part := items[1..]
	_ = 6 / part.first().x
}
fn past() {
	items := [Item{1}, Item{0}]!
	part := items[1..]
	_ = part[1]
}
fn stale() {
	items := [Item{1}, Item{2}]!
	part := items[1..]
	unsafe { part[0].x = 3 }
	assert part[0].x == 2
}'
	for bits in [32, 64] {
		program := generate_partial('unsafe_slices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		failures.sort()
		assert failures == ['bounds', 'bounds', 'bounds', 'empty', 'escaped', 'past', 'stale',
			'wrong', 'zero'], failures.str()
	}
}

fn test_local_struct_array_read_counterexamples() ! {
	config := sequence_solver() or { return }
	source := 'struct Point {
mut:
	x int
}
fn missing(a Point, b Point) {
	items := [a]
	_ = items[items.index(b)].x
}
fn unguarded(i int) {
	items := [Point{1}, Point{2}]!
	_ = items[i].x
}
fn wrong(i int) {
	items := [Point{1}, Point{2}]
	if i >= 0 && i < 2 { assert items[i].x == 1 }
}
fn escaped() {
	items := [Point{1}]
	mut ptr := unsafe { &items[0] }
	ptr.x = 2
	assert items.last().x == 1
}
fn (a []Point) first() Point { return Point{42} }
fn overridden() {
	items := [Point{1}]
	assert items.first().x == 1
}'
	for bits in [32, 64] {
		program := generate_partial('unsafe_reads.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		failures.sort()
		assert failures == ['escaped', 'missing', 'overridden', 'unguarded', 'wrong'], failures.str()
	}
}

fn test_array_first_and_last() ! {
	config := sequence_solver() or { return }
	source := 'pub fn dynamic(a []int) {
	if a.len == 0 { return }
	assert a.first() == a[0]
	assert a.last() == a[a.len - 1]
	if a.len == 1 { assert a.first() == a.last() }
	x := a.last()
	assert a.last_index(x) == a.len - 1
}
pub fn local() {
	mut a := [1, 2, 3]
	assert a.first() == 1
	assert a.last() == 3
	a[0] = 5
	a << 9
	assert a.first() == 5
	assert a.last() == 9
}
pub fn fixed(a [4]u8) {
	assert a.first() == a[0]
	assert a.last() == a[3]
	part := a[1..3]
	assert part.first() == a[1]
	assert part.last() == a[2]
}
pub fn flags(a []bool) {
	if a.len > 0 {
		assert a.first() == a[0]
		assert a.last() == a[a.len - 1]
	}
}
pub fn guarded(a []int) {
	if a.len > 0 && a.first() == 7 { assert a[0] == 7 }
}
pub fn floats(a []f64) {
	if a.len == 0 { return }
	if a[0] == 1.0 { assert a.first() == 1.0 }
}
type Numbers = []int
fn (a Numbers) first() int { return 42 }
pub fn override(a Numbers) { _ = a.first() }'
	for bits in [32, 64] {
		program := generate_partial('endpoints.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 16
		assert !program.obligations.any(it.function_name == 'override')
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_array_first_and_last_counterexamples() ! {
	config := sequence_solver() or { return }
	source := 'pub fn unguarded(a []int) int { return a.first() }
pub fn unguarded_last(a []bool) bool { return a.last() }
pub fn empty() {
	a := []u8{}
	_ = a.first()
}
pub fn wrong() {
	a := [1,2]
	assert a.last() == 1
}
pub fn distinct(a []int) {
	if a.len < 2 { return }
	assert a.first() == a.last()
}
pub fn changed() {
	mut a := [1,2]
	x := a.last()
	a << 3
	assert a.last() == x
}'
	for bits in [32, 64] {
		program := generate_partial('endpoints.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name in ['empty', 'unguarded', 'unguarded_last'] {
					'array is not empty:'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['changed', 'distinct', 'empty', 'unguarded', 'unguarded_last', 'wrong']
	}
}

fn test_float_array_search_conversions() ! {
	config := sequence_solver() or { return }
	// As in a project with string addition, an unrelated + overload is in scope.
	source := 'struct Point { x int }
fn (a Point) + (b Point) Point { return Point{ x: a.x ^ b.x } }
pub fn narrow() {
	a := [f32(0.1), -0.1, 16777216.0, 0.1, 0]
	assert 0.1 in a
	assert a.contains(-0.1)
	assert a.index(0.1) == 0
	assert a.last_index(0.1) == 3
	assert a.index(16777217.0) == 2
	assert a.contains(16777217)
	assert a.index(0) == 4
	assert -0.0 in a
	x := 0.1
	assert x !in a
	assert !a.contains(x)
	assert a.index(x) == -1
	assert a.last_index(x) == -1
	assert a.index(f64(0.1)) == -1
	assert a.index((x)) == 0
	assert a.last_index((x)) == 3
	assert a.index(-x) == 1
	assert a.contains(x + 0.0)
	assert x + 0.0 in a
	assert (x) in a
	assert -x in a
	assert x * 2.0 !in a
	assert a.index((f64(0.1))) == 0
	assert a.last_index(x / 1.0) == 3
	big := 16777217.0
	small := 16777216.0
	assert a.index(big - small) == -1
	assert a.index(big - 1) == 2
}
pub fn indexed() {
	a := [f32(0.1), -0.1, 0.1, 0.25]
	mut b := [0.1, 0.1]
	c := [0.1, 0.1]!
	i := 0
	assert b[0] !in a
	assert a.index(b[i]) == -1
	assert a.last_index(c[i]) == -1
	assert a.index(b[i + 1]) == 0
	assert c[i + 1] in a
	assert a.last_index(b[(i)]) == 2
	assert a.index(-b[i]) == 1
	assert a.index(f64(b[i + 1])) == -1
	assert a.contains(b[i] + 0.0)
	b[0] = 0.25
	assert a.index(b[0]) == 3
}
pub fn indexed_symbolic(a []f32, b []f64, i int) {
	if i < 0 || i >= b.len { return }
	x := b[i]
	assert (b[i] in a) == a.contains(x)
	assert a.index(b[i]) == a.index(x)
	assert a.last_index(b[i]) == a.last_index(x)
	assert a.index((b[i])) == a.index(f32(x))
	assert a.index(b[i + 0]) == a.index(f32(x))
}
pub fn wide(x f32) {
	a := [0.1, f64(x), 0.25]
	assert a.index(f32(0.25)) >= 0
	assert a.last_index(f32(0.25)) == 2
	assert a.contains(x) == (x == x)
	if x == f32(0.1) { assert a.index(x) == 1 }
}
pub fn symbolic(a []f32, x f64, n int) {
	assert a.contains(0.1) == (f32(0.1) in a)
	assert a.index(16777217) == a.index(f32(16777216))
	assert a.last_index(n) == a.last_index(f32(n))
	if x != f64(f32(x)) {
		assert x !in a
		assert a.index(x) == -1
		assert a.last_index(x) == -1
	} else {
		assert a.contains(x) == a.contains(f32(x))
		assert a.index(x) == a.index(f32(x))
		assert a.last_index(x) == a.last_index(f32(x))
	}
}
pub fn expressions(a []f32, x f64, y f64) {
	assert a.contains((x)) == a.contains(f32(x))
	assert a.index(x + y) == a.index(f32(x + y))
	assert a.last_index(-x) == a.last_index(f32(-x))
}
pub fn dynamic(a []f64, x f32) {
	assert (x in a) == a.contains(f64(x))
	assert a.index(x) == a.index(f64(x))
	assert a.last_index(x) == a.last_index(f64(x))
}
pub fn repeated() {
	mut a := [f32(0.1),0.25]
	a << f32(0.1)
	x := f64(f32(0.1))
	assert a.index(x) == 0
	assert a.last_index(x) == 2
	a[0] = 0.5
	assert a.index(x) == 2
}'
	for bits in [32, 64] {
		program := generate_partial('search_conversions.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 62
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_float_array_search_conversion_counterexamples() ! {
	config := sequence_solver() or { return }
	source := 'pub fn literal() {
	a := [f32(0.1)]
	assert 0.1 !in a
}
pub fn named() {
	a := [f32(0.1)]
	x := 0.1
	assert a.contains(x)
}
pub fn widened() {
	a := [0.1]
	assert a.index(f32(0.1)) == 0
}
pub fn rounded() {
	a := [f32(16777216)]
	assert a.last_index(16777217) == -1
}
pub fn missing(a []f32, x f64) {
	_ = a[a.index(x)]
}
pub fn unchecked(a []f32, b []f64, i int) {
	_ = a.index(b[i])
}
pub fn direct() {
	a := [f32(0.1)]
	b := [0.1]
	assert a.contains(b[0])
}
pub fn computed() {
	a := [f32(0.1)]
	b := [0.1]
	i := 0
	assert a.index(b[i + 0]) == -1
}
pub fn nan(x f32) {
	a := [f64(x)]
	assert x in a
}
pub fn complex() {
	a := [f32(0.1)]
	x := 0.1
	assert a.index((x)) == -1
}
pub fn precision() {
	a := [f32(0)]
	x := 16777217.0
	y := 16777216.0
	assert a.contains(x - y)
}
pub fn division(a []f32, x f64, y f64) {
	_ = a.index(x / y)
}
fn replace(mut a []f32) f64 {
	if a.len > 0 {
		a[0] = 0.25
	}
	return 0.0
}
pub fn mutation() {
	mut a := [f32(0.1)]
	x := 0.1
	assert a.contains(x + f64(replace(mut a)))
}'
	for bits in [32, 64] {
		program := generate_partial('search_conversions.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name in ['missing', 'unchecked'] {
					'element index is in bounds:'
				} else if goal.function_name == 'division' {
					'floating-point divisor is nonzero:'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}: ${result.detail}'
			}
		}
		failures.sort()
		assert failures == ['complex', 'computed', 'direct', 'division', 'literal', 'missing',
			'mutation', 'named', 'nan', 'precision', 'rounded', 'unchecked', 'widened']
	}
}

fn test_float_array_searches() ! {
	config := sequence_solver() or { return }
	source := 'pub fn local() {
	mut a := [-0.0, 1.25, 0.0, 1.25]
	assert 0.0 in a
	assert a.contains(-0.0)
	assert a.index(0.0) == 0
	assert a.last_index(-0.0) == 2
	assert a.index(1.25) == 1
	assert a.last_index(1.25) == 3
	assert 9.0 !in a
	a[0] = 1.25
	assert a.index(0.0) == 2
	assert a.index(1.25) == 0
}
pub fn symbolic(a []f64, x f64) {
	i := a.index(x)
	j := a.last_index(x)
	assert (x in a) == a.contains(x)
	assert (i >= 0) == (x in a)
	assert (i >= 0) == (j >= 0)
	assert i <= j
	if x != x {
		assert x !in a
		assert i == -1
		assert j == -1
	}
	if i < 0 { return }
	assert a[i] == x
	assert a[j] == x
}
pub fn observed(a []f32, i int) {
	if i < 0 || i >= a.len { return }
	x := a[i]
	if x != x { return }
	assert x in a
	assert a.index(x) <= i
	assert a.last_index(x) >= i
	if x == f32(0) {
		assert a.contains(f32(-0.0))
		assert a.index(f32(0)) == a.index(f32(-0.0))
		assert a.last_index(f32(0)) == a.last_index(f32(-0.0))
	}
}
pub fn stored(mut a []f64, x f64) {
	if a.len > 1000 || x != x { return }
	a << x
	assert a.last_index(x) == a.len - 1
	a[0] = -0.0
	assert a.index(0.0) == 0
	a << [3.5, 4.5]
	assert 3.5 in a
	assert a.last_index(4.5) == a.len - 1
}
pub fn fixed() {
	a := [f32(-0.0), f32(0.5), f32(0)]!
	assert a.index(f32(0)) == 0
	assert a.last_index(f32(-0.0)) == 2
	assert f32(0.5) in a
}
pub fn literal(x f64) {
	assert -0.0 in [0.0, 1.0]
	assert 0.5 !in [0.0, 1.0]
	assert (x in [x]) == (x == x)
	assert 1.0 in [1.0, 2.0 / x]
}'
	for bits in [32, 64] {
		program := generate_partial('float_search.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 35
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_float_array_search_counterexamples() ! {
	config := sequence_solver() or { return }
	source := 'pub fn nan(x f64) {
	a := [x]
	assert a.contains(x)
}
pub fn nan_read(a []f32, i int) {
	if i < 0 || i >= a.len { return }
	x := a[i]
	assert x in a
}
pub fn zeros() {
	a := [-0.0, 1.0, 0.0]
	assert a.index(0.0) == 2
}
pub fn repeated() {
	a := [0.5, 0.5]
	assert a.last_index(0.5) == 0
}
pub fn missing(a []f64, x f64) {
	_ = a[a.index(x)]
}
pub fn changed() {
	mut a := [1.25, 3.0]
	a[0] = 0.5
	assert a.contains(1.25)
}'
	for bits in [32, 64] {
		program := generate_partial('float_search.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name == 'missing' {
					'element index is in bounds:'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['changed', 'missing', 'nan', 'nan_read', 'repeated', 'zeros']
	}
}

fn test_array_search_methods() ! {
	config := sequence_solver() or { return }
	source := 'pub fn local(flag bool) {
	mut a := [4, 7, 4, 9]
	assert a.contains(4)
	assert a.index(4) == 0
	assert a.last_index(4) == 2
	a[0] = 0
	assert a.index(4) == 2
	b := if flag { [4, 4, 8] } else { [4] }
	assert b.last_index(4) == if flag { 1 } else { 0 }
	assert b.index(8) == if flag { 2 } else { -1 }
	empty := []int{}
	assert !empty.contains(1)
	assert empty.index(1) == -1
	assert empty.last_index(1) == -1
}
pub fn dynamic(a []int, x int) {
	i := a.index(x)
	j := a.last_index(x)
	assert a.contains(x) == (x in a)
	assert (i >= 0) == a.contains(x)
	assert (j >= 0) == (i >= 0)
	assert i <= j
	if i < 0 { return }
	assert a[i] == x
	assert a[j] == x
}
pub fn observed(a []bool, i int) {
	if i < 0 || i >= a.len { return }
	x := a[i]
	assert a.index(x) >= 0
	assert a.index(x) <= i
	assert a.last_index(x) >= i
}
pub fn large(a [1000]u8, x u8) {
	first := a.index(x)
	last := a.last_index(x)
	if a[222] == x {
		assert first >= 0 && first <= 222
		assert last >= 222
	}
}
pub fn iterated(a []int) {
	for i, v in a {
		assert a.index(v) >= 0
		assert a.index(v) <= i
		assert a.last_index(v) >= i
	}
}
pub fn appended(mut a []int, x int) {
	if a.len > 1000 { return }
	a << x
	assert a.last_index(x) == a.len - 1
}'
	for bits in [32, 64] {
		program := generate_partial('search.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 24
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_array_search_method_counterexamples() ! {
	config := sequence_solver() or { return }
	source := 'pub fn first() {
	a := [7, 2, 7]
	assert a.index(7) == 2
}
pub fn last() {
	a := [7, 2, 7]
	assert a.last_index(7) == 0
}
pub fn changed(mut a []int) {
	if a.len != 1 { return }
	a[0] = 5
	i := a.index(5)
	a[0] = 7
	assert i == a.index(5)
}
pub fn duplicate(a []int, x int) {
	if a.contains(x) { assert a.index(x) == a.last_index(x) }
}
pub fn missing(a []int, x int) {
	_ = a[a.last_index(x)]
}
pub fn bounds(a []int, i int) { assert a.contains(a[i]) }'
	for bits in [32, 64] {
		program := generate_partial('search.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name in ['bounds', 'missing'] {
					'element index is in bounds'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['bounds', 'changed', 'duplicate', 'first', 'last', 'missing']
	}
}

fn test_symbolic_array_membership() ! {
	config := sequence_solver() or { return }
	source := 'pub fn dynamic(a []int, i int, x int, y int) {
	if i < 0 || i >= a.len { return }
	assert a[i] in a
	if x == y { assert (x in a) == (y in a) }
}
pub fn before(a []u8, i int, x u8) {
	if x in a || i < 0 || i >= a.len { return }
	assert a[i] != x
}
pub fn empty(a []bool, x bool) {
	if a.len == 0 { assert x !in a }
	if x in a { assert a.len > 0 }
}
pub fn singleton(a []int, x int) {
	if a.len != 1 || x !in a { return }
	assert a[0] == x
}
pub fn large(a [1000]i16, i int) {
	if i < 0 || i >= a.len { return }
	assert a[i] in a
}
pub fn writes(mut a []int, i int, x int) {
	if i < 0 || i >= a.len || a.len > 1024 { return }
	a[i] = x
	assert x in a
	a << 7
	assert 7 in a
	a << [8, 9]
	assert 8 in a
	assert 9 in a
}
pub fn filled(n int) {
	if n <= 0 || n > 1000 { return }
	a := []int{len: n, init: 7}
	assert 7 in a
	assert 9 !in a
}
pub fn iterated(a []int) {
	for x in a { assert x in a }
}'
	for bits in [32, 64] {
		program := generate_partial('membership.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['dynamic', 'before', 'empty', 'singleton', 'large', 'writes', 'filled', 'iterated'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_symbolic_array_membership_counterexamples() ! {
	config := sequence_solver() or { return }
	source := 'pub fn absent(a []int, x int) { assert x in a }
pub fn present(a []bool, x bool) { assert x !in a }
pub fn bounds(a []u8, i int) { assert a[i] in a }
pub fn changed(mut a []int, x int) {
	if x !in a || a.len != 1 { return }
	a[0] = 0
	assert x in a
}
pub fn distinct(a []int, b []int, i int) {
	if i < 0 || i >= a.len { return }
	assert a[i] in b
}
pub fn other(a []int, x int) {
	if x !in a || a.len < 2 { return }
	assert a[0] == x
}'
	for bits in [32, 64] {
		program := generate_partial('membership.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name == 'bounds' {
					'element index is in bounds'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['absent', 'bounds', 'changed', 'distinct', 'other', 'present']
	}
}

fn test_bounded_array_membership() ! {
	config := sequence_solver() or { return }
	source := 'struct Pair { x int }
fn (a Pair) == (b Pair) bool { return a.x == b.x }
pub fn fixed(a [4]int, i int, x int) {
	if i < 0 || i >= a.len { return }
	assert a[i] in a
	if x !in a { assert x != a[i] }
	if x in a { assert x == a[0] || x == a[1] || x == a[2] || x == a[3] }
}
pub fn local(x int) {
	mut a := [1, 2, 3]
	assert 2 in a
	a[1] = x
	assert x in a
	if x != 2 { assert 2 !in a }
}
pub fn branch(flag bool) {
	a := if flag { [1, 2] } else { [3] }
	assert (2 in a) == flag
	assert 4 !in a
}
pub fn typed(a [5]u8, b [16]i16, c [3]bool) {
	part := a[1..4]
	assert a[2] in part
	if a[0] == 255 { assert 255 in a }
	assert b[15] in b
	assert c[1] in c
	empty := []int{}
	assert 1 !in empty
}'
	for bits in [32, 64] {
		program := generate_partial('membership.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion:')).len == 13
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_bounded_array_membership_counterexamples() ! {
	config := sequence_solver() or { return }
	source := 'pub fn absent(a [3]int, x int) { assert x in a }
pub fn present(a [4]int) { assert a[1] !in a }
pub fn changed() {
	mut a := [1, 2, 3]
	a[1] = 5
	assert 2 in a
}
pub fn outside(a [6]u8) {
	part := a[1..4]
	assert a[4] in part
}
pub fn bounds(a [4]int, i int) { assert a[i] in a }'
	for bits in [32, 64] {
		program := generate_partial('membership.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name == 'bounds' {
					'element index is in bounds'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['absent', 'bounds', 'changed', 'outside', 'present']
	}
}

fn test_saved_dynamic_array_slices_keep_checked_elements() ! {
	config := sequence_solver() or { return }
	// Proving lo + i < a.len with three symbolic 64-bit bounds can exceed
	// the default solver budget even when the two element reads agree.
	symbolic_config := SolverConfig{ ...config, resource_limit: 10_000_000 }
	source := 'fn symbolic(a []int, lo int, hi int, i int) {
	if lo < 0 || hi < lo || hi > a.len || i < 0 || i >= hi - lo { return }
	part := a[lo..hi]
	assert part[i] == a[lo + i]
}
fn popped() {
	mut a := [1, 2, 3, 4]
	all := a[..]
	tail := all[1..]
	part := tail[1..3]
	x := a.pop()
	assert a.len == 3 && all.len == 4
	assert all[3] == x && part[0] == 3 && part.last() == 4
	mut dest := [0]
	dest << part
	assert dest[1] == 3 && dest[2] == 4
}
fn stored() {
	fixed := [1, 2, 3]!
	mut a := fixed[..]
	a[1] = 7
	part := a[1..]
	assert part[0] == 7
}
fn typed() {
	a := [false, true, false]
	b := a[..2]
	assert !b[0] && b[1]
	values := [f32(1.5), 2.5]
	last := values[1..]
	assert last.first() == 2.5
}'
	for bits in [32, 64] {
		program := generate_partial('views.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 7
		for goal in program.obligations {
			result := check(goal, if goal.function_name == 'symbolic' {
				symbolic_config
			} else {
				config
			})!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_saved_dynamic_array_slices_copy_mutable_storage() ! {
	config := sequence_solver() or { return }
	source := 'type Values = []int
fn mutable_source(mut a []int, i int) {
	if i < 0 || i >= a.len { return }
	old := a[i]
	part := a[i..]
	a[i] = 7
	assert part[0] == old
}
fn mutable_target() {
	a := [false, true, false]
	mut part := a[1..]
	part[0] = false
	assert a[1] && !part[0]
}
fn both(flag bool) {
	mut a := Values([1, 2, 3, 4])
	mut b := a[1..]
	if flag { b[0] = 8 }
	c := b[1..]
	b[1] = 9
	a[2] = 7
	assert a[1] == 2
	assert b[0] == if flag { 8 } else { 2 }
	assert b[1] == 9 && c[0] == 3
}
fn explicit() {
	mut a := [f32(1.5), 2.5, 3.5]
	mut b := a[1..].clone()
	a[1] = 0
	b[1] = 9
	assert b[0] == 2.5 && a[2] == 3.5
}'
	for bits in [32, 64] {
		program := generate_partial('copies.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 6
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_saved_dynamic_array_slices_survive_writes_to_other_buffers() ! {
	config := sequence_solver() or { return }
	// The unrelated overload must not make builtin integer addition look like a call.
	source := 'struct Point { x int }
fn (a Point) + (b Point) Point { return Point{ x: a.x ^ b.x } }
fn arithmetic(i int) {
	if i != 0 { return }
	mut a := [1, 2, 3]
	b := a[..]
	c := b[1..]
	a[i + 1] = c[0] + 6
	assert c[0] == 2 && a[1] == 8
	a << (c[0] + 3)
	assert c[0] == 2 && a[3] == 5
}
fn wrapped_clone() {
	mut a := [1, 2, 3]
	part := (a[1..])
	saved := part.clone()
	a[1] = 8
	assert saved[0] == 2
}
fn detached() {
	src := [0, 1, 2, 3]
	mut a := src[1..]
	part := unsafe { a[..] }
	tail := part[1..]
	last := a.pop()
	a[1] = 8
	a << tail[0] + 7
	assert last == 3 && tail[0] == 2 && tail[1] == 3
	assert a[0] == 1 && a[1] == 8 && a[2] == 9
}
fn nested(flag bool) {
	mut a := [1, 2, 3, 4]
	b := a[1..]
	c := b[1..]
	if flag { a[2] = 8 } else { a[2] = 9 }
	a[1] = 7
	assert b[0] == 2 && c[0] == 3
}
fn appended(flag bool) {
	src := [1, 2, 3]
	part := src[1..]
	mut dst := [0]
	if flag { dst << part } else { dst << 5 }
	dst[0] = part[0]
	assert part[0] == 2 && src[2] == 3
}
fn cloned() {
	a := [false, true, false]
	part := a[1..]
	mut other := part.clone()
	other[1] = true
	assert other[0] && other[1] && !part[1]
}
fn stored() {
	mut a := [1, 2, 3]
	mut part := a[1..]
	part[1] = 9
	saved := part.clone()
	tail := saved[1..]
	part[0] = 8
	assert saved[0] == 2 && tail[0] == 9
}'
	for bits in [32, 64] {
		program := generate_partial('buffers.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 9
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_saved_dynamic_array_slices_follow_direct_stores() ! {
	config := sequence_solver() or { return }
	source := 'fn updates() {
	mut a := [1, 2, 3, 4]
	part := (a[1..])
	tail := part[1..]
	old := part[0]
	saved := part.clone()
	a[1] += 8
	a[2] = part[0] + 5
	assert old == 2 && saved[1] == 3
	assert part[0] == 10 && tail[0] == 15 && tail[1] == 4
	a.pop()
	a[2] = 9
	assert tail[0] == 15 && tail[1] == 4
}
fn copied_source() {
	src := [1, 2, 3, 4]
	mut a := src[1..]
	part := unsafe { a[1..] }
	a[1] = 7
	assert part[0] == 7 && part[1] == 4 && src[2] == 3
}
fn symbolic(lo int) {
	if lo < 0 || lo >= 3 { return }
	mut a := [1, 2, 3, 4]
	part := (a[lo..])
	a[lo + 1] = 8
	assert part[1] == 8
}
fn conditional(flag bool) {
	mut a := [1, 2, 3]
	part := (a[..])
	tail := part[1..]
	if flag { a[1] = 7 } else { a[1] = 8 }
	assert tail[0] == if flag { 7 } else { 8 }
	a[2] = 9
	assert part[2] == 9 && tail[1] == 9
}'
	for bits in [32, 64] {
		program := generate_partial('stores.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 7
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_shared_scalar_slices_follow_writes_in_both_directions() ! {
	config := sequence_solver() or { return }
	source := 'fn scoped() {
	mut a := [1, 2, 3]
	// Share the buffer instead of making an implicit copy.
	unsafe {
		part := a[1..]
		saved := part.clone()
		a[1] = 8
		assert part[0] == 8 && saved[0] == 2
	}
}
fn updates() {
	mut a := [1, 2, 3, 4, 5]
	sibling := (a[2..])
	// The nested slices deliberately share storage with a.
	mut part := unsafe { a[1..4] }
	mut tail := unsafe { part[1..] }
	old := tail[0]
	tail[0] += 7
	assert a[2] == 10 && part[1] == 10 && sibling[0] == 10
	a[3] = 6
	part[0] = tail[0] + tail[1]
	assert old == 3 && a[1] == 16 && a[0] == 1 && a[4] == 5
	assert tail[1] == 6 && part.len == 3 && a.len == 5
}
fn symbolic(lo int, i int) {
	if lo < 0 || lo > 2 || i < 0 || i >= 4 - lo { return }
	mut a := [u8(1), 2, 3, 4]
	// Keep a writable view with a symbolic offset.
	unsafe {
		mut part := a[lo..]
		part[i] = 9
		assert a[lo + i] == 9
		a[lo + i] = 7
		assert part[i] == 7
	}
}
fn copied() {
	mut a := [1, 2, 3, 4]
	mut b := a[1..]
	mut part := (b[1..])
	part[0] = 7
	assert b[1] == 7
}'
	for bits in [32, 64] {
		program := generate_partial('shared.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 7
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_shared_scalar_slices_require_the_live_source_and_checked_index() ! {
	config := sequence_solver() or { return }
	source := 'fn copied() {
	mut a := [1, 2, 3, 4]
	mut b := a[1..]
	mut part := (b[1..])
	part[0] = 7
	assert a[2] == 7
}
fn replaced() {
	mut a := [1, 2, 3]
	// The view stays on the original allocation.
	mut part := unsafe { a[1..] }
	a = [4, 5, 6]
	part[0] = 7
	assert a[1] == 7
}
fn stale() {
	mut a := [1, 2, 3]
	mut part := (a[1..])
	part[0] = 7
	assert a[1] == 2
}
fn past() {
	mut a := [1, 2, 3]
	mut part := (a[1..2])
	part[1] = 7
}'
	for bits in [32, 64] {
		program := generate_partial('shared.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description.all_before(':')}'
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['copied assertion', 'past element index is in bounds', 'replaced assertion',
			'stale assertion'], failures.str()
	}
}

fn test_local_array_metadata_writes_preserve_shared_elements() ! {
	config := sequence_solver() or { return }
	source := 'fn offset() {
	mut a := [3, 7, 11, 13]
	// Share the elements while retaining separate headers.
	mut b := unsafe { a[..] }
	unsafe { a.offset = 0 }
	assert a[0] == 3 && b[1] == 7
	a.pop()
	x := a.pop_left()
	assert x == 3 && a[0] == 7 && a.len == 2 && b.len == 4
}
fn flags() {
	mut a := [3, 7, 11]
	saved := (a[1..])
	// Changing the flags leaves the saved elements intact.
	unsafe { a.flags = .noshrink }
	assert saved[0] == 7 && a.pop() == 11
}
fn capacity() {
	mut a := [3, 7, 11]
	// Only the capacity changes, so the view still reaches the owner.
	mut b := unsafe { a[1..] }
	unsafe { a.cap = a.len }
	assert b[0] == 7
	b[0] = 9
	assert a[1] == 9
}'
	for bits in [32, 64] {
		program := generate_partial('metadata.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 5
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_local_array_metadata_writes_keep_effects_and_bounds() ! {
	config := sequence_solver() or { return }
	source := 'fn change(mut b []int) int {
	if b.len > 0 { b[0] = 9 }
	return 0
}
fn effects() {
	mut a := [3, 7, 11]
	// Evaluating the new offset can itself write to the buffer.
	mut b := unsafe { a[..] }
	unsafe { a.offset = change(mut b) }
	assert a[0] == 3
}
fn bounds() {
	mut a := [3, 7, 11]
	saved := (a[..])
	// Check the right-hand side even when the offset is untracked.
	unsafe { a.offset = saved[3] }
}
fn unmanaged() {
	mut a := [3, 7, 11]
	// Clearing the managed flag can prevent pop from detaching.
	mut b := unsafe { a[..] }
	unsafe { a.flags = .noshrink }
	a.pop()
	b[1] = 9
	assert a[1] == 7
}'
	for bits in [32, 64] {
		program := generate_partial('metadata_effects.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status != .unknown, result.detail
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description}'
			}
		}
		failures.sort()
		assert failures == ['bounds element index is in bounds: saved[3]',
			'effects assertion: assert a[0] == 3', 'unmanaged assertion: assert a[1] == 7'], failures.str()
	}
}

fn test_array_metadata_preserves_length_when_the_header_address_is_taken() ! {
	config := sequence_solver() or { return }
	source := 'fn owner() {
	mut a := [3, 7, 11, 13]
	// Keep both a writable view and the address of the header.
	mut b := unsafe { a[..] }
	ptr := &a
	unsafe { a.offset = 0 }
	assert a.len == 4
	unsafe { a.flags = .noshrink }
	_ = a[3]
	a.pop()
}
fn view(lo int) {
	if lo < 0 || lo >= 4 { return }
	mut a := [3, 7, 11, 13]
	// The view has a separate header with a symbolic length.
	mut b := unsafe { a[lo..] }
	ptr := &b
	unsafe { b.cap = b.len }
	assert b.len == 4 - lo
	b.pop_left()
}'
	for bits in [32, 64] {
		program := generate_partial('metadata_address.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 2
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 2
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_array_metadata_with_an_exposed_header_checks_resizes_and_bounds() ! {
	config := sequence_solver() or { return }
	source := 'fn stale() {
	mut a := [3, 7, 11, 13]
	// A pointer to the header observes a subsequent pop.
	mut b := unsafe { a[..] }
	ptr := &a
	unsafe { a.offset = 0 }
	a.pop()
	assert ptr.len == 4
}
fn empty() {
	mut a := [3, 7]
	// Taking the address does not make the view nonempty.
	mut b := unsafe { a[..0] }
	ptr := &b
	unsafe { b.cap = 0 }
	b.pop_left()
}
fn drain(mut a []int) int {
	if a.len > 0 { a.pop() }
	return 0
}
fn effects() {
	mut a := [3]
	// The right-hand side can change the length before the metadata write.
	mut b := unsafe { a[..] }
	ptr := &a
	unsafe { a.offset = drain(mut a) }
	a.pop()
}'
	for bits in [32, 64] {
		program := generate_partial('metadata_resize.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status != .unknown, result.detail
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description}'
			}
		}
		failures.sort()
		assert failures == ['effects array is not empty: a.pop()',
			'empty array is not empty: b.pop_left()', 'stale assertion: assert ptr.len == 4'], failures.str()
	}
}

fn test_exposed_array_header_keeps_the_written_length() ! {
	config := sequence_solver() or { return }
	source := 'fn shorten(n int) {
	mut a := [3, 7, 11, 13]
	if n <= 0 || n > a.len { return }
	mut b := unsafe { a[..] }
	ptr := &a
	unsafe { a.len = n }
	assert a.len == n && b.len == 4
	_ = a[n - 1]
	a.pop()
	assert a.len == n - 1
}
fn view() {
	mut a := [3, 7, 11, 13]
	mut b := unsafe { a[1..] }
	ptr := &b
	unsafe {
		b.len -= 2
		b.len++
		b.len--
		b.len += 1
	}
	assert b.len == 2 && a.len == 4
	b.pop_left()
	assert b.len == 1
}'
	for bits in [32, 64] {
		program := generate_partial('header_length.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 4
		assert program.obligations.count(it.description.starts_with('length is not negative:')) == 5
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 2
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_exposed_array_length_writes_check_the_new_bounds() ! {
	config := sequence_solver() or { return }
	source := 'fn shortened() {
	mut a := [3, 7, 11]
	mut b := unsafe { a[..] }
	ptr := &a
	unsafe { a.len-- }
	_ = a[2]
}
fn empty() {
	mut a := [3, 7]
	mut b := unsafe { a[1..] }
	ptr := &b
	unsafe { b.len = 0 }
	b.pop_left()
}
fn negative() {
	mut a := [3, 7]
	mut b := unsafe { a[..] }
	ptr := &a
	unsafe { a.len -= 3 }
}
fn stale() {
	mut a := [3, 7]
	mut b := unsafe { a[..] }
	ptr := &a
	unsafe { a.len = 1 }
	assert ptr.len == 2
}
fn observed() {
	mut a := [3, 7]
	ptr := &a
	before := ptr.len
	a.pop()
	assert a.len == 1
	assert ptr.len == before
}'
	for bits in [32, 64] {
		program := generate_partial('header_bounds.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status != .unknown, result.detail
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description}'
			}
		}
		failures.sort()
		assert failures == ['empty array is not empty: b.pop_left()',
			'negative length is not negative: a.len -= 3',
			'observed assertion: assert ptr.len == before', 'shortened element index is in bounds: a[2]',
			'stale assertion: assert ptr.len == 2'], failures.str()
	}
}

fn test_saved_dynamic_array_slices_across_appends() ! {
	config := sequence_solver() or { return }
	source := 'fn full() {
	mut a := [1, 2, 3]
	part := (a[1..])
	a[1] = 7
	a << 4
	a[1] = 9
	assert part.len == 2 && part[0] == 7 && a[1] == 9
}
fn exact_fill() {
	mut a := []int{len: 3, cap: 5, init: 2}
	part := (a[..])
	tail := part[1..]
	a << [4, 5]
	a[1] = 7
	assert tail[0] == 7 && part[1] == 7
	a << 6
	a[1] = 9
	assert tail[0] == 7 && part[1] == 7 && a[1] == 9
}
fn repeated() {
	mut a := []int{len: 3, cap: 5, init: 2}
	part := (a[1..])
	a << 4
	a[1] = 8
	assert part[0] == 8
	a << [5, 6]
	a[1] = 9
	assert part[0] == 8 && a.len == 6
}
fn conditional(flag bool) {
	mut a := [1, 2, 3]
	part := (a[1..])
	if flag { a << [4, 5] }
	a[1] = 9
	assert part[0] == if flag { 2 } else { 9 }
}'
	for bits in [32, 64] {
		program := generate_partial('append_views.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 6
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_saved_dynamic_array_slices_do_not_reuse_stale_capacity() ! {
	config := sequence_solver() or { return }
	source := 'fn popped() {
	mut a := [1, 2, 3]
	a.pop()
	part := (a[..])
	a << 4
	a[1] = 9
	assert part[1] == 2
}
fn changed_cap() {
	mut a := []int{len: 3, cap: 10, init: 2}
	part := (a[1..])
	unsafe { a.cap = 3 }
	a << 4
	a[1] = 9
	assert part[0] == 9
}
fn unknown_count(more []int) {
	if more.len > 2 { return }
	mut a := []int{len: 3, cap: 4, init: 2}
	part := (a[1..])
	a << more
	a[1] = 9
	assert part[0] == 9
}'
	for bits in [32, 64] {
		program := generate_partial('unknown_capacity.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status != .unknown, result.detail
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description.all_before(':')}'
			}
		}
		failures.sort()
		assert failures == ['changed_cap assertion', 'popped assertion', 'unknown_count assertion'], failures.str()
	}
}

fn test_saved_dynamic_array_slices_survive_replacement() ! {
	config := sequence_solver() or { return }
	source := 'struct Point { x int }
fn (a Point) + (b Point) Point { return Point{ x: a.x ^ b.x } }
fn replaced() {
	mut a := [1, 2, 3, 4]
	first := (a[1..])
	a[1] = 6
	a = [first[0], a[1] + 2, 9]
	second := unsafe { a[1..] }
	a[1] = 10
	assert first[0] == 6 && second[0] == 10 && a[0] == 6
	a = []int{len: 2, init: 5}
	a << 11
	assert first[1] == 3 && second[0] == 10 && a[2] == 11
}
fn cloned() {
	mut a := [1, 2, 3, 4]
	part := (a[1..])
	a = a[1..].clone()
	a[0] = 7
	assert part[0] == 2 && a[0] == 7
	next := (a[..])
	a = a.clone()
	a[0] = 8
	assert next[0] == 7 && part[0] == 2 && a[0] == 8
}
fn branch(flag bool) {
	mut a := [1, 2, 3, 4]
	part := (a[1..])
	tail := part[1..]
	if flag { a.pop() }
	a[1] = 8
	a[2] = 9
	assert part[0] == if flag { 2 } else { 8 }
	assert tail[0] == if flag { 3 } else { 9 }
	assert tail[1] == 4
}
fn conditional_copy(flag bool) {
	src := [0, 1, 2, 3]
	mut a := src[1..]
	part := (a[1..])
	if !flag { a = [5, 6] }
	a[1] = 9
	assert part[0] == if flag { 9 } else { 2 }
	assert part[1] == 3 && src[2] == 2
}'
	for bits in [32, 64] {
		program := generate_partial('replacement.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 9
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_scalar_spreads_copy_the_current_elements() ! {
	config := sequence_solver() or { return }
	source := 'fn replaced() {
	mut a := [1, 2, 3, 4]
	part := (a[1..])
	tail := part[1..]
	a[1] = 8
	a = [...part, 6]
	next := (a[1..])
	a[1] = 9
	assert part[0] == 8 && tail[0] == 3 && next[0] == 9
	assert a.len == 4 && a[0] == 8 && a[1] == 9 && a[3] == 6
}
fn independent() {
	mut a := [false, true]
	part := (a[..])
	a = [...a]
	a[0] = true
	assert !part[0] && a[0] && a[1]
}
fn symbolic(xs []int, lo int, n int) {
	if lo < 0 || lo >= xs.len || xs.len > 100 { return }
	part := xs[lo..]
	mut b := [...part, n, 6]
	assert b.len == part.len + 2 && b[0] == xs[lo]
	assert b[part.len] == n && b.last() == 6
	b[part.len] = 7
	assert b[0] == xs[lo] && b[part.len] == 7
}
fn narrow() {
	a := [u8(2), 3]
	x := u8(8)
	mut b := [...a, x]
	b[1] = 7
	assert a[1] == 3 && b[0] == 2 && b[1] == 7 && b[2] == 8
}'
	for bits in [32, 64] {
		program := generate_partial('scalar_spreads.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 7
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_scalar_spreads_check_bounds_and_sharing() ! {
	config := sequence_solver() or { return }
	source := 'fn separate() {
	mut a := [1, 2, 3]
	part := (a[1..])
	a = [...part, 7]
	a[0] = 9
	assert part[0] == a[0]
}
fn empty() {
	a := []int{}
	mut b := [...a]
	b.pop()
}
fn past() {
	a := [2, 3]
	b := [...a, 4]
	_ = b[3]
}
fn growth(a []int) {
	b := [...a, 1]
	assert b.len != a.len
}
fn effect() {
	mut a := [1, 2, 3]
	b := [...a, a.pop()]
	assert b.len == 3
}'
	expected := {
		'separate': 'assertion'
		'empty':    'array is not empty'
		'past':     'element index is in bounds'
		'growth':   'sequence length is in range'
		'effect':   'assertion'
	}
	for bits in [32, 64] {
		program := generate_partial('spread_bounds.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failed := map[string]string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				assert goal.function_name !in failed, goal.description
				failed[goal.function_name] = goal.description.all_before(':')
			} else {
				assert result.status == .proved, result.detail
			}
		}
		assert failed == expected
	}
}

fn test_scalar_spread_with_custom_array_method() ! {
	config := sequence_solver() or { return }
	source := 'type Score = int
fn (a []Score) first() Score { return Score(9) }
fn custom() {
	a := [Score(1)]
	b := [...a]
	assert b.first() == Score(1)
}'
	for bits in [32, 64] {
		program := generate_partial('spread_method.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 1
		for goal in program.obligations {
			result := check(goal, config)!
			if goal.description.starts_with('assertion') {
				assert result.status == .disproved, result.detail
			} else {
				assert result.status == .proved, result.detail
			}
		}
	}
}

fn test_saved_dynamic_array_slices_across_branch_writes_and_pop() ! {
	config := sequence_solver() or { return }
	source := 'fn mixed(flag bool) {
	mut a := [1, 2, 3, 4, 5]
	part := (a[1..])
	tail := part[1..]
	if flag {
		a[1] = 6
	} else {
		a[1] = 7
		a.pop()
	}
	a[2] = 8
	a[3] = 9
	assert part[0] == if flag { 6 } else { 7 }
	assert tail[0] == if flag { 8 } else { 3 }
	assert tail[1] == if flag { 9 } else { 4 }
	assert part[3] == 5
}
fn replaced(flag bool) {
	src := [0, 1, 2, 3, 4]
	mut a := src[1..]
	part := unsafe { a[1..] }
	if flag { a = a.clone() } else { a[1] = 6 }
	a[2] = 7
	assert part[0] == if flag { 2 } else { 6 }
	assert part[1] == if flag { 3 } else { 7 }
	assert part[2] == 4 && src[2] == 2
}
fn second_pop(flag bool) {
	mut a := [1, 2, 3, 4]
	first := (a[1..])
	if flag { a.pop() }
	middle := (a[1..])
	a[1] = 8
	last := a.pop()
	next := (a[1..])
	a[1] = 9
	assert last == if flag { 3 } else { 4 }
	assert first[0] == if flag { 2 } else { 8 }
	assert middle[0] == 8 && next[0] == 9
}
fn first_view(flag bool) {
	mut a := [1, 2, 3]
	if flag { a = [4, 5, 6] }
	part := (a[1..])
	a[1] = 8
	assert part[0] == 8
}'
	for bits in [32, 64] {
		program := generate_partial('joined.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 11
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_array_alias_store_uses_the_declaration_for_dispatch() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (mut a Scores) []= (i int, value int) {}
fn main() {
	mut a := Scores([1, 2, 3])
	part := (a[1..])
	a[1] = 9
	assert a[1] == 9 && part[0] == 9
	mut b := Scores{len: 3, init: 2}
	view := (b[1..])
	mut values := [0, 7]
	b[1] = values.pop()
	assert values.len == 1
	assert b.len == 3 && b[1] == 2 && view[0] == 2
	a = Scores{len: 3, init: 4}
	b = Scores([1, 2, 3])
	a[1] = 8
	b[1] = 8
	assert a[1] == 8 && b[1] == 2
	mut c := Scores([]int{len: 2, init: 4})
	c[1] = 6
	assert c[1] == 6
}'
	for bits in [32, 64] {
		program := generate_partial('stores.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 5
		assert program.obligations.count(it.description.starts_with('array is not empty')) == 1
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_array_alias_store_keeps_custom_effects_and_bounds_checks() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (mut a Scores) []= (i int, value int) {
	if a.len < 4 { a << value }
}
fn direct() {
	mut a := Scores([1, 2, 3])
	a[1] = 9
	assert a.len == 3 && a[1] == 9
}
fn wrapped() {
	mut a := (Scores([1, 2, 3]))
	part := (a[1..])
	a[1] = 9
	assert part[0] == 9
}
fn changed() {
	mut a := Scores{len: 3, init: 2}
	a[1] = 9
	assert a.len == 3
}
fn past() {
	mut a := Scores([1, 2, 3])
	a[3] = 9
}'
	for bits in [32, 64] {
		program := generate_partial('stores.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description.all_before(':')}'
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['changed assertion', 'past element index is in bounds', 'wrapped assertion'], failures.str()
	}
}

fn test_array_alias_setter_evaluates_arguments_without_storage_bounds() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (mut a Scores) []= (i int, x int) {}
fn set(mut a Scores) {
	n := a.len
	a[n] = 9
	assert a.len == n
}
fn main() {
	mut a := Scores{len: 2, init: 7}
	part := (a[1..])
	mut keys := [1, 8]
	mut values := [3, 4]
	a[keys.pop()] = values.pop()
	assert keys.len == 1 && values.len == 1
	assert a.len == 2 && part[0] == 7
	a[a.pop()] = 5
	assert a.len == 1
	a[0] = a.pop()
	a[-1] = 8
	assert a.len == 0
	set(mut a)
}'
	for bits in [32, 64] {
		program := generate_partial('setter.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 5
		assert program.obligations.count(it.description.starts_with('array is not empty')) == 4
		assert program.obligations.count(it.description.starts_with('element index')) == 1
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_array_alias_setter_does_not_hide_operand_or_assertion_failures() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (mut a Scores) []= (i int, x int) {
	if a.len > 0 { a.pop() }
}
fn changed() {
	mut a := Scores{len: 2, init: 7}
	a[6] = 9
	assert a.len == 2
}
fn key() {
	mut a := Scores{}
	mut keys := []int{}
	a[keys.pop()] = 8
}
fn value() {
	mut a := Scores{}
	values := [1]
	a[6] = values[1]
}
fn wrapped() {
	mut a := (Scores([7, 7]))
	a[6] = 9
	assert a.len == 2
}
fn direct() {
	mut a := Scores([7, 7])
	a[6] = 9
}'
	for bits in [32, 64] {
		program := generate_partial('setter.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description}'
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['changed assertion: assert a.len == 2',
			'direct element index is in bounds: a[6]', 'key array is not empty: keys.pop()',
			'value element index is in bounds: values[1]', 'wrapped assertion: assert a.len == 2',
			'wrapped element index is in bounds: a[6]'], failures.str()
	}
}

fn test_array_alias_compound_assignment_dispatch_and_operands() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (a Scores) [] (i int) int { return i }
fn (mut a Scores) []= (i int, x int) {}
fn set(mut a Scores) {
	n := a.len
	a[8] += 1
	assert a.len == n
}
fn main() {
	mut a := Scores{len: 2, init: 7}
	mut keys := [0, 6]
	mut values := [1, 2]
	a[keys.pop()] += values.pop()
	assert keys.len == 1 && values.len == 1
	assert a.last() == 7 && a[1] == 1
	a[-1] = 9
	assert a.len == 2 && a.first() == 7
	set(mut a)
	mut b := Scores([7, 7])
	b[1] += 5
	assert b.last() == 12
}'
	for bits in [32, 64] {
		program := generate_partial('compound.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 5
		assert program.obligations.count(it.description.starts_with('addition does not overflow')) == 3
		assert program.obligations.count(it.description.starts_with('element index')) == 1
		assert program.obligations.count(it.description == 'array is not empty: keys.pop()') == 1
		assert program.obligations.count(it.description == 'array is not empty: values.pop()') == 1
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_array_alias_compound_assignment_checks_arithmetic_and_effects() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (a Scores) [] (i int) int { return i }
fn (mut a Scores) []= (i int, x int) {}
fn overflow(mut a Scores, i int) {
	a[i] += 1
}
fn value() {
	mut a := Scores{}
	mut values := []int{}
	a[6] += values.pop()
}
fn direct() {
	mut a := Scores([7, 7])
	a[2] += 3
}
type Points = []int
fn (a Points) [] (i int) int { return a.len }
fn (mut a Points) []= (i int, x int) {
	if a.len > 0 { a.pop() }
}
fn changed() {
	mut a := Points{len: 2, init: 7}
	a[6] += 1
	assert a.len == 2
}
fn key_first(x int) {
	mut a := Points{len: 2, init: 7}
	a[a.pop()] *= x
}
fn either_order(x int) {
	mut a := Points{len: 2, init: x}
	a[6] *= a.pop()
}'
	for bits in [32, 64] {
		program := generate_partial('compound.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('multiplication does not overflow')) == 2
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description.all_before(':')}'
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['changed assertion', 'direct element index is in bounds',
			'either_order multiplication does not overflow', 'overflow addition does not overflow',
			'value array is not empty'], failures.str()
	}
}

fn test_array_alias_compound_assignment_requires_a_known_pure_getter() ! {
	source := 'type Scores = []int
fn (mut a Scores) [] (i int) int {
	if a.len > 0 { a.pop() }
	return i
}
fn (mut a Scores) []= (i int, x int) {}
fn changed() {
	mut a := Scores{len: 2, init: 7}
	a[1] += 3
	assert a.len == 2
}
fn wrapped() {
	mut a := (Scores([7, 7]))
	a[1] += 3
	assert a.last() == 10
}'
	program := generate_partial('compound.v', source, 64)!
	assert program.skipped.map(it.function_name).sorted() == ['changed', 'wrapped'], program.skipped.str()
	assert program.obligations.all(!it.description.starts_with('assertion'))
}

fn test_array_alias_getter_uses_the_declaration_and_evaluates_the_key_once() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (a Scores) [] (i int) int { return i }
fn check(a Scores) {
	assert a[6] == 6
}
fn main() {
	mut a := Scores{len: 2, init: 7}
	mut keys := [0, 4]
	x := (a)[keys.pop()]
	assert x == 4 && keys.len == 1
	assert a.first() == 7 && a.last() == 7
	last := a.pop()
	assert last == 7
	a = Scores([7, 7])
	assert a[1] == 1
	check(a)
	b := Scores([7, 7])
	assert b[1] == 7
}'
	for bits in [32, 64] {
		program := generate_partial('getter.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 6
		assert program.obligations.count(it.description.starts_with('element index')) == 1
		assert program.obligations.count(it.description == 'array is not empty: keys.pop()') == 1
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_array_alias_getters_do_not_assume_storage_bounds_or_contents() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (a Scores) [] (i int) int { return 111 }
fn (mut a Scores) []= (i int, value int) {}
fn wrong() {
	a := Scores{len: 3, init: 2}
	assert a[1] == 2
}
fn outside() {
	a := Scores{}
	assert a[6] != 111
}
fn after_set() {
	mut a := Scores{len: 3, init: 2}
	a[1] = 9
	assert a[1] == 111
}
fn wrapped() {
	a := (Scores([1, 2]))
	assert a[6] == 2
}
fn past() {
	a := Scores([1, 2])
	_ = a[2]
}'
	for bits in [32, 64] {
		program := generate_partial('getter.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 4
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description.all_before(':')}'
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['outside assertion', 'past element index is in bounds', 'wrapped assertion',
			'wrapped element index is in bounds', 'wrong assertion'], failures.str()
	}
}

fn test_array_getters_with_effects_and_aliased_elements() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (mut a Scores) [] (i int) int {
	if a.len > 0 { a.pop() }
	return 111
}
type Score = int
fn (a []Score) [] (i int) int { return 111 }
fn changed() {
	mut a := Scores{len: 3, init: 2}
	_ = a[1]
	assert a.len == 3
}
fn copied() {
	mut a := Scores{len: 3, init: 2}
	old := a
	_ = a[1]
	assert old.len == 3
	assert old.len == a.len
}
fn elements() {
	a := [Score(1), Score(2)]
	assert a[1] == 2
}'
	for bits in [32, 64] {
		program := generate_partial('getter.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 4
		for goal in program.obligations {
			result := check(goal, config)!
			if goal.description.starts_with('assertion') && !goal.description.ends_with('old.len == 3') {
				assert result.status == .disproved, result.detail
			} else {
				assert result.status == .proved, result.detail
			}
		}
	}
}

fn test_array_getter_with_buffer_result_requires_sharing_analysis() ! {
	source := 'type Scores = []int
fn (a Scores) [] (i int) []int { return [i] }
fn main() {
	a := Scores{len: 2, init: 7}
	_ = a[0]
}'
	program := generate_partial('getter.v', source, 64)!
	assert program.skipped.len == 1, program.skipped.str()
	assert program.skipped[0].function_name == 'main'
	assert program.skipped[0].reason.contains('cannot be abstracted'), program.skipped[0].reason
}

fn test_empty_alias_setter_does_not_expose_elements_through_a_custom_getter() ! {
	config := sequence_solver() or { return }
	source := 'type Scores = []int
fn (a Scores) [] (i int) int { return 111 }
fn (mut a Scores) []= (i int, value int) {}
fn main() {
	mut a := Scores{len: 3, init: 2}
	a[1] = 9
	if a.len > 1 {
		assert a[1] == 2
	}
}'
	for bits in [32, 64] {
		program := generate_partial('getter.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 1
		for goal in program.obligations {
			result := check(goal, config)!
			if goal.description.starts_with('assertion') {
				assert result.status == .disproved, result.detail
			} else {
				assert result.status == .proved, result.detail
			}
		}
	}
}

fn test_array_element_alias_setter_invalidates_slices() ! {
	config := sequence_solver() or { return }
	source := 'type Score = int
fn (mut a []Score) []= (i int, value Score) {}
fn scores() {
	mut a := [Score(1), Score(2), Score(3)]
	part := (a[1..])
	a[1] = Score(9)
	assert part[0] == Score(9)
}
fn flags() {
	mut a := [false, false]
	part := (a[1..])
	a[1] = true
	assert part[0]
}'
	for bits in [32, 64] {
		program := generate_partial('setters.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 2
		for goal in program.obligations {
			result := check(goal, config)!
			if goal.function_name == 'scores' && goal.description.starts_with('assertion') {
				assert result.status == .disproved, result.detail
			} else {
				assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
			}
		}
	}
}

fn test_saved_dynamic_array_slices_check_bounds_and_sharing() ! {
	config := sequence_solver() or { return }
	source := 'fn wrong() {
	a := [1, 2, 3]
	part := a[1..]
	assert part[0] == 1
}
fn past() {
	a := [1, 2, 3]
	part := a[1..2]
	_ = part[1]
}
fn shortened() {
	mut a := [1, 2, 3]
	part := a[..]
	a.pop()
	_ = a[part.len - 1]
}
fn changed() {
	mut a := [1, 2, 3]
	part := a[1..]
	a[1] = 9
	assert part[0] == 2
}
fn nested() {
	mut a := [1, 2, 3]
	b := a[1..]
	c := b[1..]
	a[2] = 9
	assert c[0] == 9
}
fn appended() {
	mut a := [1, 2, 3]
	part := a[..]
	a.pop()
	a << 4
	assert part[2] == 3
}
fn independent() {
	mut a := [1, 2, 3]
	mut part := a[1..]
	part[0] = 8
	assert a[1] == 8
}
fn wrapped() {
	mut a := [1, 2, 3]
	part := (a[1..])
	a[1] = 9
	assert part[0] == 2
}
fn grew() {
	mut a := [1, 2, 3]
	part := (a[1..])
	a << 4
	a[1] = 9
	assert part[0] == 9
}
fn spare() {
	mut a := []int{len: 3, cap: 10, init: 2}
	part := (a[1..])
	a << 4
	a[1] = 9
	assert part[0] == 2
}
type Scores = []int
fn (mut a Scores) []= (i int, value int) {}
fn custom_setter() {
	mut a := Scores{len: 3, init: 2}
	part := (a[1..])
	a[1] = 9
	assert part[0] == 9
}
fn conditional_pop(flag bool) {
	mut a := [1, 2, 3]
	part := (a[1..])
	old := part[0]
	if flag { a.pop() }
	a[1] = 9
	assert part[0] == old
}
fn later_pop(flag bool) {
	mut a := [1, 2, 3, 4]
	part := (a[1..])
	if flag { a.pop() }
	a.pop()
	a[1] = 9
	assert part[0] == 9
}
fn flags_after_join(flag bool) {
	mut a := [1, 2, 3, 4]
	part := (a[1..])
	if flag { a.pop() }
	unsafe { a.flags.clear(.managed) }
	a.pop()
	a[1] = 9
	assert part[0] == 2
}
fn mixed_write(flag bool) {
	mut a := [1, 2, 3, 4]
	part := (a[1..])
	if flag { a[1] = 6 } else { a.pop() }
	a[2] = 9
	assert part[0] == 6
}
fn changing_index(mut a []int) int {
	if a.len > 1 { a[1] = 8 }
	return 1
}
fn changed_during_copy() {
	mut a := [1, 2, 3]
	part := (a[1..])
	a = a[changing_index(mut a)..].clone()
	assert part[0] == 2
}
fn changed_during_literal() {
	mut a := [1, 2, 3]
	part := (a[1..])
	a = [changing_index(mut a)]
	assert part[0] == 2
}
fn new_view() {
	mut a := [1, 2, 3]
	first := (a[..])
	a.pop()
	second := (a[..])
	a[0] = 9
	assert second[0] == first[0]
}
fn unmanaged() {
	mut a := [1, 2, 3]
	part := (a[..])
	old := part[0]
	unsafe { a.flags.clear(.managed) }
	a.pop()
	a[0] = 9
	assert part[0] == old
}
fn assigned_flags() {
	mut a := [1, 2, 3]
	unsafe { a.flags = .noshrink }
	part := (a[..])
	old := part[0]
	a.pop()
	a[0] = 9
	assert part[0] == old
}
fn changed_stride() {
	mut a := [u8(1), 2, 3, 4]
	unsafe { a.element_size = 2 }
	part := (a[1..2])
	assert part[0] == 2
}
fn touch(mut a []int) []int {
	if a.len > 1 { a[1] = 9 }
	return [0]
}
fn hidden_call() {
	mut a := [1, 2, 3]
	part := (a[1..])
	old := part[0]
	mut dst := [0]
	dst[0] = touch(mut a).len + 0
	assert part[0] == old
}
fn hidden_source() {
	mut a := [1, 2, 3]
	b := ((unsafe { a })[..])
	part := b[1..]
	old := part[0]
	a[1] = 9
	assert part[0] == old
}
fn shared_copy() {
	a := [1, 2, 3]
	mut b := a[..]
	part := (b[1..])
	old := part[0]
	b[1] = 9
	assert part[0] == old
}
fn rebound() {
	mut a := [1, 2, 3]
	b := a[..]
	part := b[1..]
	a = unsafe { b }
	a[1] = 9
	assert part[0] == 2
}
fn shared_block() {
	mut a := [1, 2, 3]
	unsafe {
		part := a[1..]
		a[1] = 9
		assert part[0] == 2
	}
}
fn shared_value() {
	mut a := [1, 2, 3]
	x := unsafe {
		part := a[1..]
		a[1] = 9
		part[0]
	}
	assert x == 2
}
fn shared_branch(flag bool) {
	mut a := [1, 2, 3]
	x := if flag {
		unsafe {
			part := a[1..]
			a[1] = 9
			part[0]
		}
	} else { 2 }
	assert x == 2
}
fn consume(n int) int { return n }
fn shared_argument(flag bool) {
	mut a := [1, 2]
	_ = consume(unsafe {
		(if flag {
			part := a[..]
			a[0] = 7
			assert part[0] == 1
			2
		} else { 3 }) + 1
	})
}'
	for bits in [32, 64] {
		program := generate_partial('views.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.description.all_before(':')}'
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['assigned_flags assertion', 'changed_during_copy assertion',
			'changed_during_copy slice bound is not negative',
			'changed_during_copy slice bounds are in range',
			'changed_during_copy value does not depend on the evaluation order',
			'changed_during_copy value does not depend on the evaluation order',
			'changed_during_literal assertion', 'changed_stride assertion', 'conditional_pop assertion',
			'custom_setter assertion', 'flags_after_join assertion', 'grew assertion',
			'hidden_call assertion', 'hidden_source assertion', 'independent assertion',
			'later_pop assertion', 'mixed_write assertion', 'nested assertion', 'new_view assertion',
			'past element index is in bounds', 'rebound assertion', 'shared_argument assertion',
			'shared_block assertion', 'shared_branch assertion', 'shared_copy assertion',
			'shared_value assertion', 'shortened element index is in bounds', 'spare assertion',
			'unmanaged assertion', 'wrapped assertion', 'wrong assertion'], failures.str()
	}
}

fn test_fixed_array_slices_keep_independent_elements() ! {
	config := sequence_solver() or { return }
	source := 'pub fn symbolic(a [1000]u8, lo int, hi int, i int) {
	if lo < 0 || hi < lo || hi > a.len || i < 0 || i >= hi - lo { return }
	part := a[lo..hi]
	assert part[i] == a[lo + i]
}
pub fn independent(flag bool) {
	mut a := [10, 20, 30, 40]!
	mut part := a[1..3]
	a[1] = 0
	if flag { part[1] = 7 }
	assert part[0] == 20
	assert part[1] == if flag { 7 } else { 30 }
	assert a[2] == 30
	part << 50
	assert part[0] == 20
	assert part[2] == 50
}
pub fn copied(a [4]int) {
	part := a[1..]
	mut dest := [0]
	dest << part
	assert dest[1] == a[1]
	assert dest[3] == a[3]
}
pub fn iterated(a [6]bool) {
	part := a[1..4]
	for i, x in part { assert x == a[i + 1] }
}'
	for bits in [32, 64] {
		program := generate_partial('fixed_slices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['symbolic', 'independent', 'copied', 'iterated'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_fixed_array_slice_counterexamples() ! {
	config := sequence_solver() or { return }
	source := 'pub fn wrong(a [4]int) {
	part := a[1..3]
	assert part[0] == a[0]
}
pub fn changed() {
	mut a := [1, 2, 3]!
	part := a[1..]
	a[1] = 9
	assert part[0] == a[1]
}
pub fn overwritten() {
	a := [1, 2, 3]!
	mut part := a[..]
	part[1] = 9
	assert part[1] == 2
}
pub fn past(a [4]u8) {
	part := a[1..3]
	_ = part[2]
}'
	for bits in [32, 64] {
		program := generate_partial('fixed_slices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := if goal.function_name == 'past' {
					'element index is in bounds'
				} else {
					'assertion:'
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['changed', 'overwritten', 'past', 'wrong']
	}
}

fn test_struct_array_loops_keep_elements() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
struct Entry {
	item Item
	name string
	data [2]int
}
fn entries(a Entry, b Entry) {
	items := [a, b]
	for i, entry in items {
		assert entry.item.x == items[i].item.x
		assert entry.name == items[i].name
		assert entry.data[1] == items[i].data[1]
	}
}
fn fixed(a Item, b Item) {
	items := [a, b, a]!
	for i, item in items[1..] {
		assert item == items[i + 1]
	}
}
fn suffix(a Item, b Item, start int) {
	items := [a, b]
	if start < 0 || start > items.len { return }
	for i, item in items[start..] {
		assert item == items[start + i]
	}
}
fn capture() {
	mut a := Item{1}
	mut sum := 0
	for i, item in [a, Item{0}, a] {
		if i == 0 { a.x = 9 }
		if item.x == 0 { continue }
		sum += 6 / item.x
	}
	assert sum == 12
	for i, item in [Item{1}, Item{2}]! {
		assert item.x == i + 1
	}
}'
	for bits in [32, 64] {
		program := generate_partial('struct_loops.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['entries', 'fixed', 'suffix', 'capture'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${bits}: ${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_struct_array_loops_reject_stale_values_and_unsafe_reads() ! {
	config := sequence_solver() or { return }
	source := 'struct Item {
mut:
	x int
}
fn escaped() {
	items := [Item{1}, Item{2}]
	for i, item in items {
		if i == 0 {
			mut alias := unsafe { items }
			alias[1] = Item{3}
		}
		if i == 1 { assert item.x == 2 }
	}
}
fn shared() {
	items := [Item{1}, Item{2}]
	for i, item in items[..] {
		if i == 0 {
			mut alias := unsafe { items }
			alias[1].x = 3
		}
		if i == 1 { assert item.x == 2 }
	}
}
fn zero() {
	items := [Item{1}, Item{0}]!
	for item in items { _ = 6 / item.x }
}
fn bounds(i int) {
	items := [Item{1}, Item{2}]
	for item in items[i..] { assert item.x > 0 }
}'
	for bits in [32, 64] {
		program := generate_partial('struct_loop_errors.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved { failures << goal.function_name }
		}
		failures.sort()
		assert failures == ['bounds', 'bounds', 'escaped', 'shared', 'zero'], failures.str()
	}
}

fn test_array_slice_loops_read_from_the_captured_offset() ! {
	config := sequence_solver() or { return }
	source := 'pub fn dynamic(a []int, lo int, hi int) {
	if lo < 0 || lo > hi || hi > a.len { return }
	for i, x in a[lo..hi] { assert x == a[lo + i] }
}
pub fn tail(a []u8) {
	if a.len < 1 { return }
	for i, x in a[1..] { assert x == a[i + 1] }
}
pub fn captured(a []int) {
	if a.len < 3 { return }
	mut lo := 1
	for i, x in a[lo..3] {
		lo = 0
		assert x == a[i + 1]
	}
}
pub fn copied() {
	mut a := [1, 2, 3]!
	for i, x in a[1..] {
		a[2] = 9
		assert x == i + 2
	}
}
pub fn nested(a []bool) {
	if a.len < 5 { return }
	for i, x in a[1..3] {
		for j, y in a[3..5] {
			assert y == a[j + 3]
		}
		assert x == a[i + 1]
	}
}
pub fn set(mut a []int, lo int, hi int) {
	if lo < 0 || lo > hi || hi > a.len { return }
	for i, _ in a[lo..hi] { a[lo + i] = 0 }
}'
	for bits in [32, 64] {
		program := generate_partial('array_slice_loops.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['dynamic', 'tail', 'captured', 'copied', 'nested'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		assert program.obligations.any(it.function_name == 'set'
			&& it.description.starts_with('element index is in bounds'))
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_array_slice_loops_reject_stale_elements_and_invalid_indices() ! {
	config := sequence_solver() or { return }
	source := 'pub fn alias_change() {
	mut a := [1, 2, 3]
	for i, x in a[1..] {
		a[2] = 9
		if i == 1 { assert x == 3 }
	}
}
pub fn wrong_offset(a []int) {
	if a.len < 3 { return }
	for i, x in a[1..3] {
		if i == 1 { assert x == a[1] }
	}
}
pub fn short(a []int) {
	for _ in a[..1] {}
}
pub fn past(a []int, lo int, hi int) {
	if lo < 0 || lo > hi || hi > a.len { return }
	for i, _ in a[lo..hi] { _ = a[lo + i + 1] }
}'
	for bits in [32, 64] {
		program := generate_partial('array_slice_loops.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := match goal.function_name {
					'short' { 'slice bounds are in range' }
					'past' { 'element index is in bounds' }
					else { 'assertion:' }
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['alias_change', 'past', 'short', 'wrong_offset']
	}
}

fn test_string_literal_and_slice_loop_bytes() ! {
	config := sequence_solver() or { return }
	source := "pub fn shifted(s string) {
	if s.len < 1 { return }
	for i, c in s[1..] { assert c == s[i + 1] }
}
pub fn dynamic(s string, lo int, hi int) {
	if lo < 0 || lo > hi || hi > s.len { return }
	for i, c in s[lo..hi] { assert c == s[lo + i] }
}
pub fn nested(s string) {
	if s.len < 5 { return }
	for i, c in s[1..5][1..3] { assert c == s[i + 2] }
}
pub fn replace() {
	mut s := 'abc'
	mut sum := 0
	for i, c in s[1..] {
		sum += int(c)
		if i == 0 { s = 'xyz' }
	}
	assert sum == 197
}
pub fn bytes() {
	mut sum := 0
	for i, c in 'aé' {
		if i == 0 { continue }
		sum += int(c)
	}
	assert sum == 364
	for c in 'x\\x00ab'[1..] {
		assert c == 0
		break
	}
	for _ in '' { assert false }
}"
	for bits in [32, 64] {
		program := generate_partial('string_loops.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		for name in ['shifted', 'dynamic', 'nested', 'replace', 'bytes'] {
			assert program.obligations.any(it.function_name == name
				&& it.description.starts_with('assertion:')), name
		}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_string_loop_counterexamples_and_bounds() ! {
	config := sequence_solver() or { return }
	source := "pub fn offset(s string) {
	if s.len < 3 { return }
	for i, c in s[1..3] {
		if i == 1 { assert c == s[1] }
	}
}
pub fn unchecked(s string) {
	for _ in s[..1] {}
}
pub fn past(s string, lo int, hi int) {
	if lo < 0 || lo > hi || hi > s.len { return }
	for i, _ in s[lo..hi] { _ = s[lo + i + 1] }
}
pub fn literal() {
	for i, c in 'é' { if i == 1 { assert c == 195 } }
}
pub fn replaced() {
	mut s := 'abc'
	for i, c in s[1..3] {
		s = 'xyz'
		if i == 1 { assert c == s[i + 1] }
	}
}"
	for bits in [32, 64] {
		program := generate_partial('string_loops.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			if result.status == .disproved {
				expected := match goal.function_name {
					'unchecked' { 'slice bounds are in range' }
					'past' { 'element index is in bounds' }
					else { 'assertion:' }
				}
				assert goal.description.starts_with(expected), goal.description
				failures << goal.function_name
			} else {
				assert result.status == .proved, result.detail
			}
		}
		failures.sort()
		assert failures == ['literal', 'offset', 'past', 'replaced', 'unchecked']
	}
}

fn test_string_slices_keep_known_lengths_for_comparisons() ! {
	config := sequence_solver() or { return }
	source := "pub fn ordered(a string, b string) bool
	requires a.len >= 5 && b.len >= 5 && a[1] == b[1] && a[2] < b[2]
	ensures result
{
	return a[1..5] < b[1..5]
}
pub fn nested(a string, b string) {
	if a.len >= 5 && b.len >= 5 && a[2] != b[2] {
		x := a[..5]
		y := b[..5]
		assert x[1..] != y[1..]
	}
}
pub fn chain(a string, b string, p string, q string) {
	if a.len >= 4 && b.len >= 4 {
		x := a[..4]
		y := b[..4]
		if p <= x && x < y && y <= q { assert p < q }
		if p == x && x != y && y == q { assert p != q }
		if p <= x && x < 'abaz' && 'abaz' <= q { assert p < q }
	}
}
pub fn edges() {
	assert 'xaabz'[1..] < 'xabaz'[1..]
	assert 'aabz'[..] < 'abaz'[..]
	assert 'abc'[2..2] == 'def'[..0]
	assert 'abca'[..3] == 'abcb'[..3]
}"
	for bits in [32, 64] {
		program := generate_partial('slices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion')).len == 8
		assert program.obligations.any(it.description.starts_with('postcondition'))
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_string_slice_comparisons_preserve_counterexamples_and_bounds() ! {
	config := sequence_solver() or { return }
	source := "pub fn unchecked(a string) {
	_ = a[..4]
}
pub fn earlier(a string, b string) {
	if a.len >= 4 && b.len >= 4 && a[1] < b[1] {
		assert a[..4] < b[..4]
	}
}
pub fn dynamic(s string, i int) {
	if s.len > 2 && i > 0 && i <= s.len { assert s[..i] == s[..] }
}
pub fn outside() {
	assert 'abca'[..3] != 'abcb'[..3]
}"
	for bits in [32, 64] {
		program := generate_partial('slices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.description.starts_with('assertion')
			|| (it.function_name == 'unchecked' && it.description.starts_with('slice bounds are in range')))
		assert goals.len == 4
		for goal in goals {
			result := check(goal, config)!
			assert result.status == .disproved, '${goal.description}: ${result.detail}'
			if goal.function_name == 'outside' {
				assert result.detail.contains('= false (bool)'), result.detail
			}
		}
	}
}

fn test_symbolic_string_comparisons() ! {
	config := sequence_solver() or { return }
	source := 'pub fn choose(c bool, x string, y string) {
	alias := x
	assert x == alias
	assert !(alias != x)
	n, s := if c { 1, x } else { 2, y }
	assert n != 1 || s == x
	assert n != 2 || s == y
}
pub fn split(s string, i int) {
	if i < 0 || i > s.len || s.len > 4096 { return }
	assert s[..i] + s[i..] == s
}
pub fn edges(a string, b string) {
	if a.len != b.len { return }
	if a.len == 0 {
		assert a == b
		return
	}
	if a[0] != b[0] { assert a != b }
	if a[a.len - 1] != b[b.len - 1] { assert a != b }
}'
	for bits in [32, 64] {
		program := generate_partial('strings.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion')).len == 8
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.description
		}
	}
}

fn test_symbolic_string_equality_is_an_equivalence_relation() ! {
	config := sequence_solver() or { return }
	source := 'pub fn repeat(a string, b string) {
	defer { if a == b { assert b == a } }
	if a != b { assert b != a }
	assert (a == b) != (b != a)
}
pub fn chain(a string, b string, c string, d string) {
	same := d == a
	if a == b && b == c && c == d { assert same }
	if a == b && c != b { assert a != c }
}
pub fn impossible(a string, b string, c string) bool
	requires a == b && b == c && a != c
{
	return true
}'
	for bits in [32, 64] {
		program := generate_partial('classes.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion')).len == 5
		assert program.obligations.filter(it.kind == .precondition_satisfiable).len == 1
		for goal in program.obligations {
			assert goal.query().contains('(set-logic QF_AUFBV)')
			result := check(goal, config)!
			expected := if goal.kind == .precondition_satisfiable {
				Status.disproved
			} else {
				Status.proved
			}
			assert result.status == expected, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_string_equality_chains_include_exact_comparisons() ! {
	config := sequence_solver() or { return }
	source := "pub fn equal(a string, b string, c string) {
	if a == b && b == c && c == 'abc' { assert a == 'a\\x62c' }
	if 'abc' != a && a == b { assert b != 'abc' }
}
pub fn distinct(a string, b string) {
	if a == 'abc' && b == 'axc' { assert a != b }
}
pub fn selected(a string, b string, flag bool) {
	x := if flag { 'abc' } else { 'axc' }
	if a == x && b == a { assert x == b }
}"
	for bits in [32, 64] {
		program := generate_partial('mixed.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion')).len == 4
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_literal_equality_classes_preserve_counterexamples() ! {
	config := sequence_solver() or { return }
	source := "pub fn escaped(a string, b string) {
	if a == 'abc' && b == 'a\\x62c' { assert a != b }
}
pub fn unrelated(a string, b string) {
	if a != 'abc' && b != 'abc' { assert a == b }
}
pub fn wrong(a string, b string) {
	if a == b && b == 'abc' { assert a == 'axc' }
}"
	for bits in [32, 64] {
		program := generate_partial('mixed.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 3
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .disproved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_symbolic_string_inequality_is_not_transitive() ! {
	config := sequence_solver() or { return }
	source := 'pub fn separate(a string, b string, c string) {
	if a != b && b != c { assert a != c }
}
pub fn changed(a string, b string, c string) {
	mut x := a
	if x == b {
		x = c
		assert x == b
	}
}'
	for bits in [32, 64] {
		program := generate_partial('classes.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 2
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .disproved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_string_equality_at_observed_indices_in_either_order() ! {
	config := sequence_solver() or { return }
	source := 'pub fn check(a string, b string, i int) {
	if i < 0 || i >= a.len || i >= b.len { return }
	defer {
		if a == b { assert a[i + 0] == b[i] }
	}
	if a[i] != b[i] { assert b != a }
}
pub fn same(a string, b string, i int) {
	x := a[..]
	if x != b || i < 0 || i >= b.len { return }
	assert x[i] == b[i]
}'
	for bits in [32, 64] {
		program := generate_partial('observed.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.filter(it.description.starts_with('assertion')).len == 3
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_string_equality_only_links_matching_in_bounds_bytes() ! {
	config := sequence_solver() or { return }
	// Even a read translated on an unreachable path must respect the slice end.
	source := "pub fn end() {
	a := 'abc'[..1]
	b := 'axc'[..1]
	if a.len > 1 { _ = a[1] }
	assert a != b
}
pub fn positions(a string, b string) {
	if a.len == 4 && a == b { assert a[1] == b[2] }
}
pub fn replaced(a string, b string, c string) {
	mut x := a
	if x == b && b.len == 4 && c.len == 4 {
		x = c
		assert x[1] == b[1]
	}
}"
	for bits in [32, 64] {
		program := generate_partial('observed.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.description.starts_with('assertion'))
		assert goals.len == 3
		for goal in goals {
			result := check(goal, config)!
			assert result.status == .disproved, '${goal.description}: ${result.detail}'
		}
	}
}

fn test_long_string_literals_compare_decoded_bytes() ! {
	config := sequence_solver() or { return }
	part := 'a'.repeat(128)
	source := "pub fn literals() {
		a := '${part}a${part}'
		b := '${part}\\x61${part}'
		c := '${part}b${part}'
		assert a == b
		assert a != c
		assert a == c
	}"
	program := generate_partial('strings.v', source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.len == 3
	for i, goal in program.obligations {
		expected := if i == 2 { Status.disproved } else { Status.proved }
		assert check(goal, config)!.status == expected, goal.description
	}
}

fn test_symbolic_string_comparisons_can_differ_at_independent_positions() ! {
	config := sequence_solver() or { return }
	// The second example needs distinct indices for the two mismatches.
	source := "pub fn middle(a string, b string) {
	if a.len == 3 && b.len == 3 && a[0] == b[0] && a[2] == b[2] {
		assert a == b
	}
}
pub fn independent() {
	a := 'abcd'[..]
	b := 'axcd'[..]
	c := 'abyd'[..]
	if a != b { assert a == c }
}"
	for bits in [32, 64] {
		program := generate_partial('strings.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.description.starts_with('assertion'))
		assert goals.len == 2
		for goal in goals {
			assert goal.query().contains('(set-logic QF_AUFBV)')
			result := check(goal, config)!
			assert result.status == .disproved, goal.description
			assert result.detail.contains('= false (bool)'), result.detail
		}
	}
}

fn test_constant_tables_are_checked_without_assuming_unknown_contents() ! {
	config := sequence_solver() or { return }
	program := generate_partial('table.v', 'const table = [u8(10), 20, 30]!
		const mask = u64(0xff)
		const stored_byte = ~u8(0)
		fn table_value(index u8) u8 {
			if index < 3 { assert table[index] >= 10; return table[index] }
			return 0
		}
		fn mask_value(value u64) u64 { return value & mask }
		fn builtin_limits() { assert max_u64 > u64(9223372036854775807); assert stored_byte == u8(255) }', 64)!
	assert program.skipped.len == 0, '${program.skipped}'
	assert program.functions == 3
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved, obligation.description
	}
}

fn test_mutable_aliases_promoted_constants_fail_closed() ! {
	cases := [
		'const value = u16(1) | u16(2)\nfn f(){assert value < 0}',
	]
	for source in cases {
		program := generate_partial('unsupported_container.v', source, 64) or { continue }
		assert program.skipped.len > 0, source
	}
	// An alias of an array sees its writes.
	config := sequence_solver() or { return }
	program := generate_partial('aliases.v', 'fn f() { mut values := [1, 2]; alias := values; values[0] = 0; assert alias[0] == 1 }',
		64)!
	assert program.skipped.len == 0, program.skipped.str()
	last := program.obligations.filter(it.description.starts_with('assertion'))
	assert last.len == 1
	assert check(last[0], config)!.status != .proved
}

fn test_cvc5_accepts_array_queries_and_scalar_element_observations() ! {
	solver_name := os.getenv_opt('CVC5_EXE') or { 'cvc5' }
	executable := os.find_abs_path_of_executable(solver_name) or { return }
	config := SolverConfig{ kind: .cvc5, executable: executable }
	program := generate('array_solver.v', 'fn f(values []u8, index int)
		requires index >= 0 && index < values.len
		{ assert values[index] == values[index] }
		fn literal() { values := [u16(100), 200]; assert values[1] == 200 }', 64)!
	for obligation in program.obligations {
		assert check(obligation, config)!.status == .proved, obligation.description
	}
}

fn test_fixed_array_parameters_have_distinct_symbols_from_scalar_parameters() ! {
	program := generate('fixed_parameters.v', 'fn f(left [2]int, right [2]int, index int)
		requires index >= 0 && index < 2
		{ assert left[index] == left[index]; assert right[index] == right[index] }', 64)!
	query := program.obligations.last().query()
	assert query.contains('(declare-fun p0 () (Array')
	assert query.contains('(declare-fun p1 () (Array')
	assert query.contains('(declare-fun p2 () (_ BitVec 64))')
	mut configurations := []SolverConfig{}
	if config := sequence_solver() { configurations << config }
	cvc5_name := os.getenv_opt('CVC5_EXE') or { 'cvc5' }
	if path := os.find_abs_path_of_executable(cvc5_name) {
		configurations << SolverConfig{ kind: .cvc5, executable: path }
	}
	for config in configurations {
		for obligation in program.obligations {
			assert check(obligation, config)!.status == .proved
		}
	}
}
