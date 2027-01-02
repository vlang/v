module verify

import os

// `a << b` appends one element or every element of `b`, by their types.

fn appends_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{
		kind:       kind
		executable: solver
		timeout_ms: 10000
	}
}

fn append_statuses(source string, config SolverConfig) ![]Status {
	program := generate_partial('appends.v', source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	mut statuses := []Status{}
	for goal in program.obligations.filter(it.description.starts_with('assertion')) {
		statuses << check(goal, config)!.status
	}
	return statuses
}

fn test_appending_an_array_appends_its_elements() ! {
	config := appends_config() or { return }
	assert append_statuses('fn known() {
	mut a := [1, 2]
	a << [3, 4]
	assert a.len == 4
	assert a[1] == 2
	assert a[2] == 3
	assert a[3] == 3
}
fn unknown(b []int) {
	mut a := [1]
	if b.len < 100 {
		a << b
		assert a.len == b.len + 1
		assert a.len == 2
	}
}
fn variadic(xs ...string) {
	mut a := []string{}
	a << xs
	assert a.len == xs.len
	assert a.len == 1
}
fn itself() {
	mut a := [1, 2]
	a << a
	assert a.len == 4
	assert a[2] == 1
}
fn texts() {
	mut a := []string{}
	a << ["x", "y"]
	assert a.len == 2
	a << "z"
	assert a.len == 3
	assert a.len == 2
}
fn nested(b [][]int) {
	mut a := [][]int{}
	a << [1, 2]
	assert a.len == 1
	if b.len == 3 {
		a << b
		assert a.len == 4
		assert a.len == 2
	}
}
', config)! == [Status.proved, .proved, .proved, .disproved, .proved, .disproved, .proved, .disproved,
		.proved, .proved, .proved, .proved, .disproved, .proved, .proved, .disproved]
}

fn test_append_keeps_the_length_of_an_exposed_local_array() ! {
	config := appends_config() or { return }
	source := 'fn owner() {
	mut a := [3, 7]
	mut b := unsafe { a[..] }
	ptr := &a
	a << 11
	a << [13, 17]
	assert a.len == 5 && b.len == 2
	_ = a[4]
}
fn view() {
	mut a := [3, 7, 11]
	mut b := unsafe { a[1..] }
	ptr := &b
	b << 13
	b.pop_left()
	assert b.len == 2 && a.len == 3
}
fn bulk(n int) {
	if n < 0 || n > 3 { return }
	mut a := [3, 7, 11]
	mut b := unsafe { a[..n] }
	ptr := &a
	a << b
	assert a.len == 3 + n && b.len == n
}'
	for bits in [32, 64] {
		program := generate_partial('exposed_append.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 3
		assert program.obligations.count(it.description.starts_with('sequence length is in range:')) == 4
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_appending_decimal_literals_uses_the_f32_destination_width() ! {
	config := appends_config() or { return }
	source := 'fn exposed() {
	mut a := [f32(3), 7.0]
	mut b := unsafe { a[..] }
	ptr := &a
	a << [17.0, 19.0]
	assert a.len == 4 && b.len == 2
	_ = a[3]
	_ = a[4]
}
fn precision() {
	mut a := [f32(0)]
	a << [16777217.0, 0.25]
	assert a.len == 3 && a[2] == 0.25
	assert f64(a[1]) == 16777216.0
	assert f64(a[1]) == 16777217.0
}'
	for bits in [32, 64] {
		program := generate_partial('append_decimals.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 4
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status != .unknown, result.detail
			if result.status == .disproved {
				failures << goal.description
			}
		}
		failures.sort()
		assert failures == ['assertion: assert f64(a[1]) == 16777217.0',
			'element index is in bounds: a[4]'], failures.str()
	}
}

fn test_appending_signed_and_mixed_numeric_literals_uses_the_float_destination_width() ! {
	config := appends_config() or { return }
	source := 'fn signed() {
	mut a := [f32(0)]
	a << [-16777217.0, (+0.25), (-(-2.5))]
	assert a.len == 4 && a[2] == 0.25 && a[3] == 2.5
	assert f64(a[1]) == -16777216.0
	assert f64(a[1]) == -16777217.0
}
fn mixed() {
	mut a := []f32{}
	a << [16777217, (-2), -0.5]
	assert a.len == 3 && a[1] == -2.0 && a[2] == -0.5
	assert f64(a[0]) == 16777216.0
	_ = a[3]
}
fn wide() {
	mut a := []f64{}
	a << [-16777217, (+2), 3]
	assert a.len == 3 && a[1] == 2.0 && a[2] == 3.0
	assert a[0] == -16777217.0
	assert a[0] == -16777216.0
}'
	for bits in [32, 64] {
		program := generate_partial('append_numbers.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 8
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status != .unknown, result.detail
			if result.status == .disproved {
				failures << goal.description
			}
		}
		failures.sort()
		assert failures == ['assertion: assert a[0] == -16777216.0',
			'assertion: assert f64(a[1]) == -16777217.0', 'element index is in bounds: a[3]'], failures.str()
	}
}

fn test_appended_wide_integer_is_not_limited_by_the_verifier_word_size() ! {
	config := appends_config() or { return }
	source := 'fn large() {
	mut a := []f64{}
	a << [-(0x100000000)]
	assert a.len == 1
	assert a[0] >= -2147483648.0
}'
	program := generate_partial('append_wide.v', source, 32)!
	assert program.skipped.len == 0, program.skipped.str()
	mut statuses := []Status{}
	for goal in program.obligations.filter(it.description.starts_with('assertion:')) {
		statuses << check(goal, config)!.status
	}
	assert statuses == [Status.proved, .disproved]
}

fn test_appending_a_parenthesized_array_keeps_its_inferred_width() ! {
	config := appends_config() or { return }
	assert append_statuses('fn wrapped() {
	mut a := [f32(0)]
	a << ([16777217.0, 0.25])
	assert f64(a[1]) == 16777216.0
}', config)! == [Status.disproved]
}

fn test_exposed_append_invalidates_pointer_reads_and_checks_bounds() ! {
	config := appends_config() or { return }
	source := 'fn stale() {
	mut a := [3, 7]
	mut b := unsafe { a[..] }
	ptr := &a
	before := ptr.len
	a << 11
	assert a.len == 3
	assert ptr.len == before
}
fn bounds() {
	mut a := [3, 7]
	mut b := unsafe { a[..] }
	ptr := &a
	a << a
	_ = a[4]
}
fn short() {
	mut a := [3, 7]
	mut b := unsafe { a[..0] }
	ptr := &b
	b << 11
	b.pop()
	b.pop()
}'
	for bits in [32, 64] {
		program := generate_partial('append_bounds.v', source, bits)!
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
		assert failures == ['bounds element index is in bounds: a[4]',
			'short array is not empty: b.pop()', 'stale assertion: assert ptr.len == before'], failures.str()
	}
}

fn test_bulk_append_can_skip_a_source_with_replaced_data() ! {
	config := appends_config() or { return }
	source := 'fn direct() {
	mut src := [9]
	unsafe { src.data = nil }
	mut a := [3, 7]
	a << src
	assert a.len == 2 || a.len == 3
	_ = a[2]
}
fn conditional(flag bool) {
	mut src := [9]
	if flag { unsafe { src.data = nil } }
	mut a := [3, 7]
	mut b := unsafe { a[..] }
	ptr := &a
	a << src
	assert a.len == 3
}
fn loop_data(n int) {
	mut src := [9]
	for _ in 0 .. n {
		unsafe { src.data = nil }
	}
	if src.len != 1 { return }
	mut a := [3, 7]
	a << src
	assert a.len == 3
}
fn grow_empty() {
	mut src := []int{}
	unsafe { src.len = 1 }
	mut a := [3, 7]
	a << src
	assert a.len == 3
}
fn shorten(mut src []int) {
	if src.len < 2 { return }
	unsafe { src.len-- }
	mut a := []int{}
	a << src
	assert a.len == src.len
}
fn grow(mut src []int) {
	if src.len != 0 { return }
	unsafe { src.len = 1 }
	mut a := []int{}
	a << src
	assert a.len == 1
}'
	for bits in [32, 64] {
		program := generate_partial('append_data.v', source, bits)!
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
		assert failures == ['conditional assertion: assert a.len == 3',
			'direct element index is in bounds: a[2]', 'grow assertion: assert a.len == 1',
			'grow_empty assertion: assert a.len == 3', 'loop_data assertion: assert a.len == 3'], failures.str()
	}
}

fn test_appending_a_scalar_row_grows_an_inferred_matrix_by_one() ! {
	config := appends_config() or { return }
	source := 'fn inferred(row []int) {
	mut rows := [[1], [2]]
	rows << [3, 4]
	rows << []int{}
	rows << row
	assert rows.len == 5
}
fn sliced(flag bool, a [2][]int) {
	src := if flag { [[1], [2]]! } else { a }
	mut rows := src[..].clone()
	rows << [3, 4]
	assert rows.len == 3
}
fn selected(key int) {
	mut rows := match key {
		0 { [][]int{len: 2} }
		else { [[1], [2]] }
	}
	rows << [3, 4]
	assert rows.len == 3
}
fn reassigned() {
	mut rows := [][]int{}
	rows = [[1], [2]]
	rows << [3, 4]
	assert rows.len == 3
}'
	for bits in [32, 64] {
		program := generate_partial('rows.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 4
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.function_name + ' ' + goal.description
		}
	}
}

fn test_nested_literals_do_not_force_single_element_appends() ! {
	config := appends_config() or { return }
	assert append_statuses('type Item = []int | bool
fn batch() {
	mut rows := [[1], [2]]
	rows << [[3], [4]]
	assert rows.len == 3
}
fn assigned() {
	mut items := []Item{}
	items = [[1, 2]]
	items << [true, false]
	assert items.len == 2
}
fn converted() {
	mut items := []Item{}
	items = [][]int{len: 1}
	items << [true, false]
	assert items.len == 2
}
fn multiple() {
	mut items := []Item{}
	mut n := 0
	items, n = [[1, 2]], 2
	items << [true, false]
	assert items.len == n
}
interface Entry {}
fn twice() {
	mut items := []Entry{}
	items = [][]int{len: 1}
	items = [[1, 2]]
	items << [true, false]
	assert items.len == 2
}', config)! == [Status.disproved, .disproved, .disproved, .disproved, .disproved]
}

fn test_pop_reads_the_old_last_element_and_preserves_the_prefix() ! {
	config := appends_config() or { return }
	source := 'interface Entry {}
fn local() {
	mut a := [1, 2, 3]
	last := a.pop()
	assert last == 3
	assert a.len == 2
	assert a[0] == 1 && a.last() == 2
	a << 4
	a << a.pop()
	assert a.len == 3 && a[2] == 4
	a.pop()
	_ = a.pop()
	assert a.len == 1 && a[0] == 1
}
fn guarded(mut a []int) {
	if a.len == 0 { return }
	n := a.len
	old := a.last()
	x := a.pop()
	assert x == old
	assert a.len == n - 1
}
fn branch(take bool) {
	mut a := [f32(1), 2.5]
	if take {
		x := a.pop()
		assert x == 2.5
	}
	assert a.len == if take { 1 } else { 2 }
	assert a[0] == 1.0
}
fn boxed() {
	mut items := []Entry{}
	flags := [true, false]
	items = flags
	mut a := [1, 2, 3]
	items = [...a, a.pop(), ...a]
	assert items.len == 6 && a.len == 2
	items = [a.pop(), ...a]
	assert items.len == 2 && a.len == 1
	items << [true, a.pop()]
	assert items.len == 4 && a.len == 0
}'
	for bits in [32, 64] {
		program := generate_partial('pop.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 13
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_pop_left_returns_the_first_element_and_shifts_the_tail() ! {
	config := appends_config() or { return }
	source := 'module main
type Bytes = []u8
fn main() {
	mut a := [3, 7, 11]
	copy := a[..]
	a[1] = 8
	x := a.pop_left()
	assert x == 3 && a.len == 2
	assert a[0] == 8 && a.last() == 11
	assert copy[0] == 3 && copy[1] == 7
	a << 13
	y := a.pop_left()
	assert y == 8 && a[0] == 11
	z := a.pop()
	assert z == 13 && a.len == 1

	mut b := Bytes([1, 255])
	b.pop_left()
	assert b.len == 1 && b[0] == 255
}
fn guarded(mut a []int) {
	if a.len < 2 { return }
	n := a.len
	first := a[0]
	second := a[1]
	x := a.pop_left()
	assert x == first
	assert a.len == n - 1
	assert a[0] == second
}'
	for bits in [32, 64] {
		program := generate_partial('pop_left.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 9
		assert program.obligations.count(it.description.ends_with('.pop_left()')) == 4
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_conditional_pop_left_preserves_the_selected_offset() ! {
	config := appends_config() or { return }
	source := 'fn check(take bool) {
	mut a := [3, 7, 11, 13]
	if take { a.pop_left() }
	assert a[0] == if take { 7 } else { 3 }
	a.pop_left()
	if !take { a.pop_left() }
	assert a.len == 2 && a[0] == 11
	if take { a.pop_left() } else { a.pop_left() }
	assert a[0] == 13
	mut b := [7, 7]
	if take {
		b.pop_left()
		b[0] = 9
	}
	assert b[0] == 7
}'
	for bits in [32, 64] {
		program := generate_partial('conditional.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 4
		for goal in program.obligations {
			expected := if goal.description == 'assertion: assert b[0] == 7' {
				Status.disproved
			} else {
				Status.proved
			}
			assert check(goal, config)!.status == expected, goal.description
		}
	}
}

fn test_pop_left_checks_empty_arrays_and_preserves_custom_dispatch() ! {
	config := appends_config() or { return }
	source := 'module main
type Values = []int
type More = Values
fn (mut a Values) pop_left() int { return 9 }
fn custom() {
	mut a := More([])
	x := a.pop_left()
	assert x == 9 && a.len == 0
}
fn empty() { mut a := []int{}; a.pop_left() }
fn twice() { mut a := [1]; a.pop_left(); _ = a.pop_left() }
fn mixed() { mut a := [1]; a.pop(); a.pop_left() }
fn read() { mut a := [1, 2]; a.pop_left(); _ = a[1] }
fn wrong() { mut a := [1, 2]; x := a.pop_left(); assert x == 2 }'
	for bits in [32, 64] {
		program := generate_partial('pop_left.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 7
		mut failures := []string{}
		for goal in program.obligations {
			status := check(goal, config)!.status
			if status == .disproved {
				failures << '${goal.function_name} ${goal.description}'
			} else {
				assert status == .proved, goal.description
			}
		}
		failures.sort()
		assert failures == ['empty array is not empty: a.pop_left()',
			'mixed array is not empty: a.pop_left()', 'read element index is in bounds: a[1]',
			'twice array is not empty: a.pop_left()', 'wrong assertion: assert x == 2'], failures.str()
	}
}

fn test_pop_left_keeps_live_views_shared() ! {
	config := appends_config() or { return }
	// The shifted array still writes into the original buffer.
	assert append_statuses('fn main() {
	mut a := [1, 2, 3]
	part := (a[..])
	a.pop_left()
	a[0] = 9
	assert part[1] == 2
}', config)! == [Status.disproved]
}

fn test_pop_left_updates_live_slices_at_the_original_offset() ! {
	config := appends_config() or { return }
	source := 'fn shifted() {
	mut a := [3, 7, 11, 13]
	saved := (a[..])
	part := saved[1..]
	x := a.pop_left()
	assert x == 3 && a.len == 3 && saved.len == 4
	later := (a[..])
	a[0] = 8
	a[1] += 1
	assert saved[0] == 3 && saved[1] == 8 && saved[2] == 12
	assert part[0] == 8 && later[1] == 12
	y := a.pop_left()
	a[0] = 9
	assert y == 8 && saved[2] == 9 && part[1] == 9 && later[1] == 9
	a.pop()
	a[0] = 10
	assert saved[2] == 9 && a[0] == 10
}
fn conditional(take bool) {
	mut a := [3, 7, 11]
	saved := (a[..])
	if take { a.pop_left() }
	a[0] = 9
	assert saved[0] == if take { 3 } else { 9 }
	assert saved[1] == if take { 9 } else { 7 }
}
fn conditional_store(take bool) {
	mut a := [3, 7, 11]
	saved := (a[..])
	a.pop_left()
	if take { a[0] = 9 }
	assert saved[1] == if take { 9 } else { 7 }
	a[1] = 12
	assert saved[2] == 12 && saved[1] == a[0]
}
fn capacity() {
	mut a := []int{len: 3, cap: 5, init: 7}
	saved := (a[..])
	a.pop_left()
	a << [10, 11]
	a[0] = 8
	assert saved[1] == 8 && a[2] == 10
	a << 12
	a[0] = 9
	assert saved[1] == 8 && a[0] == 9
}
fn copied() {
	src := [1, 2, 3, 4]
	mut a := src[1..]
	saved := (a[..])
	if a.len > 0 { a.pop_left() }
	a[0] = 8
	assert saved[1] == 8 && src[2] == 3
}'
	for bits in [32, 64] {
		program := generate_partial('live.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 12
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_pop_left_with_mutable_views_preserves_each_start_and_length() ! {
	config := appends_config() or { return }
	source := 'fn shifted() {
	mut a := [3, 7, 11, 13]
	// Keep a writable view of the original buffer.
	mut part := unsafe { a[..] }
	x := a.pop_left()
	part[0] = 6
	part[1] = 8
	assert x == 3 && a[0] == 8 && part[0] == 6
	assert a.len == 3 && part.len == 4
	a[1] += 1
	assert part[2] == 12 && a[1] == 12
	y := part.pop_left()
	a[0] = 9
	assert y == 6 && part.len == 3 && part[0] == 9
}
fn nested() {
	mut a := [1, 2, 3, 4, 5]
	sibling := (a[2..])
	// Both nested views share the original buffer.
	unsafe {
		mut b := a[1..]
		mut c := b[1..]
		b.pop_left()
		c[0] = 8
		assert a[2] == 8 && b[0] == 8 && sibling[0] == 8
		a.pop_left()
		b[1] = 9
		assert a[2] == 9 && c[1] == 9 && sibling[1] == 9
	}
}
fn between() {
	mut a := [3, 7, 11, 13]
	a.pop_left()
	// Capture the current start before the next shift.
	mut part := unsafe { a[..] }
	a.pop_left()
	part[1] = 9
	assert a[0] == 9 && part[0] == 7
	a[1] = 10
	assert part[2] == 10
}
fn symbolic(i int) {
	if i < 0 || i >= 3 { return }
	mut a := [1, 2, 3, 4]
	// The write uses a checked index into the unshifted view.
	mut b := unsafe { a[..] }
	a.pop_left()
	b[i + 1] = 8
	assert a[i] == 8
}'
	for bits in [32, 64] {
		program := generate_partial('mutable_views.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 9
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_pop_left_checks_shifted_stores_and_mutable_aliases() ! {
	config := appends_config() or { return }
	source := 'fn stale() {
	mut a := [1, 2, 3]
	part := (a[1..])
	a.pop_left()
	a[0] = 9
	assert part[0] == 2
}
fn bounds() {
	mut a := [1]
	part := (a[..])
	a.pop_left()
	assert part[0] == 1
	a[0] = 2
}
fn shared() {
	mut a := [1, 2, 3]
	// The write reaches the new first element.
	mut part := unsafe { a[..] }
	a.pop_left()
	part[1] = 4
	assert a[0] == 2
}
fn shortened() {
	mut a := [1, 2, 3]
	// Only the view loses an element.
	mut part := unsafe { a[1..] }
	part.pop_left()
	a[2] = 6
	assert part[0] == 6 && a.len == 3
	_ = part[1]
}'
	for bits in [32, 64] {
		program := generate_partial('live.v', source, bits)!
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
		assert failures == ['bounds element index is in bounds: a[0]',
			'shared assertion: assert a[0] == 2', 'shortened element index is in bounds: part[1]',
			'stale assertion: assert part[0] == 2'], failures.str()
	}
}

fn test_pop_detaches_the_receiver_from_writable_slices() ! {
	config := appends_config() or { return }
	source := 'fn shifted() {
	mut a := [3, 7, 11, 13]
	// Keep a writable view of the original buffer.
	mut b := unsafe { a[..] }
	a.pop_left()
	b[3] = 15
	last := a.pop()
	assert last == 15 && a.len == 2 && b.len == 4
	b[1] = 9
	assert a[0] == 7 && b[1] == 9
	a[1] = 12
	assert b[2] == 11 && a[1] == 12
	assert a.pop() == 12
}
fn view() {
	mut a := [3, 7, 11, 13]
	// Pop from the view while the owner keeps the original buffer.
	mut b := unsafe { a[1..] }
	b.pop_left()
	last := b.pop()
	assert last == 13 && b.len == 1 && a.len == 4
	a[2] = 9
	assert b[0] == 11
	b[0] = 8
	assert a[2] == 9
}
fn siblings() {
	mut a := [3, 7, 11, 13]
	saved := (a[1..])
	// Both slices stay on the old allocation.
	mut b := unsafe { a[..] }
	a.pop()
	b[1] = 8
	assert saved[0] == 8 && a[1] == 7
}
fn reversed() {
	mut a := [3, 7, 11, 13]
	// Advance the private buffer after detaching from the view.
	mut b := unsafe { a[..] }
	a.pop()
	a.pop_left()
	a[0] = 9
	assert a[0] == 9 && b[1] == 7
	b[1] = 8
	assert a[0] == 9 && b[1] == 8
}'
	for bits in [32, 64] {
		program := generate_partial('detach.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 10
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_pop_with_writable_views_checks_shorter_bounds_and_sharing() ! {
	config := appends_config() or { return }
	source := 'fn detached() {
	mut a := [3, 7, 11, 13]
	// The saved view still writes the old allocation.
	mut b := unsafe { a[..] }
	a.pop_left()
	a.pop()
	b[1] = 9
	assert a[0] == 9
}
fn shortened() {
	mut a := [3, 7, 11]
	// The popped view has only one element left.
	mut b := unsafe { a[1..] }
	b.pop()
	assert a[2] == 11
	b[1] = 9
}
fn empty() {
	mut a := [3, 7]
	// The longer view does not make the empty owner safe to pop.
	mut b := unsafe { a[..] }
	a.pop_left()
	a.pop()
	assert b.len == 2
	a.pop()
}
fn header_copy() {
	mut a := [3, 7, 11, 13]
	// Copying a header alone does not mark the buffer as sliced.
	mut b := unsafe { a }
	a.pop_left()
	last := a.pop()
	assert last == 13 && a.len == 2 && b.len == 4
	b[1] = 9
	assert a[0] == 7
}'
	for bits in [32, 64] {
		program := generate_partial('shared_pop.v', source, bits)!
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
		assert failures == ['detached assertion: assert a[0] == 9', 'empty array is not empty: a.pop()',
			'header_copy assertion: assert a[0] == 7', 'shortened element index is in bounds: b[1]'], failures.str()
	}
}

fn test_pop_keeps_local_lengths_without_a_known_buffer() ! {
	config := appends_config() or { return }
	source := 'fn both_ends() {
	mut a := [3, 7, 11, 13]
	// Keep a writable view but invalidate the managed buffer marker.
	mut part := unsafe { a[..] }
	unsafe { a.flags.clear(.managed) }
	first := a.pop_left()
	last := a.pop()
	assert first == 3 && last == 13 && a[0] == 7 && a[1] == 11
	part[1] = 9
	assert a.len == 2 && part.len == 4
	_ = a[1]
}
fn read_only_view() {
	mut a := [3, 7, 11]
	saved := (a[..])
	// This view cannot write to the shortened array.
	unsafe { a.flags.clear(.managed) }
	a.pop()
	a[0] = 9
	assert a[0] == 9 && saved.len == 3
}
fn header_copy() {
	mut a := [3, 7, 11, 13]
	// The first pop cannot establish whether storage is still shared.
	mut b := unsafe { a }
	a.pop()
	x := a.pop()
	y := a.pop_left()
	assert x == 11 && y == 3 && a[0] == 7
	b[1] = 9
	assert a.len == 1 && b.len == 4
}
fn bounded(n int) {
	if n < 2 || n > 4 { return }
	mut a := [3, 7, 11, 13]
	// The slice has its own header even after changing the flags.
	mut b := unsafe { a[..n] }
	unsafe { b.flags.clear(.managed) }
	b.pop()
	a[0] = 9
	assert b.len == n - 1 && a.len == 4
	_ = b[n - 2]
}'
	for bits in [32, 64] {
		program := generate_partial('pop_lengths.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 6
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_pop_without_a_known_buffer_checks_bounds_and_aliases() ! {
	config := appends_config() or { return }
	source := 'fn shared() {
	mut a := [3, 7, 11, 13]
	// The owner can still share the view after pop.
	mut b := unsafe { a[..] }
	unsafe { a.flags.clear(.managed) }
	a.pop()
	b[1] = 9
	assert a[1] == 7
}
fn separated() {
	mut a := [3, 7, 11, 13]
	// A slice can detach even when the managed flag is clear.
	mut b := unsafe { a[1..] }
	unsafe { b.flags.clear(.managed) }
	b.pop()
	a[1] = 9
	assert b[0] == 9
}
fn shortened() {
	mut a := [3, 7, 11]
	// The saved view keeps its length, but the owner loses two elements.
	mut b := unsafe { a[..] }
	unsafe { a.flags.clear(.managed) }
	a.pop_left()
	a.pop()
	b[1] = 9
	_ = a[1]
}
fn empty() {
	mut a := [3, 7]
	// The view remains nonempty when the owner is exhausted.
	mut b := unsafe { a[..] }
	unsafe { a.flags.clear(.managed) }
	a.pop()
	a.pop_left()
	assert b.len == 2
	a.pop()
}
fn parameters(mut a []int, mut b []int) {
	if a.len == 0 { return }
	n := b.len
	a.pop()
	assert b.len == n
}'
	for bits in [32, 64] {
		program := generate_partial('pop_aliases.v', source, bits)!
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
		assert failures == ['empty array is not empty: a.pop()',
			'parameters assertion: assert b.len == n', 'separated assertion: assert b[0] == 9',
			'shared assertion: assert a[1] == 7', 'shortened element index is in bounds: a[1]'], failures.str()
	}
}

fn test_array_alias_constructors_preserve_elements_and_pop_effects() ! {
	config := appends_config() or { return }
	source := 'type Values = []int
type More = Values
type Flags = []bool
type Floats = []f32
type Bytes = []u8
type Names = []string
fn constructed() {
	mut a := Values([1, 2])
	x := a.pop()
	assert x == 2 && a.len == 1 && a[0] == 1
	a = [3, 4]
	a[0] = 5
	a << 6
	y := a.pop()
	assert y == 6 && a.len == 2 && a[0] == 5
	mut b := Values{}
	assert b.len == 0
	b << 7
	assert b.last() == 7
	mut c := Values{len: 2, init: 8}
	z := c.pop()
	assert z == 8 && c.len == 1
}
fn guarded(mut a Values) {
	if a.len == 0 { return }
	n := a.len
	old := a.last()
	x := a.pop()
	assert x == old && a.len == n - 1
}
fn typed() {
	mut a := Flags([false, true])
	x := a.pop()
	assert x && !a[0]
	mut b := Floats([16777217.0, 2.5])
	y := b.pop()
	assert y == 2.5 && f64(b[0]) == 16777216.0
	mut c := Names(["a", "b"])
	c.pop()
	assert c.len == 1
	mut d := Bytes([1, 255])
	z := d.pop()
	assert z == 255 && d[0] == 1
}
fn once() {
	mut nums := [1, 2]
	spread := Values([...nums, 3])
	assert spread.len == 3
	mut a := More(([nums.pop(), nums.pop()]))
	assert nums.len == 0 && a[0] == 2 && a[1] == 1
	mut b := Values([]int{len: 2, init: 4})
	x := b.pop()
	assert x == 4 && b.len == 1
}'
	for bits in [32, 64] {
		program := generate_partial('aliases.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 13
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_qualified_array_casts_use_the_declared_numeric_width() ! {
	config := appends_config() or { return }
	source := 'module main
type Bytes = []u8
type Samples = []f32
fn main() {
	mut a := main.Bytes([1, 255])
	assert a[1] == 255
	a[0] = 7
	x := a.pop()
	assert x == 255 && a.len == 1 && a[0] == 7
	a << u8(4)
	assert a.last() == 4
	mut b := main.Samples([16777217.0, 2.5])
	y := b.pop()
	assert y == 2.5 && f64(b[0]) == 16777216.0
}'
	for bits in [32, 64] {
		program := generate_partial('qualified.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 4
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.description
		}
	}
}

fn test_array_casts_resolve_the_imported_alias_before_selecting_width() ! {
	config := appends_config() or { return }
	program := generate_sources([
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'data': 'samples'
			}
			source:      'module main
import samples as data
type Values = []f64
type Readings = []f32
fn local() {
	mut a := main.Readings([1.5, 2.5])
	assert a.pop() == 2.5
}
fn main() {
	mut a := data.Values([16777217.0, 2.5])
	assert f64(a[0]) == 16777216.0
	assert a.pop() == 2.5
	local()
}'
		},
		SourceFile{
			file:          'samples/types.v'
			module_name:   'samples'
			is_dependency: true
			source:        'module samples
pub type Values = []f32
@[callconv: "cdecl"]
pub type Readings = []f32'
		},
	], 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.count(it.description.starts_with('assertion:')) == 3
	for goal in program.obligations {
		// The checker can find the imported calling convention by short name.
		expected := if goal.function_name == 'local' && goal.description.starts_with('assertion:') {
			Status.disproved
		} else {
			Status.proved
		}
		assert check(goal, config)!.status == expected, goal.description
	}
}

fn test_array_casts_preserve_uncertain_storage_widths() ! {
	config := appends_config() or { return }
	// The C backend leaves these literals at double precision. A zero
	// header can also lack an element size after an append.
	source := 'module main
type Values = []f32
type More = Values
@[callconv: "cdecl"]
type Samples = []f32
fn chained() {
	mut a := main.More([1.5, 2.5])
	assert a.pop() == 2.5
}
fn wrapped() {
	mut a := main.Values(([1.5, 2.5]))
	assert a[1] == 2.5
}
fn attributed() {
	mut a := Samples([1.5, 2.5])
	assert a.last() == 2.5
}
fn qualified() {
	mut a := main.Samples([1.5, 2.5])
	assert a.pop() == 2.5
}
fn empty() {
	mut a := Samples{}
	a << f32(2.5)
	assert a.pop() == 2.5
}'
	for bits in [32, 64] {
		program := generate_partial('storage.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 5
		for goal in program.obligations {
			expected := if goal.description.starts_with('assertion:') {
				Status.disproved
			} else {
				Status.proved
			}
			assert check(goal, config)!.status == expected, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_byte_alias_pops_use_the_runtime_element_size() ! {
	config := appends_config() or { return }
	source := 'module main
type Bytes = []u8
type More = Bytes
fn right() {
	mut a := More([1, 255])
	x := a.pop()
	assert a.len == 1 && x == 255
}
fn left() {
	mut a := main.More(([0x80, 1]))
	x := a.pop_left()
	assert a.len == 1 && x == 128
}
fn alternating() {
	mut a := More([5, 17, 128, 255])
	x := a.pop_left()
	y := a.pop()
	z := a.pop_left()
	w := a.pop()
	assert x == 5 && y == 255 && z == 17 && w == 128 && a.len == 0
}
fn wrong_second() {
	mut a := More([1, 255])
	a.pop_left()
	assert a.pop() == 1
}
fn changed_after_pop() {
	mut a := More([1, 255])
	a.pop()
	a[0] = 2
	assert a.pop_left() == 1
}
fn wrong() {
	mut a := More([1, 255])
	assert a.pop() == 1
}
fn indexed() {
	mut a := More([1, 255])
	assert a[1] == 255
}
fn exposed() {
	mut a := More([1, 255])
	view := a[..]
	x := a.pop()
	assert view.len == 2 && x == 255
}
fn changed() {
	mut a := More([255, 1])
	a[0] = 2
	assert a.pop_left() == 255
}
fn appended() {
	mut a := More([1, 255])
	a << u8(2)
	assert a.pop() == 255
}'
	for bits in [32, 64] {
		program := generate_partial('bytes.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 10
		for goal in program.obligations {
			exact := goal.function_name in ['left', 'right', 'alternating']
				&& comptime_fact('little_endian') == 'true'
			expected := if !exact && goal.description.starts_with('assertion:') {
				Status.disproved
			} else {
				Status.proved
			}
			assert check(goal, config)!.status == expected, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_alias_pop_shortens_the_array_with_unknown_storage_width() ! {
	config := appends_config() or { return }
	source := 'module main
type Bytes = []u8
type More = Bytes
type Samples = []f32
fn main() {
	mut a := main.More([1, 255])
	part := a[..]
	x := a.pop()
	assert int(x) >= 0 && int(x) <= 255
	assert a.len == 1
	_ = a[0]
	a.pop()
	assert a.len == 0
	assert part.len == 2

	mut b := Samples(([1.5, 2.5]))
	b.pop()
	assert b.len == 1
}'
	for bits in [32, 64] {
		program := generate_partial('shorten.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 5
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 3
		assert program.obligations.count(it.description.starts_with('element index is in bounds:')) == 1
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.description
		}
	}
}

fn test_alias_pop_checks_the_shortened_length_and_keeps_unknown_values() ! {
	config := appends_config() or { return }
	source := 'module main
type Samples = []f32
type More = Samples
fn read() {
	mut a := More([1.5, 2.5])
	a.pop()
	_ = a[1]
}
fn empty() {
	mut a := More([1.5])
	a.pop()
	a.pop()
}
fn value() {
	mut a := More([1.5, 2.5])
	x := a.pop()
	assert a.len == 1
	assert x == 2.5
}'
	for bits in [32, 64] {
		program := generate_partial('shorten.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.len == 7
		mut failures := []string{}
		for goal in program.obligations {
			status := check(goal, config)!.status
			if status == .disproved {
				failures << '${goal.function_name} ${goal.description}'
			} else {
				assert status == .proved, goal.description
			}
		}
		failures.sort()
		assert failures == ['empty array is not empty: a.pop()', 'read element index is in bounds: a[1]',
			'value assertion: assert x == 2.5'], failures.str()
	}
}

fn test_empty_array_alias_casts_keep_the_element_type() ! {
	config := appends_config() or { return }
	source := 'module main
type Values = []int
type Bytes = []u8
type Buffer = Bytes
type Flags = []bool
type Samples = []f32
type Readings = Samples
fn integers() {
	mut a := Values([])
	assert a.len == 0
	a << [3, 257]
	p := a.pop()
	assert p == 257 && a.last() == 3
	mut b := Buffer([])
	b << u8(2)
	b << u8(255)
	assert b[0] == 2 && b[1] == 255
}
fn qualified() {
	mut flags := main.Flags([])
	flags << false
	flags << true
	last := flags.pop()
	assert last && !flags[0]
	mut readings := main.Readings([])
	readings << f32(0.5)
	readings << f32(2.5)
	x := readings.pop()
	assert x == 2.5 && readings[0] == 0.5
}'
	for bits in [32, 64] {
		program := generate_partial('empty_alias.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 5
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_pop_checks_empty_arrays_and_uses_the_shortened_length() ! {
	config := appends_config() or { return }
	source := 'interface Entry {}
type Values = []int
type More = Values
fn alias_cast() { mut a := More([]); a.pop() }
fn alias_empty() { mut a := Values{}; a.pop() }
fn alias_param(mut a Values) { _ = a.pop() }
fn alias_read() { mut a := Values([1, 2]); a.pop(); _ = a[1] }
fn alias_spread() { a := []int{}; mut b := Values([...a]); b.pop() }
fn alias_twice() { mut a := Values([1]); a.pop(); _ = a.pop() }
fn empty() { mut a := []int{}; a.pop() }
fn opaque() { mut a := []Entry{}; _ = a.pop() }
fn twice() { mut a := [1]; _ = a.pop(); _ = a.pop() }
fn guarded_write() { mut a := [1]; a[0] = a.pop() }
fn read() { mut a := [1]; a.pop(); _ = a[0] }
fn old_length() { mut a := [1]; a.pop(); assert a.len == 1 }
fn wrong_value() { mut a := [false, true]; x := a.pop(); assert !x }
fn captured() { mut a := [1]; assert a.len == [a.pop()][0] }
fn spread() {
	mut a := []int{}
	mut items := []Entry{}
	items << [...a, a.pop()]
}'
	program := generate_partial('pop.v', source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	mut failures := []string{}
	for goal in program.obligations {
		status := check(goal, config)!.status
		if status == .disproved {
			failures << '${goal.function_name} ${goal.description.all_before(':')}'
		} else {
			assert status == .proved, goal.description
		}
	}
	failures.sort()
	assert failures == ['alias_cast array is not empty', 'alias_empty array is not empty',
		'alias_param array is not empty', 'alias_read element index is in bounds',
		'alias_spread array is not empty', 'alias_twice array is not empty', 'captured assertion',
		'empty array is not empty', 'guarded_write element index is in bounds after the call',
		'old_length assertion', 'opaque array is not empty', 'read element index is in bounds',
		'spread array is not empty', 'twice array is not empty', 'wrong_value assertion'], failures.str()
}

fn test_assertion_reads_length_after_building_a_dynamic_literal() ! {
	config := appends_config() or { return }
	source := 'fn main() {
	mut a := [0]
	assert a.len == [a.pop()][0]
	assert a.len == 0
	mut b := [8, 4, 0, 3]
	assert b.len < [b.pop(), b.pop()][0]
	assert b.len == 2
	mut c := [5, 8, 1]
	assert c.len == [c.pop(), 7].len
	mut d := [8, 5, 2]
	assert d.len == [d.pop(), 7].first()
	mut e := [8, 5, 1]
	assert e.len > [7, e.pop()].last()
	mut f := [3, 1]
	assert f.len == ([f.pop(), f.len])[f.len]
	mut direct := [1]
	assert direct.len == direct.pop()
}'
	for bits in [32, 64] {
		program := generate_partial('capture.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 9
		assert program.obligations.count(it.description.ends_with('.pop()')
			&& it.description.starts_with('array is not empty:')) == 8
		assert program.obligations.count(it.description.starts_with('element index')) == 3
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.description
		}
	}
}

fn test_assertion_literal_pops_preserve_failures_and_late_calls() ! {
	config := appends_config() or { return }
	source := 'fn second() {
	mut a := [0]
	assert a.len == [a.pop(), a.pop()][0]
}
fn index() {
	mut a := [7, 1]
	assert a.len == [a.pop()][a.len]
}
fn after() {
	mut a := [0]
	assert a.len == [a.pop()][0]
	assert a.len == 1
}
fn fixed() {
	mut a := [0]
	assert a.len == [1]int[a.pop()][0]
}
fn late() {
	mut a := [0]
	assert a.len == [0][a.pop()]
}'
	for bits in [32, 64] {
		program := generate_partial('capture.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				if goal.function_name == 'second' {
					assert goal.column == 28
				}
				failures << '${goal.function_name} ${goal.description}'
			}
		}
		failures.sort()
		assert failures == [
			'after assertion: assert a.len == 1',
			'fixed assertion: assert a.len == [1]int[a.pop()][0]',
			'index element index is in bounds: [a.pop()][a.len]',
			'late assertion: assert a.len == [0][a.pop()]',
			'second array is not empty: a.pop()',
		], failures.str()
	}
}

fn test_assertion_captures_length_before_inline_pops() ! {
	config := appends_config() or { return }
	source := 'fn main() {
	mut a := [1]
	assert a.len == [1]int[a.pop()][0]
	assert a.len == 0
	mut b := [7, 1]
	assert b.len == [0, 2][b.pop()]
	assert b.len == 1
	mut c := [8, 0, 2]
	assert c.len == [c.pop()][c.pop()]
	assert c.len == 1
	mut d := [8, 1, 3, 9]
	assert d.len < [d.pop(), d.pop()][d.pop()]
	assert d.len == 1
}'
	for bits in [32, 64] {
		program := generate_partial('capture.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 8
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 7
		assert program.obligations.count(it.description.starts_with('element index')) == 4
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.description
		}
	}
}

fn test_assertion_pop_index_checks_the_shortened_array() ! {
	config := appends_config() or { return }
	source := 'fn empty_key() {
	mut a := [1]
	assert a.len == [a.pop()][a.pop()]
}
fn past_end() {
	mut a := [1, 1]
	assert a.len == [a.pop()][a.pop()]
}
fn wrong_length() {
	mut a := [0, 0]
	assert a.len == [a.pop()][a.pop()]
}
fn after() {
	mut a := [0, 1]
	assert a.len == [a.pop()][a.pop()]
	assert a.len == 1
}'
	for bits in [32, 64] {
		program := generate_partial('capture.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << '${goal.function_name} ${goal.column} ${goal.description}'
			}
		}
		failures.sort()
		assert failures == [
			'after 2 assertion: assert a.len == 1',
			'empty_key 28 array is not empty: a.pop()',
			'past_end 18 element index is in bounds: [a.pop()][a.pop()]',
			'wrong_length 2 assertion: assert a.len == [a.pop()][a.pop()]',
		], failures.str()
	}
}

fn test_wide_literal_comparisons_evaluate_pop_once() ! {
	config := appends_config() or { return }
	source := 'fn compared() {
	mut a := [1, 2]
	matched := a.pop() == 0xffffffffffffffff
	assert !matched
	assert a.len == 1
}
fn captured() {
	mut a := [1, 2]
	assert 0xffffffffffffffff != a.pop()
	assert a.len == 1
}
fn main() {
	compared()
	captured()
	mut bytes := [u8(0), 255]
	assert bytes.pop() < 0x8000_0000
	assert bytes.len == 1
	mut numbers := [f64(2), 2147483648.0]
	assert numbers.pop() == 0x80000000
	assert 0xffff_ffff != numbers.pop()
	assert numbers.len == 0
}'
	for bits in [32, 64] {
		program := generate_partial('wide.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('array is not empty:')) == 5
		assert program.obligations.count(it.description.starts_with('assertion:')) == 9
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.description
		}
	}
}

fn test_wide_literal_fallback_evaluates_pop_once() ! {
	config := appends_config() or { return }
	// These literals still have unknown conversions. Both the ordinary
	// expression and the assertion must preserve the pop and its check.
	source := 'fn compared() {
	mut a := [f32(1), f32(2)]
	_ = a.pop() == 0x80000001
	assert a.len == 1
}
fn captured() {
	mut a := [f64(1), f64(2)]
	assert 0xffffffffffffffff != a.pop()
	assert a.len == 1
}'
	for bits in [32, 64] {
		program := generate_partial('wide_fallback.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description == 'array is not empty: a.pop()') == 2
		assert program.obligations.count(it.description == 'assertion: assert a.len == 1') == 2
		mut failures := []string{}
		for goal in program.obligations {
			status := check(goal, config)!.status
			if status == .disproved {
				failures << goal.description
			} else {
				assert status == .proved, goal.description
			}
		}
		assert failures == ['assertion: assert 0xffffffffffffffff != a.pop()']
	}
}

fn test_custom_pop_does_not_require_a_nonempty_array() ! {
	program := generate_partial('custom.v', 'type Numbers = []int
type More = Numbers
interface Entry {}
type Items = []Entry
fn (mut a Numbers) pop() int { return 42 }
fn (mut a Items) pop() int { return 7 }
fn boxed() {
	mut a := Items{}
	_ = a.pop()
}
fn example() {
	mut a := Numbers{}
	_ = a.pop()
}
fn inherited() {
	mut a := More([1, 2])
	_ = a.pop()
}
fn plain() {
	mut a := []int{}
	a.pop()
}', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	checks := program.obligations.filter(it.description.starts_with('array is not empty'))
	assert checks.len == 1 && checks[0].function_name == 'plain'
}

fn test_array_alias_methods_with_a_single_return() ! {
	config := appends_config() or { return }
	source := 'type Values = []int
type More = Values
type Other = Values
fn (mut a Values) pop() int { return 9 }
fn (mut a Other) pop() int { return 11 }
fn (a Values) first() int { return -7 }
fn (a Values) ready() bool { return true }
fn (a Values) amount() int { return a.len }
fn check(mut items More) {
	n := items.len
	x := items.pop()
	assert x == 9 && items.amount() == n
}
fn example() {
	mut empty := Values{}
	x := empty.pop()
	assert x == 9 && empty.len == 0
	assert empty.first() == -7 && empty.ready()
	mut more := More([1, 2])
	part := more[1..]
	y := more.pop()
	assert y == 9 && more.len == 2 && more[1] == 2 && part[0] == 2
	mut other := Other([1, 2])
	z := other.pop()
	assert z == 11 && other.len == 2
}
fn parallel() {
	mut a := Values([])
	mut b := Other([])
	a, b = Values([1]), Other([2])
	x := a.pop()
	y := b.pop()
	assert x == 9 && y == 11 && a.len == 1 && b.len == 1
}
fn updated(flag bool) {
	mut a := Values([])
	if flag { a = Values([1]) }
	a << 2
	a << [3, 4]
	a[0] = 5
	x := a.pop()
	assert x == 9 && a[0] == 5 && a.amount() == a.len
}'
	for bits in [32, 64] {
		program := generate_partial('alias_methods.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 7
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_array_alias_methods_require_matching_dispatch_and_body() ! {
	config := appends_config() or { return }
	source := 'type Values = []int
type More = Values
fn (mut a Values) pop() int { return 9 }
fn (mut a More) pop() int {
	a << 4
	return 8
}
fn changed() {
	mut a := More([1, 2])
	x := a.pop()
	assert a.len == 2
	assert x == 9
}
fn cloned() {
	a := Values([1, 2])
	mut b := a.clone()
	x := b.pop()
	assert x == 9
}
fn wrong() {
	mut a := Values([1, 2])
	x := a.pop()
	assert x == 2
}'
	assert append_statuses(source, config)! == [Status.disproved, .disproved, .disproved, .disproved]
}

fn test_alias_cast_of_an_existing_array_can_share_storage() ! {
	config := appends_config() or { return }
	assert append_statuses('type Values = []int
fn example() {
	a := [1, 2]
	mut b := Values(a)
	b[0] = 3
	assert a[0] == 1
}', config)! == [Status.disproved]
}

fn test_alias_constructors_without_a_known_storage_width() ! {
	config := appends_config() or { return }
	// A qualified or chained initializer can create a zero header. A cast
	// through another alias can leave the literal at its original precision.
	assert append_statuses('module main
type Values = []int
type More = Values
type Floats = []f32
type Other = Floats
fn chained() {
	mut a := More{}
	a << 7
	assert a.last() == 7
}
fn qualified() {
	mut a := main.Values{}
	a << 7
	assert a.last() == 7
}
fn width() {
	mut a := Other([1.0, 2.5])
	x := a.pop()
	assert x == 2.5
}', config)! == [Status.disproved, .disproved, .disproved]
}

fn test_append_resolves_aliases_of_interface_elements_and_array_values() ! {
	config := appends_config() or { return }
	assert append_statuses('module main
interface Item {}
type Entry = Item
type Flags = []bool
fn example() {
	mut a := []main.Entry{}
	a << [true, 2]
	assert a.len == 2
	a << []bool{}
	assert a.len == 3
	a << []Entry{}
	a << []main.Entry{}
	a << []Item{}
	assert a.len == 3
	flags := Flags([true, false])
	a << flags
	assert a.len == 4
	a << ...flags
	assert a.len == 6
	a << Flags([true, false])
	a << Flags{}
	assert a.len == 8
	rows := [[true], [false]]
	a << rows
	assert a.len == 9
	assert a.len == 10
}', config)! == [Status.proved, .proved, .proved, .proved, .proved, .proved, .proved, .disproved]
}

fn test_explicit_appends_to_an_alias_of_an_empty_interface_array() ! {
	config := appends_config() or { return }
	source := 'module main
interface Entry {}
type Items = []Entry
fn local() {
	mut a := Items{}
	assert a.len == 0
	a << []bool{}
	assert a.len == 1
	flags := [true, false]
	a << flags
	assert a.len == 2
	a << []Entry{len: 2, init: Entry(true)}
	assert a.len == 4
	mut b := []Entry{}
	b << Items{}
	assert b.len == 0
	b << a
	assert b.len == 4
}
fn update(mut a Items, b Items) {
	if a.len != 0 || b.len != 2 { return }
	a << []int{len: 3}
	assert a.len == 1
	a << b
	assert a.len == 3
}'
	for bits in [32, 64] {
		program := generate_partial('alias_append.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 8
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
	assert append_statuses('interface Entry {}
type Items = []Entry
fn wrong() {
	mut a := Items{}
	a << []bool{}
	assert a.len == 0
}
fn empty() {
	mut a := []Entry{}
	b := Items{}
	a << b
	assert a.len == 1
}', config)! == [Status.disproved, .disproved]
}

fn test_printing_an_array_length_preserves_the_checked_array() ! {
	config := appends_config() or { return }
	printing := SourceFile{
		file:            'builtin/printing.v'
		module_name:     'builtin'
		signatures_only: true
		source:          'module builtin
pub fn print(s string) {}
pub fn println(s string) {}
pub fn eprint(s string) {}
pub fn eprintln(s string) {}'
	}
	source := SourceFile{
		file:        'print_length.v'
		module_name: 'main'
		source:      'module main
interface Entry {}
type Items = []Entry
fn append_one(mut a Items) {
	if a.len != 0 { return }
	a << []bool{}
	println(a.len)
	assert a.len == 1
}
fn print_values(mut a []int) {
	if a.len != 2 { return }
	last := a[1]
	print(a.len)
	println((a.len))
	eprint(a.len)
	eprintln(a.len)
	assert a.len == 2 && a[1] == last
}
fn changed(mut a []int) {
	if a.len != 2 { return }
	a.pop()
	println(a.len)
	assert a.len == 2
}
fn index(mut a []int) {
	if a.len != 2 { return }
	println(a[2])
}
fn indirect(mut a []int, log fn (int)) {
	if a.len != 2 { return }
	log(a.len)
	assert a.len == 2
}
struct Message {}
fn (m Message) str() string { return "ok" }
fn custom(mut a []int) {
	if a.len != 2 { return }
	println(Message{})
	assert a.len == 2
}'
	}
	for bits in [32, 64] {
		program := generate_sources([printing, source], bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 5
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
		assert failures == ['changed assertion', 'custom assertion', 'index element index is in bounds',
			'indirect assertion'], failures.str()
	}
}

fn test_typed_array_of_the_same_sum_appends_every_element() ! {
	config := appends_config() or { return }
	assert append_statuses('module main
type Entry = []bool | bool
fn main() {
	mut a := []Entry{}
	a << []main.Entry{}
	assert a.len == 0
	a << []Entry{len: 2, init: Entry(true)}
	assert a.len == 2
	assert a.len == 1
}', config)! == [Status.proved, .proved, .disproved]
}

fn test_empty_interface_array_appends_use_the_rhs_type() ! {
	config := appends_config() or { return }
	source := 'interface Entry {}
fn literals() {
	mut a := []Entry{}
	a << [true, false]
	assert a.len == 2
	a << [true, 2, "text"]
	assert a.len == 5
	a << []
	assert a.len == 5
}
fn typed() {
	mut a := []Entry{}
	a << []bool{}
	assert a.len == 1
	a << []int{len: 3, init: 4}
	assert a.len == 2
	a << []Entry{len: 2, init: Entry(false)}
	assert a.len == 4
}
fn named() {
	b := ["a", "b"]
	mut a := []Entry{}
	a << b
	assert a.len == 1
	a << ...b
	assert a.len == 3
}
fn sliced() {
	src := [1]Entry[false]
	mut a := src[..].clone()
	a << [true, false]
	assert a.len == 3
	filled := [1]Entry{init: false}
	mut b := filled[..].clone()
	b << []bool{}
	assert b.len == 2
}'
	for bits in [32, 64] {
		program := generate_partial('interface_arrays.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 10
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_reassigned_arrays_keep_the_declared_element_type() ! {
	config := appends_config() or { return }
	source := 'module main
interface Entry {}
type Flag = []bool | bool
fn reassigned() {
	mut a := []main.Entry{}
	a = [true, false]
	a << (([true, false]))
	assert a.len == 4
	a << ([]bool{})
	a << [][]bool{}
	assert a.len == 6
	a << []main.Entry{}
	assert a.len == 6
}
fn parallel() {
	mut a := []Entry{}
	mut b := []Entry{}
	mut old := 42
	a, old = [true, 2], a.len
	assert old == 0
	b = [false, true]
	a << b
	assert a.len == 4
}
fn variants() {
	mut flags := []Flag{}
	flags = [true, false]
	assert flags.len == 2
	flags << [true, false]
	assert flags.len == 3
}
fn converted() {
	mut a := []Entry{}
	flags := [true, false]
	a = flags
	a << flags
	assert a.len == 3
	assert flags.len == 2
	a = []bool{len: 2, init: false}
	assert a.len == 2
}
fn spread(flags []bool) {
	if flags.len != 2 { return }
	mut a := []Entry{}
	a = [...flags, false]
	assert a.len == 3
	a << [1, ...flags[1..], "end"]
	assert a.len == 6
	a << [...[...flags, true], false]
	assert a.len == 10
	a = [...flags, ...[true, false]!]
	assert a.len == 4
}'
	for bits in [32, 64] {
		program := generate_partial('assigned_arrays.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 14
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_empty_interface_array_appends_check_payloads_and_wrong_lengths() ! {
	config := appends_config() or { return }
	program := generate_partial('interface_arrays.v', 'interface Entry {}
fn single() {
	mut a := []Entry{}
	a << [true, false]
	assert a.len == 1
}
fn spread() {
	mut a := []Entry{}
	b := [true, false]
	a << ...b
	assert a.len == 1
}
fn pointer(b &[]bool) {
	mut a := []Entry{}
	a << ...b
	assert a.len == 1
}
fn checked(i int) {
	mut a := []Entry{}
	b := [1, 2]
	a << [true, b[i]]
	assert a.len == 2
}
fn assigned(i int) {
	mut a := []Entry{}
	b := [1]
	a = [false, b[i]]
	assert a.len == 2
}
fn listed() {
	mut a := []Entry{}
	flags := [true, false]
	a << [...flags, true]
	assert a.len == 2
}
fn overflow(flags []bool) {
	mut a := []Entry{}
	a = [...flags, true]
}', 64)!
	assert program.skipped.len == 0, program.skipped.str()
	mut failures := []string{}
	for goal in program.obligations {
		status := check(goal, config)!.status
		if status == .disproved {
			failures << '${goal.function_name} ${goal.description.all_before(':')}'
		} else {
			assert status == .proved, goal.description
		}
	}
	failures.sort()
	assert failures == ['assigned element index is in bounds', 'checked element index is in bounds',
		'listed assertion', 'overflow sequence length is in range', 'pointer assertion',
		'single assertion', 'spread assertion']
}

fn test_literal_appends_to_an_alias_of_an_empty_interface_array() ! {
	config := appends_config() or { return }
	source := 'module main
interface Entry {}
type Items = []Entry
fn update(mut a Items) {
	if a.len != 0 { return }
	a << [true, false]
	assert a.len == 1
	a << [Entry(true), Entry(false)]
	assert a.len == 3
}
fn main() {
	mut plain := []Entry{}
	plain << [true, false]
	assert plain.len == 2
	mut a := Items{}
	a << [true, false]
	assert a.len == 1
	a << [1, 2, 3]
	a << ([1.5, 2.5])
	a << ["a", "b"]
	assert a.len == 4
	mut b := Items{}
	update(mut b)
}'
	for bits in [32, 64] {
		program := generate_partial('alias_literals.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 5
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}: ${result.detail}'
		}
	}
}

fn test_alias_literal_appends_check_payloads_and_wrong_lengths() ! {
	config := appends_config() or { return }
	source := 'interface Entry {}
type Items = []Entry
fn wrong_batch() {
	mut a := Items{}
	a << [true, false]
	assert a.len == 2
}
fn wrong_single() {
	mut a := Items{}
	a << [Entry(true), Entry(false)]
	assert a.len == 1
}
fn payload(i int) {
	mut a := Items{}
	data := [1]
	a << [Entry(false), Entry(data[i])]
	assert a.len == 2
}'
	for bits in [32, 64] {
		program := generate_partial('alias_payloads.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 3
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
		assert failures == ['payload element index is in bounds', 'wrong_batch assertion',
			'wrong_single assertion'], failures.str()
	}
}

fn test_empty_interface_append_context_can_be_ambiguous() ! {
	config := appends_config() or { return }
	// A declared array alias fixes the count here. A generic function
	// can still change the type inferred for the same bare literal.
	for n in [1, 2] {
		aliased := if n == 1 { Status.proved } else { Status.disproved }
		assert append_statuses('interface Entry {}
type Values = []Entry
fn aliased(mut a Values) {
	if a.len != 0 { return }
	a << [true, false]
	assert a.len == ${n}
}
fn generic[T](x T) {
	mut a := []Entry{}
	a << [true, false]
	assert a.len == ${n}
}
fn use() { generic(3) }', config)! == [aliased, .disproved]
	}
	// The caller's context does not determine the literal type inside count.
	assert append_statuses('interface Entry {}
fn count[T](x T) int {
	mut a := []Entry{}
	a << [true, false]
	return a.len
}
fn main() { assert count[int](0) == 2 }', config)! == [Status.disproved]
	// An alias from a different module can affect the C element comparison.
	program := generate_sources([
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'other': 'other'
			}
			source:      'module main
import other
interface Entry {}
type Items = []Entry
fn main() {
	other.touch()
	mut a := []Entry{}
	a << []bool{}
	assert a.len == 1
	mut b := Items{}
	b << [true, false]
	assert b.len == 1
}'
		},
		SourceFile{
			file:          'other/types.v'
			module_name:   'other'
			is_dependency: true
			source:        'module other
pub type Entry = bool
pub fn touch() {}'
		},
	], 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assertions := program.obligations.filter(it.description.starts_with('assertion'))
	assert assertions.len == 2
	for goal in assertions {
		assert check(goal, config)!.status == .disproved
	}
}

fn test_array_literals_appended_to_sums_use_the_declared_variants() ! {
	config := appends_config() or { return }
	source := 'type Item = []int | bool
type Flag = []bool | bool
type Number = int | []int
type Text = string | []string
const size = 1
fn batch() {
	mut src := [Item(false)]!
	src = [[1, 2]]!
	mut items := src[..].clone()
	items << [true, false]
	assert items.len == 3
}
fn typed() {
	mut items := []Item{}
	items << []bool{}
	items << []int{}
	items << []bool{len: 3, init: true}
	assert items.len == 4
}
fn single() {
	src := [1]Flag[false]
	mut flags := src[..].clone()
	flags << [true, false]
	flags << []bool{}
	assert flags.len == 3
	mut numbers := []Number{}
	numbers << [1, 2]
	assert numbers.len == 1
	words := [size]Text["start"]
	mut texts := words[..].clone()
	texts << ["a", "b"]
	assert texts.len == 2
}'
	for bits in [32, 64] {
		program := generate_partial('sum_arrays.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 5
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.function_name + ' ' + goal.description
		}
	}
}

fn test_array_appends_to_sums_reject_the_wrong_length() ! {
	config := appends_config() or { return }
	assert append_statuses('type Item = []int | bool
type Flag = []bool | bool
fn batch() {
	mut items := [Item(true)]
	items << [true, false]
	assert items.len == 2
}
fn single() {
	src := [1]Flag[false]
	mut flags := src[..].clone()
	flags << [true, false]
	assert flags.len == 3
}', config)! == [Status.disproved, .disproved]
}

fn test_fixed_array_initializers_keep_the_element_type_of_a_slice() ! {
	config := appends_config() or { return }
	source := 'type Flag = []bool | bool
const size = 1
fn next() bool { return false }
fn check() {
	src := [size]Flag{init: false}
	mut flags := src[..].clone()
	flags << [true, false]
	assert flags.len == 2
	calls := [1]Flag{init: next()}
	mut more := calls[..].clone()
	more << [true, false]
	assert more.len == 2
	numbered := [1]Flag{init: index == 0}
	mut indexed := numbered[..].clone()
	indexed << [true, false]
	assert indexed.len == 2
	fixed := [1][]int{init: [1, 2]}
	mut rows := fixed[..].clone()
	rows << [3, 4]
	assert rows.len == 2
}'
	for bits in [32, 64] {
		program := generate_partial('initialized.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 4
		for goal in program.obligations {
			assert check(goal, config)!.status == .proved, goal.description
		}
	}
}

fn test_conditional_sum_declarations_do_not_inherit_the_payload_type() ! {
	config := appends_config() or { return }
	for declaration in [
		r'$if macos { type Flag = []bool | bool } $else { type Flag = []int | bool }',
		r'type Flags = []bool | bool
type Items = []int | bool
$if macos { type Flag = Flags } $else { type Flag = Items }',
	] {
		for n in [2, 3] {
			assert append_statuses(declaration + '
fn f() {
	src := [1]Flag[false]
	mut a := src[..].clone()
	a << [true, false]
	assert a.len == 2 || a.len == 3
	assert a.len == ${n}
}', config)! == [Status.proved, .disproved]
		}
	}
}

fn test_ambiguous_sum_appends_keep_both_lengths_possible() ! {
	config := appends_config() or { return }
	for source in [
		'type Flags = []bool
type Item = Flags | bool
fn f() { mut a := []Item{}; a << [true, false]; assert a.len == N }',
		'type Flag = []bool | bool
type Alias = Flag
fn f() {
	src := [1]Alias[false]
	mut a := src[..].clone()
	a << [true, false]
	assert a.len == N + 1
}',
		'type Flag[T] = []T | T
fn f() {
	src := [1]Flag[bool][false]
	mut a := src[..].clone()
	a << [true, false]
	assert a.len == N + 1
}',
		'type Item = string | []string
fn f() { mut a := []Item{}; a << [r"a", r"b"]; assert a.len == N }',
		'type Item = []bool | bool
fn f(b []bool) { mut a := []Item{}; if b.len == 2 { a << b; assert a.len == N } }',
	] {
		for n in ['1', '2'] {
			assert append_statuses(source.replace('== N', '== ' + n), config)! == [Status.disproved]
		}
	}
}

fn test_sum_appends_do_not_use_another_files_import_alias() ! {
	config := appends_config() or { return }
	program := sum_import_program([
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'items': 'items'
			}
			source:      'module main
import items
fn batch() {
	mut a := []items.Item{}
	a << [true, false]
	assert a.len == 2
}
fn main() {
	mut a := []items.Item{}
	a << [true, false]
	assert a.len == 1
}'
		},
		SourceFile{
			file:        'other.v'
			module_name: 'main'
			imports:     {
				'items': 'flags'
			}
			source:      'module main
import flags as items
fn single() {
	mut a := []items.Item{}
	a << [true, false]
	assert a.len == 1
}
fn other() {
	mut a := []items.Item{}
	a << [true, false]
	assert a.len == 2
}'
		},
	])!
	assert program.skipped.len == 0, program.skipped.str()
	assertions := program.obligations.filter(it.description.starts_with('assertion'))
	assert assertions.len == 4
	for goal in assertions {
		expected := if goal.function_name in ['batch', 'single'] {
			Status.proved
		} else {
			Status.disproved
		}
		assert check(goal, config)!.status == expected, goal.function_name
	}
}

fn test_selective_array_element_imports_belong_to_the_declaring_file() ! {
	config := appends_config() or { return }
	program := sum_import_program([
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'items': 'items'
			}
			source:      'module main
import items { Item, Reading }
fn batch() {
	src := [1]Item[false]
	mut a := src[..].clone()
	a << [true, false]
	assert a.len == 3
	x := [1]Reading[16777217.0]
	assert f64(x[0]) == 16777217.0
}'
		},
		SourceFile{
			file:        'other.v'
			module_name: 'main'
			imports:     {
				'flags': 'flags'
			}
			source:      'module main
import flags { Item, Reading }
fn single(b []Item) {
	if b.len != 0 { return }
	mut a := b.clone()
	a << [true, false]
	assert a.len == 1
	x := [1]Reading[16777217.0]
	assert f64(x[0]) == 16777216.0
}'
		},
		SourceFile{
			file:        'local.v'
			module_name: 'main'
			source:      'module main
type Item = []bool | bool
fn local() {
	mut a := []Item{}
	a << [true, false]
	assert a.len == 1
}'
		},
	])!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.count(it.description.starts_with('assertion')) == 5
	for goal in program.obligations {
		assert check(goal, config)!.status == .proved, '${goal.function_name}: ${goal.description}'
	}
}

fn test_conditional_selection_can_leave_the_local_type_in_scope() ! {
	config := appends_config() or { return }
	program := sum_import_program([
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'items': 'items'
			}
			source:      r'module main
$if linux {
	import items { Item }
}
fn check() {
	mut a := []Item{}
	a << [true, false]
	assert a.len == 2
}'
		},
		SourceFile{
			file:        'local.v'
			module_name: 'main'
			source:      'module main
type Item = []bool | bool'
		},
	])!
	assert program.skipped.len == 0, program.skipped.str()
	assertions := program.obligations.filter(it.description.starts_with('assertion'))
	assert assertions.len == 1
	assert check(assertions[0], config)!.status == .disproved
}

fn test_fixed_array_payload_does_not_determine_the_append_count() ! {
	config := appends_config() or { return }
	source := 'type Flag = []bool | bool
type FlagA = Flag
type FlagB = FlagA
type FlagC = FlagB
type FlagD = FlagC
type FlagE = FlagD
type FlagF = FlagE
type FlagG = FlagF
type FlagH = FlagG
type FlagI = FlagH
interface Entry {}
fn qualified() {
	src := [1]main.Flag[false]
	mut a := src[..].clone()
	a << [true, false]
	assert a.len == 2
}
fn deep_alias() {
	src := [1]FlagI[false]
	mut a := src[..].clone()
	a << [true, false]
	assert a.len == 3
}
fn boolean_payload() {
	src := [1]Entry[false]
	mut a := src[..].clone()
	a << []bool{}
	assert a.len == 1
}
fn string_payload() {
	src := [1]Entry["value"]
	mut a := src[..].clone()
	a << []string{}
	assert a.len == 1
}'
	assert append_statuses(source, config)! == [Status.proved, .disproved, .disproved, .disproved]
}

fn test_conditional_import_cannot_select_a_sum_by_the_alias_spelling() ! {
	config := appends_config() or { return }
	// No file import mapping exists for a prefix with two different targets.
	program := sum_import_program([
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			source:      r'module main
$if macos {
	import flags as items
} $else {
	import items
}
fn dynamic() {
	mut a := []items.Item{}
	a << [true, false]
	assert a.len == 2
}
fn literal() {
	src := [1]items.Item[false]
	mut a := src[..].clone()
	a << [true, false]
	assert a.len == 3
}
fn cast() {
	src := [items.Item(false)]!
	mut a := src[..].clone()
	a << [true, false]
	assert a.len == 3
}
fn parameter(b []items.Item) {
	if b.len != 0 { return }
	mut a := b.clone()
	a << [true, false]
	assert a.len == 2
}'
		},
	])!
	assert program.skipped.len == 0, program.skipped.str()
	assertions := program.obligations.filter(it.description.starts_with('assertion'))
	assert assertions.len == 4
	for goal in assertions {
		assert check(goal, config)!.status == .disproved, goal.function_name
	}
}

fn sum_import_program(files []SourceFile) !Program {
	mut sources := files.clone()
	sources << [
		SourceFile{
			file:          'items/types.v'
			module_name:   'items'
			is_dependency: true
			source:        'module items
pub type Item = []int | bool
pub type Reading = f64'
		},
		SourceFile{
			file:          'flags/types.v'
			module_name:   'flags'
			is_dependency: true
			source:        'module flags
pub type Item = []bool | bool
pub type Reading = f32'
		},
	]
	return generate_sources(sources, 64)
}

fn test_appends_in_generic_code() ! {
	config := appends_config() or { return }
	assert append_statuses('struct Node[T] { value T }
fn build[T](v T, w []T, n Node[T]) {
	mut a := []T{}
	a << v
	a << n.value
	assert a.len == 2
	if w.len == 5 {
		// `T` can be a sum type that holds `[]T`, which V appends as one.
		a << w
		assert a.len == 7 || a.len == 3
		assert a.len == 7
	}
}
fn use(s string) { build(s, [s], Node[string]{s}) }
', config)! == [Status.proved, .proved, .disproved]
	// The result of `id` can be an element or an array of elements, and so can
	// a value of another type parameter.
	source := 'fn id[U](u U) U { return u }
fn call[T](v []T) {
	mut a := []T{}
	a << id(v)
	assert a.len == 1
}
fn other[T, W](w W) {
	mut a := []T{}
	a << w
	assert a.len == 1
}
fn use(s string) {
	call([s])
	other[string, []string]([s])
}
'
	program := generate_partial('generic.v', source, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	// So nothing is known about the number of new elements.
	assert append_statuses(source, config)! == [Status.disproved, .disproved]
}

fn test_a_sum_type_element_can_be_the_appended_array() ! {
	config := appends_config() or { return }
	program := generate_partial('sum.v', 'type Any = int | string | []Any
fn check() {
	mut b := []Any{}
	b << 1
	b << 2
	mut a := []Any{}
	a << b
	assert a.len == 2
}
',
		64)!
	for goal in program.obligations.filter(it.description.starts_with('assertion')) {
		assert check(goal, config)!.status != .proved, goal.description
	}
}
