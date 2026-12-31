module verify

import os

// C leaves the evaluation order of most operands open, and V stores an
// indexed or appended value after computing it. A proof has to hold for every
// order that a C compiler can choose.

fn order_config() ?SolverConfig {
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

const order_helpers = 'struct P {
mut:
	x int
}
fn bump(mut p P) int {
	p.x = 100
	return 1
}
fn clear(mut a []int) int {
	a.clear()
	return 1
}
fn first(a int, b int) int
	ensures
		result == a
{
	return a
}
fn same(a []int) []int {
	return a
}
fn set(mut a []int) {
	if a.len > 0 { a[0] = 9 }
}
'

// all_proved reports whether `check` is checked and every goal of it holds.
fn all_proved(body string, config SolverConfig) !bool {
	program := generate_partial('order.v', order_helpers + body, 64)!
	if program.skipped.any(it.function_name == 'check') { return false }
	goals := program.obligations.filter(it.function_name == 'check')
	assert goals.len > 0, body
	for goal in goals {
		if check(goal, config)!.status != .proved { return false }
	}
	return true
}

// At run time, each of these programs panics or fails its assertion with at
// least one C compiler.
const order_unsound = {
	'operand read around a call':     'fn check() {
	mut p := P{x: 0}
	z := p.x & bump(mut p)
	assert z == 0
}'
	'argument read around a call':    'fn check() {
	mut p := P{x: 0}
	z := first(p.x, bump(mut p))
	assert z == 0
}'
	'index of a shrunk array':        'fn check() {
	mut a := [1, 2, 3]
	z := a[clear(mut a) & 1]
	assert z >= 1
}'
	'store into a shrunk array':      'fn check() {
	mut a := [1, 2, 3]
	a[0] = clear(mut a)
}'
	'store keeps old elements':       'fn check() {
	mut a := [1, 2, 3]
	a[0] = clear(mut a)
	assert a[1] == 2
}'
	'fixed array with changed index': 'fn check() {
	mut p := P{x: 0}
	mut a := [5, 6, 7]!
	a[p.x] = bump(mut p)
	assert a[1] == 6
}'
	'typed fixed array':              'fn reset(mut p P) int {
	p.x = 0
	return 9
}
fn check() {
	mut p := P{x: 1}
	mut a := [2]int[5, 6]
	a[p.x] = reset(mut p)
	assert a[0] == 5
}'
	'append to a cleared array':      'fn check() {
	mut a := [1, 2, 3]
	a << clear(mut a)
	assert a.len == 4
}'
	'results of a branch':            'fn check(c bool) (int, int) {
	mut a := [1]
	return if c { a[0], clear(mut a) } else { 0, 0 }
}'
	'compound assignment':            'fn check() {
	mut p := P{x: 0}
	p.x &= bump(mut p)
	assert p.x == 0
}'
}

fn test_values_changed_by_another_operand_are_not_proved() ! {
	config := order_config() or { return }
	for label, body in order_unsound {
		assert !all_proved(body, config)!, label
	}
}

fn test_dynamic_array_saved_store_index() ! {
	config := order_config() or { return }
	source := order_helpers + 'fn check() {
	mut p := P{x: 0}
	mut a := [5, 6, 7]
	a[p.x] = bump(mut p)
	assert a[1] == 6
	assert a[0] == 5
}
fn zero(mut p P) int {
	p.x = 0
	return 9
}
fn divide() {
	mut p := P{x: 2}
	mut a := [5, 6, 7]
	a[2 / p.x] = zero(mut p)
	assert a[0] == 5
	assert a[2] == 7
}
fn outside() {
	mut p := P{x: 3}
	mut a := [5, 6, 7]
	a[p.x] = zero(mut p)
}
fn shrink() {
	mut a := [1, 2]
	a[a.len - 1] = clear(mut a)
}'
	for bits in [32, 64] {
		program := generate_partial('saved_index.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.function_name in ['check', 'divide', 'outside',
			'shrink'])
		assert goals.count(it.description.starts_with('element index is in bounds:')) == 8
		assert goals.count(it.description.starts_with('division divisor is nonzero:')) == 1
		assert goals.count(it.description.starts_with('assertion:')) == 4
		mut failures := []string{}
		for goal in goals {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == [
			'check assertion: assert a[0] == 5',
			'outside element index is in bounds: a[p.x]',
			'shrink element index is in bounds after the call: a[a.len - 1] = clear(mut a)',
		], failures.str()
	}
}

fn test_integer_array_store_evaluates_pops_in_order() ! {
	config := order_config() or { return }
	source := 'fn main() {
	mut a := [8, 3, 5, 1]
	a[a.pop()] += a.pop()
	assert a.len == 2 && a[1] == 8
	mut b := [3, 6, 0]
	b[b.pop()] = b.pop()
	assert b.len == 1 && b[0] == 6
	mut c := [7, 2, 4]
	c[c.len - 2] *= c.pop()
	assert c[1] == 8
	mut d := [9, 5, 0]
	d[d.pop()] -= d.last()
	assert d[0] == 4
}'
	for bits in [32, 64] {
		program := generate_partial('pop_store.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion:')) == 4
		assert program.obligations.count(it.description.starts_with('array is not empty:')
			&& it.description.ends_with('.pop()')) == 6
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, goal.description
		}
	}
}

fn test_integer_array_store_checks_pops_and_bounds_at_use() ! {
	config := order_config() or { return }
	source := 'fn plain() {
	mut a := [0]
	a[a.pop()] = a.pop()
}
fn compound() {
	mut a := [0]
	a[a.pop()] += a.pop()
}
fn shortened() {
	mut a := [1, 1]
	a[a.pop()] = 4
}
fn changed() {
	mut a := [3, 0]
	a[a.pop()] += a.pop()
}
fn overflow(x int) {
	mut a := [x]
	a[0] += a.pop()
}
fn wrong() {
	mut a := [2, 3, 0]
	a[a.pop()] = a.len
	assert a[0] == 3
}'
	for bits in [32, 64] {
		program := generate_partial('pop_store.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				// The plain assignment reaches the second pop before the store.
				if goal.function_name == 'plain' {
					assert goal.column == 15
				}
				failures << '${goal.function_name} ${goal.description}'
			}
		}
		failures.sort()
		assert failures == [
			'changed element index is in bounds after the call: a[a.pop()] += a.pop()',
			'compound element index is in bounds: a[a.pop()]',
			'overflow addition does not overflow: a[0] += a.pop()',
			'overflow element index is in bounds after the call: a[0] += a.pop()',
			'plain array is not empty: a.pop()',
			'shortened element index is in bounds: a[a.pop()]',
			'wrong assertion: assert a[0] == 3',
		], failures.str()
	}
}

fn test_array_alias_compound_assignment_saves_key_before_array_reads() ! {
	config := order_config() or { return }
	source := 'type Scores = []int
fn (a Scores) [] (i int) int { return i }
fn (mut a Scores) []= (i int, x int) {}
fn shortened(x int) {
	mut a := Scores{len: 1, init: x}
	a[a.pop()] += a.len
	assert a.len == 0
}
fn main() {
	mut a := Scores{len: 3, init: 4}
	a[a.len] += a.pop()
	a[a.pop()] += a.pop()
	assert a.len == 0
	mut b := [1, 2, 3]
	a[b.pop()] /= b.last()
	a[b.pop()] += b[b.len - 1]
	assert b.len == 1 && b.first() == 1
	shortened(8)
}'
	for bits in [32, 64] {
		program := generate_partial('saved_key.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		assert program.obligations.count(it.description.starts_with('assertion')) == 3
		assert program.obligations.count(it.description.starts_with('addition does not overflow')) == 4
		assert program.obligations.count(it.description.starts_with('array is not empty')) == 8
		assert program.obligations.count(it.description.starts_with('element index')) == 1
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status == .proved, '${goal.function_name}: ${goal.description}'
		}
	}
}

fn test_array_alias_saved_key_keeps_operand_failures_and_hoisted_branches() ! {
	config := order_config() or { return }
	source := 'type Scores = []int
fn (a Scores) [] (i int) int { return i }
fn (mut a Scores) []= (i int, x int) {}
fn once() {
	mut a := Scores{len: 1, init: 4}
	a[a.pop()] += a.pop()
}
fn index() {
	mut a := Scores{}
	mut b := [1, 2]
	a[b.pop()] += b[1]
}
fn divide() {
	mut a := Scores{len: 1, init: 4}
	a[a.pop()] /= a.len
}
fn branch() {
	mut a := Scores{len: 2, init: 4}
	a[a.len] += if a.len > 0 { a.pop() } else { 1 }
}'
	for bits in [32, 64] {
		program := generate_partial('saved_key.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		mut failures := []string{}
		for goal in program.obligations {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				// Only the second pop can fail on a one-element array.
				if goal.function_name == 'once' {
					assert goal.column == 16
				}
				failures << '${goal.function_name} ${goal.description}'
			}
		}
		failures.sort()
		assert failures == [
			'branch value does not depend on the evaluation order: a.len',
			'divide division divisor is nonzero: a[a.pop()] /= a.len',
			'index element index is in bounds: b[1]',
			'once array is not empty: a.pop()',
		], failures.str()
	}
}

fn test_dynamic_array_compound_store_index() ! {
	config := order_config() or { return }
	// These starting values keep the arithmetic in range for any return
	// value, even though the call has no contract.
	source := order_helpers + 'fn add() {
	mut p := P{x: 0}
	mut a := [0, 6]
	a[p.x] += bump(mut p)
	assert a[1] == 6
	assert a[0] == 0
}
fn subtract(mut p P) {
	mut a := [5, -1, -1]
	if p.x > 0 && p.x < a.len {
		a[p.x] -= bump(mut p)
		assert a[0] == 5
	}
}
fn multiply() {
	mut p := P{x: 2}
	mut a := [5, 1]
	a[2 / p.x] *= bump(mut p)
	assert a[0] == 5
}
fn shrink() {
	mut a := [1, 2]
	a[a.len - 1] -= clear(mut a)
}'
	for bits in [32, 64] {
		program := generate_partial('compound_index.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.function_name in ['add', 'subtract', 'multiply',
			'shrink'])
		assert goals.count(it.description.starts_with('element index is in bounds:')) == 8
		assert goals.count(it.description.starts_with('division divisor is nonzero:')) == 1
		assert goals.count(it.description.starts_with('assertion:')) == 4
		mut failures := []string{}
		for goal in goals {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.description
			}
		}
		failures.sort()
		assert failures == [
			'assertion: assert a[0] == 0',
			'element index is in bounds after the call: a[a.len - 1] -= clear(mut a)',
			'subtraction does not overflow: a[a.len - 1] -= clear(mut a)',
			'value does not depend on the evaluation order: a',
		], failures.str()
	}
}

fn test_integer_array_updates_keep_the_index_and_check_the_operand() ! {
	config := order_config() or { return }
	for op in ['&=', '|=', '^=', '<<=', '>>=', '>>>=', '/=', '%='] {
		update := 'a[p.x] ${op} bump(mut p)'
		source := order_helpers + 'fn check() {
	mut p := P{x: 1}
	mut a := [5, 12]
	${update}
	assert a[0] == 5
}'
		// The call changes p.x, but only its return value is unknown
		// to the operation at the saved index.
		expected := match op {
			'/=' { ['division divisor is nonzero: ${update}'] }
			'%=' { ['remainder divisor is nonzero: ${update}'] }
			'<<=', '>>=', '>>>=' { ['shift count is within the operand width: ${update}'] }
			else { []string{} }
		}
		for bits in [32, 64] {
			program := generate_partial('integer_update.v', source, bits)!
			assert program.skipped.len == 0, program.skipped.str()
			goals := program.obligations.filter(it.function_name == 'check')
			assert goals.count(it.description.starts_with('element index is in bounds:')) == 2, update
			assert goals.count(it.description == 'assertion: assert a[0] == 5') == 1, update
			mut failures := []string{}
			for goal in goals {
				result := check(goal, config)!
				assert result.status in [.proved, .disproved], goal.description
				if result.status == .disproved {
					failures << goal.description
				}
			}
			assert failures == expected, '${update}: ${failures}'
		}
	}
}

fn test_float_array_updates_keep_the_index_and_check_the_divisor() ! {
	config := order_config() or { return }
	for typ in ['f32', 'f64'] {
		source := order_helpers + 'fn advance(mut p P) ${typ} {
	p.x = 100
	return 2.0
}
fn check() {
	mut p := P{x: 1}
	mut a := [${typ}(5.0), 12.0]
	a[p.x] += advance(mut p)
	assert a[0] == 5.0
	p.x = 1
	a[p.x] -= advance(mut p)
	assert a[0] == 5.0
	p.x = 1
	a[p.x] *= advance(mut p)
	assert a[0] == 5.0
	p.x = 1
	a[p.x] /= advance(mut p)
	assert a[0] == 5.0
}'
		for bits in [32, 64] {
			program := generate_partial('float_update.v', source, bits)!
			assert program.skipped.len == 0, program.skipped.str()
			goals := program.obligations.filter(it.function_name == 'check')
			assert goals.count(it.description.starts_with('element index is in bounds:')) == 8
			assert goals.count(it.description.starts_with('assertion:')) == 4
			mut failures := []string{}
			for goal in goals {
				result := check(goal, config)!
				assert result.status in [.proved, .disproved], goal.description
				if result.status == .disproved {
					failures << goal.description
				}
			}
			// A call without a contract can return zero.
			assert failures == ['floating-point divisor is nonzero: a[p.x] /= advance(mut p)'], failures.str()
		}
	}
}

fn test_string_array_store_uses_the_saved_index() ! {
	config := order_config() or { return }
	source := order_helpers + 'fn reset(mut p P) string {
	p.x = 0
	return "new"
}
fn empty(mut a []string) string {
	a.clear()
	return "new"
}
fn replace() {
	mut p := P{x: 2}
	mut a := ["a", "b"]
	a[2 / p.x] = reset(mut p)
	assert a.len == 2
	assert a[1] == "b"
}
fn append_text() {
	mut p := P{x: 1}
	mut a := []string{len: 2}
	a[p.x] += reset(mut p)
}
fn shrink() {
	mut a := ["a", "b"]
	a[a.len - 1] = empty(mut a)
}'
	for bits in [32, 64] {
		program := generate_partial('string_store.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.function_name in ['replace', 'append_text', 'shrink'])
		assert goals.count(it.description.starts_with('element index is in bounds:')) == 4
		assert goals.count(it.description.starts_with('division divisor is nonzero:')) == 1
		mut failures := []string{}
		for goal in goals {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.description
			}
		}
		failures.sort()
		assert failures == [
			'assertion: assert a[1] == "b"',
			'element index is in bounds after the call: a[a.len - 1] = empty(mut a)',
			'the result fits its type: a[p.x] += reset(mut p)',
		], failures.str()
	}
}

fn test_struct_array_store_uses_the_saved_index() ! {
	config := order_config() or { return }
	source := order_helpers + 'struct Item {
	id int
}
type Draft = Item
type Copy = Draft
fn advance(mut p P) Copy {
	p.x = 100
	return Copy{9}
}
fn reset(mut p P) Item {
	p.x = 0
	return Item{9}
}
fn empty(mut a []Item) Item {
	a.clear()
	return Item{9}
}
fn replace() {
	mut p := P{x: 2}
	mut a := [Item{1}, Item{2}]
	a[2 / p.x] = reset(mut p)
	assert a.len == 2
	assert a[1].id == 2
}
fn replace_alias() {
	mut p := P{x: 1}
	mut a := [Copy{1}, Copy{2}]
	a[p.x] = advance(mut p)
	assert a.len == 2
	assert a[1].id == 2
}
fn shrink() {
	mut a := []Item{len: 2}
	a[a.len - 1] = empty(mut a)
}'
	for bits in [32, 64] {
		program := generate_partial('struct_store.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.function_name in ['replace', 'replace_alias', 'shrink'])
		assert goals.count(it.description.starts_with('element index is in bounds:')) == 5
		assert goals.count(it.description.starts_with('division divisor is nonzero:')) == 1
		mut failures := []string{}
		for goal in goals {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == [
			'replace assertion: assert a[1].id == 2',
			'replace_alias assertion: assert a[1].id == 2',
			'shrink element index is in bounds after the call: a[a.len - 1] = empty(mut a)',
		], failures.str()
	}
}

fn test_row_assignment_uses_the_index_of_the_outer_array() ! {
	config := order_config() or { return }
	source := order_helpers + 'fn advance(mut p P) []int {
	p.x = 100
	return [9]
}
fn reset(mut p P) []int {
	p.x = 0
	return [9]
}
fn fixed_row(mut p P) [1]int {
	p.x = 100
	return [9]!
}
fn empty(mut rows [][]int) []int {
	rows.clear()
	return [9]
}
fn replace() {
	mut p := P{x: 1}
	mut rows := [[1], [2]]
	rows[p.x] = advance(mut p)
	assert rows.len == 2
	assert p.x == 1
}
fn divide() {
	mut p := P{x: 2}
	mut rows := [][]int{len: 2}
	rows[2 / p.x] = reset(mut p)
	assert rows.len == 2
}
fn fixed_inner() {
	mut p := P{x: 1}
	mut rows := [[1]!, [2]!]
	rows[p.x] = fixed_row(mut p)
}
fn fixed_outer() {
	mut p := P{x: 1}
	mut rows := [2][]int[[1], [2]]
	rows[p.x] = advance(mut p)
}
fn outside() {
	mut p := P{x: 2}
	mut rows := [[1], [2]]
	rows[p.x] = reset(mut p)
}
fn shrink() {
	mut rows := [[1], [2]]
	rows[rows.len - 1] = empty(mut rows)
}'
	for bits in [32, 64] {
		program := generate_partial('row_store.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.function_name in ['replace', 'divide', 'fixed_inner',
			'fixed_outer', 'outside', 'shrink'])
		// Only a fixed outer array can read the index again after the call.
		assert goals.count(it.description.starts_with('element index is in bounds:')) == 7
		assert goals.count(it.description.starts_with('division divisor is nonzero:')) == 1
		mut failures := []string{}
		for goal in goals {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == [
			'fixed_outer element index is in bounds: rows[p.x]',
			'outside element index is in bounds: rows[p.x]',
			'replace assertion: assert p.x == 1',
			'shrink element index is in bounds after the call: rows[rows.len - 1] = empty(mut rows)',
		], failures.str()
	}
}

fn test_row_aliases_keep_the_outer_store_index() ! {
	config := order_config() or { return }
	source := order_helpers + 'type Row = []int
type Line = Row
type Pair = [2]int
fn advance(mut p P) Line {
	p.x = 100
	return Line([9])
}
fn reset(mut p P) Pair {
	p.x = 0
	return Pair([8, 9]!)
}
fn replace(row Line) {
	mut p := P{x: 1}
	mut declared := []Line{len: 2}
	declared[p.x] = advance(mut p)
	assert declared.len == 2
	p.x = 1
	mut inferred := [row, Line([2])]
	inferred[p.x] = advance(mut p)
	p.x = 2
	mut pairs := [Pair([1, 2]!), Pair([3, 4]!)]
	pairs[2 / p.x] = reset(mut p)
	p.x = 1
	first := Line([1])
	mut named := [first, Line([2])]
	named[p.x] = advance(mut p)
}
fn fixed_outer() {
	mut p := P{x: 1}
	mut rows := [Line([1]), Line([2])]!
	rows[p.x] = advance(mut p)
}'
	for bits in [32, 64] {
		program := generate_partial('row_alias.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.function_name == 'replace')
		assert goals.count(it.description.starts_with('element index is in bounds:')) == 4
		assert goals.count(it.description.starts_with('division divisor is nonzero:')) == 1
		for goal in goals {
			assert check(goal, config)!.status == .proved, goal.description
		}
		fixed := program.obligations.filter(it.function_name == 'fixed_outer'
			&& it.description == 'element index is in bounds: rows[p.x]')
		assert fixed.len == 2
		assert check(fixed[0], config)!.status == .proved
		assert check(fixed[1], config)!.status == .disproved
	}
}

fn test_selected_rows_keep_the_outer_store_index() ! {
	config := order_config() or { return }
	source := order_helpers + 'type Pair = [2]int
fn advance(mut p P) []int {
	p.x = 100
	return [9]
}
fn reset(mut p P) Pair {
	p.x = 0
	return Pair([8, 9]!)
}
fn selected(flag bool) {
	mut p := P{x: 1}
	mut a := if flag { [][]int{len: 2} } else { [[1], [2]] }
	a[p.x] = advance(mut p)
	p.x = 1
	mut b := if flag { [[1], [2]] } else { [][]int{len: 2} }
	b[p.x] = advance(mut p)
}
fn pairs(key int) {
	mut a := match key {
		0 { []Pair{len: 2} }
		1 { [Pair([1, 2]!), Pair([3, 4]!)] }
		else { []Pair{len: 3} }
	}
	mut p := P{x: 2}
	a[2 / p.x] = reset(mut p)
	assert a.len >= 2
	assert a.len == 2
}
fn short_branch(flag bool) {
	mut a := if flag { [][]int{len: 1} } else { [[1], [2]] }
	mut p := P{x: 1}
	a[p.x] = advance(mut p)
}'
	for bits in [32, 64] {
		program := generate_partial('selected_rows.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.function_name in ['selected', 'pairs', 'short_branch'])
		assert goals.count(it.description.starts_with('element index is in bounds:')) == 4
		assert goals.count(it.description.starts_with('division divisor is nonzero:')) == 1
		mut failures := []string{}
		for goal in goals {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		failures.sort()
		assert failures == [
			'pairs assertion: assert a.len == 2',
			'short_branch element index is in bounds: a[p.x]',
		], failures.str()
	}
}

fn test_fixed_row_slices_use_the_dynamic_store_index() ! {
	config := order_config() or { return }
	source := order_helpers + 'type Pair = [2]int
fn advance(mut p P) []int {
	p.x = 100
	return [9]
}
fn reset(mut p P) Pair {
	p.x = 0
	return Pair([8, 9]!)
}
fn sliced() {
	src := [[1], [2], [3]]!
	mut rows := src[1..]
	mut p := P{x: 1}
	rows[p.x] = advance(mut p)
	assert rows.len == 2
}
fn copied() {
	src := [Pair([1, 2]!), Pair([3, 4]!)]!
	mut pairs := src[..].clone()
	mut p := P{x: 2}
	pairs[2 / p.x] = reset(mut p)
}
fn selected(flag bool, a [2][]int) {
	src := if flag { [2][]int[[1], [2]] } else { a }
	mut rows := src[..].clone()
	mut p := P{x: 1}
	rows[p.x] = advance(mut p)
}
fn appended(flag bool, a [2][]int) {
	src := if flag { a } else { [[1], [2]]! }
	mut rows := src[..].clone()
	rows << [3, 4]
	assert rows.len == 3
}
fn short_slice() {
	src := [[1], [2], [3]]!
	mut rows := src[2..].clone()
	mut p := P{x: 1}
	rows[p.x] = advance(mut p)
}'
	for bits in [32, 64] {
		program := generate_partial('row_slices.v', source, bits)!
		assert program.skipped.len == 0, program.skipped.str()
		goals := program.obligations.filter(it.function_name in ['sliced', 'copied', 'selected',
			'appended', 'short_slice'])
		assert goals.count(it.description.starts_with('element index is in bounds:')) == 4
		assert goals.count(it.description.starts_with('division divisor is nonzero:')) == 1
		assert goals.count(it.description.starts_with('assertion:')) == 2
		mut failures := []string{}
		for goal in goals {
			result := check(goal, config)!
			assert result.status in [.proved, .disproved], goal.description
			if result.status == .disproved {
				failures << goal.function_name + ' ' + goal.description
			}
		}
		assert failures == ['short_slice element index is in bounds: rows[p.x]'], failures.str()
	}
}

fn test_inferred_rows_keep_range_checks_on_appends() ! {
	program := generate_partial('row_append.v', 'type Percent = int in 0..100
fn check(n int) {
	mut rows := [[Percent(1)]]
	rows[0] << n
}', 64)!
	assert program.skipped.len == 1
	assert program.skipped[0].reason.contains('range type'), program.skipped[0].reason
}

fn test_fixed_row_slices_keep_range_checks_on_appends() ! {
	program := generate_partial('sliced_row_append.v', 'type Percent = int in 0..100
fn check(n int) {
	src := [[Percent(1)], [Percent(2)]]!
	mut rows := src[..].clone()
	rows[0] << n
}', 64)!
	assert program.skipped.len == 1
	assert program.skipped[0].reason.contains('range type'), program.skipped[0].reason
}

fn test_operands_that_calls_do_not_change_keep_their_values() ! {
	config := order_config() or { return }
	for body in [
		'fn check() {
	mut p := P{x: 0}
	k := 0
	z := k & bump(mut p)
	assert z == 0
}',
		'fn check() {
	mut p := P{x: 0}
	mut a := [5, 6, 7]
	a[1] = bump(mut p) & 0
	assert a[0] == 5
	assert a[1] == 0
}',
		'fn check() {
	mut p := P{x: 0}
	y := p.x
	z := first(y, bump(mut p))
	assert z == 0
}',
	] {
		assert all_proved(body, config)!, body
	}
}

// Results that share memory with a local that the function writes.
const shared_unsound = {
	'direct write':      'a[0] = 9'
	'write in a call':   'set(mut a)'
	'write in a branch': 'if c { a[0] = 9 }'
	'write in a loop':   'for i in 0 .. 2 { a[i] = 9 }'
}

fn shared_program(write string) string {
	return 'fn check(c bool) {
	mut a := [1, 2, 3]
	mut k := 0
	r := same(a)
	if r.len < 1 || k > 0 { return }
	t := r[0]
	${write}
	assert r[0] == t
}'
}

fn test_writes_refresh_results_that_share_memory() ! {
	config := order_config() or { return }
	for label, write in shared_unsound {
		assert !all_proved(shared_program(write), config)!, label
	}
	assert all_proved(shared_program('k++'), config)!
	// The length is a copy that a write does not change.
	assert all_proved('fn check() {
	mut a := [1, 2, 3]
	r := same(a)
	n := r.len
	a[0] = 9
	assert r.len == n
}',
		config)!
	// A mutable argument of the callee that returns it.
	assert !all_proved('fn view(mut values []int) []int { return values }
fn check() {
	mut a := [1]
	r := view(mut a)
	if r.len == 0 || a.len == 0 { return }
	t := r[0]
	a[0] = 2
	assert r[0] == t
}',
		config)!
}

fn test_addresses_behind_references_reach_their_target() ! {
	config := order_config() or { return }
	for label, body in {
		'field':        'fn C.poke(&int)
fn check(p &P) {
	a := p.x
	C.poke(&p.x)
	assert p.x == a
}'
		'later call':   'fn C.poke(&int)
fn C.tick()
fn check(p &P) {
	C.poke(&p.x)
	a := p.x
	C.tick()
	assert p.x == a
}'
		'local target': 'fn C.poke(&int)
fn check() {
	mut q := P{x: 1}
	r := &q
	C.poke(&r.x)
	assert q.x == 1
}'
	} {
		program := generate_partial('order.v', order_helpers + body, 64)!
		assert !program.skipped.any(it.function_name == 'check'), '${label}: ${program.skipped}'
		assert !all_proved(body, config)!, label
	}
}

// Each program was once proved and fails at run time: a view of a buffer that
// is written through the local that owns it.
const view_helpers = 'struct T {
mut:
	s string
	n int
}
fn view(a []u8) string { return unsafe { tos(a.data, a.len) } }
fn text(s string) string { return s }
fn make(a []u8) T { return T{s: view(a), n: 1} }
fn tos(p &u8, n int) string { return unsafe { string{str: p, len: n} } }
'

const view_unsound = {
	'view of a view':              'fn check() {
	mut a := [1, 2, 3]
	r := same(a)
	q := same(r)
	if q.len < 1 { return }
	t := q[0]
	a[0] = 9
	assert q[0] == t
}'
	'nested view':                 'fn check() {
	mut a := [1, 2, 3]
	q := same(same(a))
	if q.len < 1 { return }
	t := q[0]
	a[0] = 9
	assert q[0] == t
}'
	'deferred write':              'fn check() []int
	ensures
		result.len == 1 && result[0] == 1
{
	mut a := [1]
	defer { a[0] = 9 }
	return a
}'
	'literal fields':              'struct Q {
	x int
	y int
}
fn check() {
	mut p := P{x: 0}
	q := Q{y: p.x, x: bump(mut p)}
	assert q.y == 0
}'
	'literal field that panics':   'struct Q {
	x int
	y int
}
fn check() {
	mut a := [1, 2, 3]
	q := Q{y: a[2], x: clear(mut a)}
	assert q.y == q.y
}'
	'index changed by a branch':   'fn check() {
	mut k := 1
	mut a := [5, 6, 7]
	a[k] = if k == 1 { k = 99 1 } else { 0 }
}'
	'field of an unmodeled array': 'struct B { items []int }
fn wr(mut a []int) int {
	if a.len > 0 { a[0] = 100 }
	return 1
}
fn check() {
	mut a := [1, 2, 3]
	b := B{items: a}
	if b.items.len != 3 { return }
	if b.items[0] != 1 { return }
	z := b.items[wr(mut a) & 0]
	assert z == 1
}'
	'string parameter':            'fn check(mut a []u8, s string) {
	if a.len < 1 || s.len < 1 { return }
	t := s[0]
	a[0] = t ^ 1
	assert s[0] == t
}'
	'string inside a parameter':   'struct O { a []string }
fn check(mut a []u8, o O) {
	if o.a.len < 1 { return }
	x := o.a[0]
	if x.len < 1 || a.len < 1 { return }
	t := x[0]
	a[0] = t ^ 1
	assert x[0] == t
}'
	'string in an invariant loop': 'fn check(mut a []u8, s string) {
	if a.len < 1 || s.len < 1 { return }
	t := s[0]
	mut i := 0
	for i < 3 {
		assert i <= 3, "invariant"
		assert s[0] == t
		a[0] = 1
		i++
	}
}'
	'reference argument':          'fn rd(p &P, k int) int { return p.x }
fn check() {
	mut p := P{x: 0}
	z := rd(&p, bump(mut p))
	assert z == 0
}'
	'reference write back':        'fn nop(p &P, k int) {}
fn check() {
	mut p := P{x: 0}
	nop(&p, bump(mut p))
	assert p.x == 0
}'
	'mut receiver':                'fn (mut a P) needs(k int)
	requires
		a.x == 0
	modifies
		a.x
{
	a.x = 1
}
fn check() {
	mut p := P{x: 0}
	p.needs(bump(mut p))
}'
	'field array that shrinks':    'struct H {
mut:
	items []int
}
fn clr(mut h H) int {
	h.items.clear()
	return 1
}
fn check(mut h H) {
	if h.items.len != 3 { return }
	h.items[2] = clr(mut h)
}'
	'array length and capacity':   'fn check() {
	mut a := [1, 2, 3]
	c := []int{len: a.len, cap: 3 + (clear(mut a) & 0)}
	assert c.len == 3
}'
}

fn test_audited_views_and_literals_are_not_proved() ! {
	config := order_config() or { return }
	for label, body in view_unsound {
		assert !all_proved(body, config)!, label
	}
	for label, body in {
		'struct result':                   'fn check() {
	mut a := [u8(65), 66, 67]
	p := make(a)
	if p.s.len < 1 { return }
	t := p.s[0]
	a[0] = 1
	assert p.s[0] == t
}'
		'string in a literal':             'fn wb(mut a []u8) int {
	if a.len > 0 { a[0] = 77 }
	return 1
}
fn check() {
	mut a := [u8(65), 66, 67]
	s := view(a)
	if s.len != 3 { return }
	c := s[0]
	x := T{s: s, n: wb(mut a)}
	if x.s.len != 3 { return }
	assert x.s[0] == c
}'
		'string in a multiple assignment': 'fn wb(mut a []u8) int {
	if a.len > 0 { a[0] = 77 }
	return 1
}
fn check() {
	mut a := [u8(65), 66, 67]
	s := view(a)
	if s.len != 3 { return }
	c := s[0]
	x, _ := s, wb(mut a)
	if x.len != 3 { return }
	assert x[0] == c
}'
	} {
		assert !all_proved(view_helpers + body, config)!, label
	}
}

fn test_string_parameters_keep_their_length_after_writes() ! {
	config := order_config() or { return }
	assert all_proved('fn check(mut a []u8, s string) {
	if a.len < 1 || s.len < 1 { return }
	a[0] = 1
	mut i := 0
	for i < 3 {
		assert i <= 3, "invariant"
		a[0] = 1
		i++
	}
	assert s.len >= 1
}',
		config)!
}

fn test_literal_fields_in_declaration_order_keep_their_values() ! {
	config := order_config() or { return }
	assert all_proved('struct Q {
	x int
	y int
}
fn check() {
	mut p := P{x: 0}
	q := Q{x: p.x, y: bump(mut p)}
	assert q.x == 0
}',
		config)!
}
