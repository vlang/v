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
	program := generate_sources([
		SourceFile{
			file:        'main.v'
			module_name: 'main'
			imports:     {
				'items': 'items'
			}
			source:      'module main
import items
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
fn other() {
	mut a := []items.Item{}
	a << [true, false]
	assert a.len == 2
}'
		},
		SourceFile{
			file:          'items/types.v'
			module_name:   'items'
			is_dependency: true
			source:        'module items
pub type Item = []int | bool'
		},
		SourceFile{
			file:          'flags/types.v'
			module_name:   'flags'
			is_dependency: true
			source:        'module flags
pub type Item = []bool | bool'
		},
	], 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assertions := program.obligations.filter(it.description.starts_with('assertion'))
	assert assertions.len == 2
	for goal in assertions {
		assert check(goal, config)!.status == .disproved, goal.function_name
	}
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
