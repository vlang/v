module main

import os
import v.cmdexec

const ordering_work_dir = os.join_path(os.vtmp_dir(), 'array_ordering_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(ordering_work_dir)!
}

fn testsuite_end() {
	os.rmdir_all(ordering_work_dir) or {}
}

struct OrderingErrorCase {
	name     string
	body     string
	expected string
}

fn test_unordered_elements_fail_in_the_checker() {
	// Both array cases report the same []int error, so check the direct calls by line.
	check_ordering_errors('direct', [
		OrderingErrorCase{'sorted_arrays', 'println([[3, 1], [0]].sorted())', 'custom sorting condition must be supplied for type `[]int`'},
		OrderingErrorCase{'sorted_structs', 'println([Point{2}, Point{1}].sorted())', 'custom sorting condition must be supplied for type `Point`'},
		OrderingErrorCase{'sort_sum_types', 'mut values := [Value(1), Value(0)]\nvalues.sort()', 'custom sorting condition must be supplied for type `Value`'},
		OrderingErrorCase{'sort_arrays', 'mut values := [[2], [1]]\nvalues.sort()', 'custom sorting condition must be supplied for type `[]int`'},
	])!
	check_ordering_errors('library', [
		OrderingErrorCase{'max_arrays', 'println(arrays.max([[1, 2], [0]]) or { [0] })', 'only `==` and `!=` are defined on arrays'},
		OrderingErrorCase{'min_sum_types', "println(arrays.min([Value(1), Value('a')]) or { Value(0) })", 'cannot use operator `<` with `Value`'},
		OrderingErrorCase{'generic_sum_types', 'println(less(Value(1), Value(2)))', 'cannot use operator `<` with `Value`'},
		OrderingErrorCase{'generic_arrays', 'println(less([1], [2]))', 'only `==` and `!=` are defined on arrays'},
	])!
	// Comparison errors can prevent the checker from reaching sorted_copy.
	check_ordering_errors('generic_sorted', [
		OrderingErrorCase{'generic_sorted', 'println(sorted_copy([Value(1), Value(0)]))', 'custom sorting condition must be supplied for type `Value`'},
	])!
}

fn check_ordering_errors(name string, cases []OrderingErrorCase) ! {
	dir := os.join_path(ordering_work_dir, name)
	os.mkdir_all(dir)!
	uses_arrays := cases.any(it.body.contains('arrays.'))
	imports := if uses_arrays { 'import arrays\n' } else { '' }
	mut functions := []string{}
	mut calls := []string{}
	for c in cases {
		functions << 'fn ${c.name}() { ${c.body} }'
		calls << '${c.name}()'
	}
	source := 'module main\n${imports}
type Value = int | string
struct Point { x int }
fn less[T](a T, b T) bool { return a < b }
fn sorted_copy[T](values []T) []T { return values.sorted() }
${functions.join('\n')}
fn main() {
${calls.join('\n')}
}
'
	os.write_file(os.join_path(dir, 'main.v'), source)!
	check := spawn cmdexec.run_in(@VEXE, ['-nocolor', '-nocache', '-check', 'main.v'], dir)
	build := cmdexec.run_in(@VEXE, ['-nocolor', '-nocache', '-o', 'probe.c', 'main.v'], dir)
	mut results := [check.wait(), build]
	// Windows checks generic instances in a fresh process. Library ordering
	// must also be diagnosed when that process omits library body checking.
	if uses_arrays {
		results << cmdexec.run_in_merged_with_env(@VEXE, ['-nocolor', '-nocache', '-o', 'process.c',
			'main.v'], dir, {
			'V_CHECK_INSTANCES_IN_BUILD': 'process'
		})
	}
	for result in results {
		assert result.exit_code != 0, '${name}: ${result.output}'
		assert !result.output.contains('C compilation failed'), result.output
		errors := result.output.split_into_lines().filter(it.contains(': error: '))
		for i, c in cases {
			location := if name == 'direct' {
				// The last line of each wrapper contains its sort or sorted call.
				line := source.all_before(functions[i]).count('\n') + c.body.count('\n') + 1
				'main.v:${line}:'
			} else if c.body.contains('arrays.') {
				// The library and local comparisons produce identical messages.
				'arrays.v:'
			} else {
				'main.v:'
			}
			assert errors.any(it.contains(location) && it.ends_with(': error: ${c.expected}')), '${c.name}: ${result.output}'
		}
	}
}

const valid_ordering_sources = {
	'ordered':     'module main
import arrays

type Value = int | string
type Row = []int

fn (a Row) < (b Row) bool { return a[0] < b[0] }
fn (a Row) == (b Row) bool { return a[0] == b[0] }

struct Ranked { n int }
fn (a Ranked) < (b Ranked) bool { return a.n < b.n }
fn (a Ranked) == (b Ranked) bool { return a.n == b.n }
type Inherited = Ranked

struct Plain { n int }
type OwnOrder = Plain
fn (a OwnOrder) < (b OwnOrder) bool { return a.n < b.n }
fn (a OwnOrder) == (b OwnOrder) bool { return a.n == b.n }

fn less[T](a T, b T) bool { return a < b }
fn sorted_copy[T](values []T) []T { return values.sorted() }

fn comptime_less[T](a T, b T) bool {
	\$if T is int {
		return a < b
	} \$else {
		return false
	}
}

fn local_smartcast_less[T](a T, b T) bool {
	if a is int {
		if b is int {
			left := a
			right := b
			return left < right
		}
	}
	return false
}

fn smartcast_less[T](a T, b T) bool {
	if a is int {
		if b is int { return a < b }
	}
	return false
}

fn main() {
	assert [3, 1, 2].sorted() == [1, 2, 3]
	assert ["bb", "a"].sorted() == ["a", "bb"]
	assert [[3], [1]].sorted(a[0] < b[0]) == [[1], [3]]
	mut rows := [[2], [1]]
	rows.sort(a[0] < b[0])
	assert rows == [[1], [2]]
	assert [Ranked{2}, Ranked{1}].sorted() == [Ranked{1}, Ranked{2}]
	assert [Row([2]), Row([1])].sorted() == [Row([1]), Row([2])]
	assert sorted_copy([Ranked{2}, Ranked{1}]) == [Ranked{1}, Ranked{2}]
	assert less(Ranked{1}, Ranked{2})
	assert less(Row([1]), Row([2]))
	assert (arrays.min([Ranked{2}, Ranked{1}]) or { panic(err) }).n == 1
	assert (arrays.max([Ranked{2}, Ranked{1}]) or { panic(err) }).n == 2
	assert (arrays.min([Row([2]), Row([1])]) or { panic(err) }) == Row([1])
	assert (arrays.max([Row([2]), Row([1])]) or { panic(err) }) == Row([2])
	assert [Inherited(Ranked{2}), Inherited(Ranked{1})].sorted()[0].n == 1
	assert (arrays.min([Inherited(Ranked{2}), Inherited(Ranked{1})]) or { panic(err) }).n == 1
	assert [OwnOrder(Plain{2}), OwnOrder(Plain{1})].sorted()[0].n == 1
	assert (arrays.min([OwnOrder(Plain{2}), OwnOrder(Plain{1})]) or { panic(err) }).n == 1
	assert arrays.min([3, 1, 2]) or { panic(err) } == 1
	assert arrays.max(["bb", "a"]) or { panic(err) } == "bb"
	assert comptime_less(1, 2)
	assert !comptime_less([1], [2])
	assert !comptime_less(Value(1), Value(2))
	assert smartcast_less(Value(1), Value(2))
	assert local_smartcast_less(Value(1), Value(2))
	assert !local_smartcast_less(Value("x"), Value(2))
}
'
	// A user method has its own contract, not the builtin comparator's.
	'custom_sort': 'module main
type Matrix = [][]int
fn (mut values Matrix) sort() { values[0] = [9] }
fn main() {
	mut values := Matrix([[2], [1]])
	values.sort()
}
'
}

struct OrderingCheck {
mut:
	result ?os.Result
}

const ordering_check = &OrderingCheck{}

// Check the two programs together on first use. Keep the runtime build separate.
fn (mut check OrderingCheck) run() !os.Result {
	if result := check.result {
		return result
	}
	dir := os.join_path(ordering_work_dir, 'check')
	os.mkdir_all(dir)!
	mut calls := []string{}
	for name, source in valid_ordering_sources {
		os.write_file(os.join_path(dir, '${name}.v'), source.replace_once('fn main()', 'fn ${name}()'))!
		calls << '${name}()'
	}
	os.write_file(os.join_path(dir, 'main.v'), 'module main\nfn main() {\n${calls.join('\n')}\n}\n')!
	result := cmdexec.run_in(@VEXE, ['-nocolor', '-check', '.'], dir)
	check.result = result
	return result
}

fn check_valid_ordering(name string) !os.Result {
	mut check := ordering_check
	result := check.run()!
	// An error in the other file may have stopped the checker before this case.
	if result.exit_code != 0 && !result.output.contains('${name}.v:')
		&& valid_ordering_sources.keys().any(result.output.contains('${it}.v:')) {
		dir := os.join_path(ordering_work_dir, name)
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, 'main.v'), valid_ordering_sources[name])!
		return cmdexec.run_in(@VEXE, ['-nocolor', '-check', 'main.v'], dir)
	}
	return result
}

fn test_ordered_elements_and_custom_comparisons_remain_valid() {
	dir := os.join_path(ordering_work_dir, 'valid')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'main.v'), valid_ordering_sources['ordered'])!
	check := spawn check_valid_ordering('ordered')
	built := cmdexec.run_in(@VEXE, ['-nocolor', '-gc', 'none', '-o', 'probe', 'run', 'main.v'], dir)
	checked := check.wait()!
	assert checked.exit_code == 0, checked.output
	assert built.exit_code == 0, built.output
}

fn test_user_array_alias_sort_method_keeps_its_checker_contract() {
	result := check_valid_ordering('custom_sort')!
	assert result.exit_code == 0, result.output
}
