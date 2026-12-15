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
	cases := [
		OrderingErrorCase{'sorted_arrays', 'println([[3, 1], [0]].sorted())', 'custom sorting condition must be supplied for type `[]int`'},
		OrderingErrorCase{'sorted_structs', 'println([Point{2}, Point{1}].sorted())', 'custom sorting condition must be supplied for type `Point`'},
		OrderingErrorCase{'sort_sum_types', 'mut values := [Value(1), Value(0)]\nvalues.sort()', 'custom sorting condition must be supplied for type `Value`'},
		OrderingErrorCase{'sort_arrays', 'mut values := [[2], [1]]\nvalues.sort()', 'custom sorting condition must be supplied for type `[]int`'},
		OrderingErrorCase{'max_arrays', 'println(arrays.max([[1, 2], [0]]) or { [0] })', 'only `==` and `!=` are defined on arrays'},
		OrderingErrorCase{'min_sum_types', "println(arrays.min([Value(1), Value('a')]) or { Value(0) })", 'cannot use operator `<` with `Value`'},
		OrderingErrorCase{'generic_sum_types', 'println(less(Value(1), Value(2)))', 'cannot use operator `<` with `Value`'},
		OrderingErrorCase{'generic_arrays', 'println(less([1], [2]))', 'only `==` and `!=` are defined on arrays'},
		OrderingErrorCase{'generic_sorted', 'println(sorted_copy([Value(1), Value(0)]))', 'custom sorting condition must be supplied for type `Value`'},
	]
	for test_case in cases {
		dir := os.join_path(ordering_work_dir, test_case.name)
		os.mkdir_all(dir)!
		imports := if test_case.body.contains('arrays.') { 'import arrays\n' } else { '' }
		source := 'module main\n${imports}
type Value = int | string
struct Point { x int }
fn less[T](a T, b T) bool { return a < b }
fn sorted_copy[T](values []T) []T { return values.sorted() }
fn main() { ${test_case.body} }
'
		os.write_file(os.join_path(dir, 'main.v'), source)!
		for flags in [['-check'], ['-o', 'probe.c']] {
			result := cmdexec.run_in(@VEXE, ['-nocolor', '-nocache', ...flags, 'main.v'], dir)
			assert result.exit_code != 0, '${test_case.name}: ${result.output}'
			assert result.output.contains(': error: ${test_case.expected}'), '${test_case.name}: ${result.output}'
			assert !result.output.contains('C compilation failed'), result.output
		}
		// Windows checks generic instances in a fresh process. Library ordering
		// must also be diagnosed when that process omits library body checking.
		if test_case.body.contains('arrays.') {
			result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocolor', '-nocache', '-o', 'process.c',
				'main.v'], dir, {
				'V_CHECK_INSTANCES_IN_BUILD': 'process'
			})
			assert result.exit_code != 0, '${test_case.name}: ${result.output}'
			assert result.output.contains(': error: ${test_case.expected}'), '${test_case.name}: ${result.output}'
		}
	}
}

fn test_ordered_elements_and_custom_comparisons_remain_valid() {
	dir := os.join_path(ordering_work_dir, 'valid')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'main.v'), 'module main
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
')!
	checked := cmdexec.run_in(@VEXE, ['-nocolor', '-check', 'main.v'], dir)
	assert checked.exit_code == 0, checked.output
	built := cmdexec.run_in(@VEXE, ['-nocolor', '-gc', 'none', '-o', 'probe', 'run', 'main.v'], dir)
	assert built.exit_code == 0, built.output
}

fn test_user_array_alias_sort_method_keeps_its_checker_contract() {
	dir := os.join_path(ordering_work_dir, 'custom_sort_method')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'main.v'), 'module main
type Matrix = [][]int
fn (mut values Matrix) sort() { values[0] = [9] }
fn main() {
	mut values := Matrix([[2], [1]])
	values.sort()
}
')!
	// A user method has its own contract, not the builtin comparator's.
	result := cmdexec.run_in(@VEXE, ['-nocolor', '-check', 'main.v'], dir)
	assert result.exit_code == 0, result.output
}
