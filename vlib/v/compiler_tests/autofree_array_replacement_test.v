// vtest ownership
import os

const autofree_array_replacement_source = r"@[has_globals]
module main

__global dropped int

struct Col {
 name string
 nn bool
}
struct Bundle {
 value Col
 sibling string
}
struct Tracked {
 id int
}
struct CustomBundle {
 value Tracked
}
struct Cloneable {
 text string
}
struct CloneableBundle {
 value Cloneable
}
fn (value Cloneable) clone() Cloneable {
 return Cloneable{text: value.text.clone()}
}
fn (value &Cloneable) free() {
 unsafe { value.text.free() }
}
struct Counter {
mut:
 calls int
}
fn (value &Tracked) free() {
 assert value.id == 1 || value.id == 2
 unsafe { dropped++ }
}
fn replacements(n int) {
 mut cols := []Col{cap: n}
 for i in 0 .. n {
  cols << Col{name: 'c'.repeat(i + 1)}
 }
 eprintln('BEGIN replacements')
 for i in 0 .. cols.len {
  cols[i] = Col{name: 'x'.repeat(2), nn: true}
 }
 eprintln('END replacements')
 for i in 0 .. cols.len {
  assert cols[i].name == 'xx'
  assert cols[i].nn
 }
}
fn nested() {
 mut rows := [['old'.clone()], ['previous'.clone()]]
 eprintln('BEGIN nested')
 for i in 0 .. rows.len {
  rows[i] = ['new'.clone()]
 }
 eprintln('END nested')
 assert rows[0][0] == 'new'
 assert rows[1][0] == 'new'
}
fn fixed() {
 mut cols := [Col{name: 'old'.clone()}]!
 eprintln('BEGIN fixed')
 cols[0] = Col{name: 'new'.clone(), nn: true}
 eprintln('END fixed')
 assert cols[0].name == 'new'
 assert cols[0].nn
}
fn next_index(mut calls Counter) int {
 calls.calls++
 return 0
}
fn replacement(mut calls Counter) Col {
 calls.calls++
 return Col{name: 'new'.clone(), nn: true}
}
fn evaluated_once() {
 mut cols := [Col{name: 'old'.clone()}]
 mut indexes := Counter{}
 mut values := Counter{}
 eprintln('BEGIN evaluated_once')
 cols[next_index(mut indexes)] = replacement(mut values)
 eprintln('END evaluated_once')
 assert indexes.calls == 1
 assert values.calls == 1
 assert cols[0].name == 'new'
}
struct Row {
mut:
 cols []Col
}
fn get_row(mut row Row, mut calls Counter) &Row {
 calls.calls++
 return &row
}
fn base_evaluated_once() {
 mut row := Row{cols: [Col{name: 'old'.clone()}]}
 mut calls := Counter{}
 eprintln('BEGIN base_evaluated_once')
 get_row(mut row, mut calls).cols[0] = Col{name: 'new'.clone()}
 eprintln('END base_evaluated_once')
 assert calls.calls == 1
 assert row.cols[0].name == 'new'
}
fn ordered_index(mut calls Counter) int {
 assert calls.calls == 0
 calls.calls++
 return 0
}
fn ordered_replacement(mut calls Counter) Col {
 assert calls.calls == 1
 calls.calls++
 return Col{name: 'ordered'.clone()}
}
fn replacement_order() {
 mut cols := [Col{name: 'old'.clone()}, Col{name: 'other'.clone()}]
 mut calls := Counter{}
 cols[ordered_index(mut calls)] = ordered_replacement(mut calls)
 assert calls.calls == 2
 assert cols[0].name == 'ordered'
 assert cols[1].name == 'other'

 mut index := Counter{}
 cols[index.calls] = replacement(mut index)
 assert index.calls == 1
 assert cols[0].name == 'new'
 assert cols[1].name == 'other'

 mut branch_calls := Counter{}
 cols[ordered_index(mut branch_calls)] = if branch_calls.calls == 1 {
  ordered_replacement(mut branch_calls)
 } else {
  Col{name: 'wrong order'.clone()}
 }
 assert branch_calls.calls == 2
 assert cols[0].name == 'ordered'

 mut row := Row{cols: [Col{name: 'old'.clone()}]}
 mut base_calls := Counter{}
 get_row(mut row, mut base_calls).cols[0] = ordered_replacement(mut base_calls)
 assert base_calls.calls == 2
 assert row.cols[0].name == 'ordered'
}
fn assoc_update() {
 mut cols := [Col{name: 'aa'.clone()}, Col{name: 'bbb'.clone()}]
 for i in 0 .. cols.len {
  before := uint(cols[i].name.str)
  cols[i] = Col{...cols[i], nn: true}
  assert uint(cols[i].name.str) != before
 }
 assert cols[0].name == 'aa'
 assert cols[1].name == 'bbb'
 assert cols[0].nn && cols[1].nn
}
fn assoc_parenthesized(index int) {
 mut cols := [Col{name: 'parenthesized'.clone()}]
 cols[index] = Col{...(cols[index]), nn: true}
 assert cols[index].name == 'parenthesized' && cols[index].nn
}
fn assoc_other_slot(source int, target int) {
 mut cols := [Col{name: 'keep'.clone()}, Col{name: 'lose'.clone()}]
 cols[target] = Col{...cols[source], nn: true}
 assert cols[source].name == 'keep'
 assert cols[target].name == 'keep'
 assert cols[source].name.str != cols[target].name.str
 assert !cols[source].nn && cols[target].nn
}
fn retained_field(index int) {
 mut cols := [Col{name: 'retained'.clone()}]
 cols[index] = Col{name: cols[index].name, nn: true}
 assert cols[index].name == 'retained'
 assert cols[index].nn
}
fn conditional_field(index int, keep bool) {
 mut cols := [Col{name: 'retained'.clone()}]
 cols[index] = if keep {
  Col{name: cols[index].name, nn: true}
 } else {
  Col{name: 'replacement'.clone(), nn: true}
 }
 assert cols[index].name == if keep { 'retained' } else { 'replacement' }
 assert cols[index].nn
}
fn matched_field(index int, keep bool) {
 mut cols := [Col{name: 'retained'.clone()}]
 cols[index] = match keep {
  true { Col{name: cols[index].name, nn: true} }
  false { Col{name: 'replacement'.clone(), nn: true} }
 }
 assert cols[index].name == if keep { 'retained' } else { 'replacement' }
 assert cols[index].nn
}
fn same_slot(index int) {
 mut cols := [Col{name: 'same'.clone()}]
 before := uint(cols[index].name.str)
 cols[index] = cols[index]
 assert uint(cols[index].name.str) != before
 assert cols[index].name == 'same'
}
fn moved_slot(source int, target int) {
 mut cols := [Col{name: 'kept'.clone()}, Col{name: 'old'.clone()}]
 cols[target] = cols[source]
 assert cols[source].name == 'kept'
 assert cols[source].name.str != cols[target].name.str
 assert cols[target].name == 'kept'
 cols[source] = Col{name: 'replacement'.clone()}
 assert cols[source].name == 'replacement'
 assert cols[target].name == 'kept'
}
fn static_moved_slot() {
 mut cols := [Col{name: 'kept'.clone()}, Col{name: 'old'.clone()}]
 cols[1] = cols[0]
 assert cols[0].name == 'kept'
 assert cols[0].name.str != cols[1].name.str
 assert cols[1].name == 'kept'
 cols[0] = Col{name: 'replacement'.clone()}
 assert cols[0].name == 'replacement'
 assert cols[1].name == 'kept'
}
fn saved_static(target int) {
 mut cols := [Bundle{value: Col{name: 'kept'.clone()}, sibling: 'kept sibling'.clone()},
  Bundle{value: Col{name: 'old'.clone()}, sibling: 'old sibling'.clone()}]
 saved := cols[0]
 assert saved.value.name.str != cols[0].value.name.str
 assert saved.sibling.str != cols[0].sibling.str
 cols[target] = Bundle{value: Col{name: 'replacement'.clone()}, sibling: 'replacement sibling'.clone()}
 assert saved.value.name == 'kept'
 assert saved.sibling == 'kept sibling'
 assert cols[target].value.name == 'replacement'
 assert cols[target].sibling == 'replacement sibling'
}
fn saved_dynamic(source int, target int) {
 mut cols := [Bundle{value: Col{name: 'kept'.clone()}, sibling: 'kept sibling'.clone()},
  Bundle{value: Col{name: 'old'.clone()}, sibling: 'old sibling'.clone()}]
 saved := cols[source]
 assert saved.value.name.str != cols[source].value.name.str
 assert saved.sibling.str != cols[source].sibling.str
 cols[target] = Bundle{value: Col{name: 'replacement'.clone()}, sibling: 'replacement sibling'.clone()}
 assert saved.value.name == 'kept'
 assert saved.sibling == 'kept sibling'
 assert cols[target].value.name == 'replacement'
 assert cols[target].sibling == 'replacement sibling'
}
fn saved_field() {
 mut cols := [Bundle{value: Col{name: 'kept'.clone()}, sibling: 'sibling'.clone()}]
 saved := cols[0].value
 assert cols[0].sibling == 'sibling'
 cols[0] = Bundle{value: Col{name: 'replacement'.clone()}, sibling: 'new sibling'.clone()}
 assert saved.name == 'kept'
 assert cols[0].sibling == 'new sibling'
}
fn saved_fixed_field() {
 mut cols := [Bundle{value: Col{name: 'kept'.clone()}, sibling: 'sibling'.clone()}]!
 saved := cols[0].value
 assert cols[0].sibling == 'sibling'
 cols[0] = Bundle{value: Col{name: 'replacement'.clone()}, sibling: 'new sibling'.clone()}
 assert saved.name == 'kept'
 assert cols[0].sibling == 'new sibling'
}
fn copy_slot(mut cols []Col, source int, target int) {
 cols[target] = cols[source]
}
fn borrowed_slots() {
 mut cols := [Col{name: 'kept'.clone()}, Col{name: 'old'.clone()}]
 copy_slot(mut cols, 0, 1)
 assert cols[0].name == 'kept'
 assert cols[1].name == 'kept'
 assert cols[0].name.str != cols[1].name.str
}
fn borrowed_self() {
 mut cols := [Col{name: 'kept'.clone()}]
 copy_slot(mut cols, 0, 0)
 assert cols[0].name == 'kept'
}
fn custom_destructor() {
 mut values := [Tracked{1}]
 values[0] = Tracked{2}
 // Custom Drop replacement retains its existing conservative behavior.
 assert unsafe { dropped } == 0
}
fn custom_same_slot(index int) {
 mut values := [Tracked{1}]
 values[index] = values[index]
 assert values[index].id == 1
}
fn custom_nested_same_slot(index int) {
 mut values := [CustomBundle{value: Tracked{1}}]
 values[index] = values[index]
 assert values[index].value.id == 1
}
fn cloned_custom_field() {
 values := [CloneableBundle{value: Cloneable{text: 'resource'.clone()}}]
 saved := values[0].value
 assert saved.text == 'resource'
 assert values[0].value.text == 'resource'
 assert saved.text.str != values[0].value.text.str
}
@[manualfree]
fn manual() {
 mut cols := [Col{name: 'old'.clone()}]
 // Saving the whole element would clone the string. Keep the original buffer instead.
 old := cols[0].name.str
 eprintln('BEGIN manual')
 cols[0] = Col{name: 'new'.clone()}
 eprintln('END manual')
 assert cols[0].name == 'new'
 eprintln('BEGIN manual_cleanup')
 // The original clone was allocated above and the manual overwrite left it live.
 unsafe {
  free(old)
  cols.free()
 }
 eprintln('END manual_cleanup')
}
fn main() {
 replacements(3)
 nested()
 fixed()
 evaluated_once()
 base_evaluated_once()
 replacement_order()
 manual()
 eprintln('BEGIN assoc')
 assoc_update()
 eprintln('END assoc')
 eprintln('BEGIN assoc_parens')
 assoc_parenthesized(0)
 eprintln('END assoc_parens')
 eprintln('BEGIN assoc_other')
 assoc_other_slot(0, 1)
 eprintln('END assoc_other')
 eprintln('BEGIN retained')
 retained_field(0)
 eprintln('END retained')
 eprintln('BEGIN conditional')
 conditional_field(0, true)
 eprintln('END conditional')
 eprintln('BEGIN conditional_fresh')
 conditional_field(0, false)
 eprintln('END conditional_fresh')
 eprintln('BEGIN matched')
 matched_field(0, true)
 eprintln('END matched')
 eprintln('BEGIN matched_fresh')
 matched_field(0, false)
 eprintln('END matched_fresh')
 eprintln('BEGIN self')
 same_slot(0)
 eprintln('END self')
 eprintln('BEGIN moved')
 moved_slot(0, 1)
 eprintln('END moved')
 eprintln('BEGIN static_moved')
 static_moved_slot()
 eprintln('END static_moved')
 eprintln('BEGIN saved_static_same')
 saved_static(0)
 eprintln('END saved_static_same')
 eprintln('BEGIN saved_static_distinct')
 saved_static(1)
 eprintln('END saved_static_distinct')
 eprintln('BEGIN saved_dynamic_same')
 saved_dynamic(0, 0)
 eprintln('END saved_dynamic_same')
 eprintln('BEGIN saved_dynamic_distinct')
 saved_dynamic(0, 1)
 eprintln('END saved_dynamic_distinct')
 eprintln('BEGIN saved_field')
 saved_field()
 eprintln('END saved_field')
 eprintln('BEGIN saved_fixed_field')
 saved_fixed_field()
 eprintln('END saved_fixed_field')
 eprintln('BEGIN borrowed')
 borrowed_slots()
 eprintln('END borrowed')
 eprintln('BEGIN borrowed_self')
 borrowed_self()
 eprintln('END borrowed_self')
 custom_destructor()
 assert unsafe { dropped } == 1
 custom_same_slot(0)
 assert unsafe { dropped } == 2
 custom_nested_same_slot(0)
 assert unsafe { dropped } == 3
 cloned_custom_field()
}
"

const autofree_noncloneable_array_field_source = r"module main

struct Resource {
 id int
}
fn (value &Resource) free() {
 assert value.id == 1
}
struct Container {
 value Resource
}
struct Wrapper {
 value Resource
}
struct NestedContainer {
 value Wrapper
}
fn direct_copy() {
 values := [Container{value: Resource{1}}]
 saved := values[0].value
 assert saved.id == 1
}
fn nested_copy() {
 values := [NestedContainer{value: Wrapper{value: Resource{1}}}]
 saved := values[0].value
 assert saved.value.id == 1
}
fn main() {
 direct_copy()
 nested_copy()
}
"

fn run_array_replacement_command(args []string) os.Result {
	return os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none', ...args])
}

fn run_array_replacement_commands(commands [][]string) []os.Result {
	mut jobs := []thread os.Result{cap: commands.len}
	for command in commands {
		jobs << spawn run_array_replacement_command(command)
	}
	return jobs.wait()
}

fn test_autofree_releases_replaced_array_elements() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_replacement_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_replacement_source)!
	mut sanitizer_args := []string{}
	if os.getenv('V_TEST_AUTOFREE_ARRAY_SANITIZE') == '1' {
		sanitizer_args = ['-cc', 'clang', '-cflags', '-fsanitize=address -g -fno-omit-frame-pointer',
			'-ldflags', '-fsanitize=address']
	}
	modes := [['-no-parallel'], []string{}]
	mut commands := [][]string{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		commands << ['-d', 'trace_free', ...sanitizer_args, ...mode, '-o', output, 'run', source]
	}
	for i, out in run_array_replacement_commands(commands) {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert !out.output.contains('double string.free()'), out.output
		// Reads from owned arrays clone each string. Count those copies as well
		// as the original elements, replacements and dynamic array backing store.
		for region, expected in {
			'replacements':           3
			'nested':                 4
			'fixed':                  1
			'evaluated_once':         1
			'base_evaluated_once':    1
			'manual':                 0
			'manual_cleanup':         3
			'assoc':                  5
			'assoc_parens':           3
			'assoc_other':            4
			'retained':               3
			'conditional':            3
			'conditional_fresh':      3
			'matched':                3
			'matched_fresh':          3
			'self':                   3
			'moved':                  5
			'static_moved':           5
			'saved_static_same':      9
			'saved_static_distinct':  9
			'saved_dynamic_same':     9
			'saved_dynamic_distinct': 9
			'saved_field':            6
			'saved_fixed_field':      5
			'borrowed':               4
			'borrowed_self':          3
		} {
			assert out.output.contains('BEGIN ${region}\n'), out.output
			assert out.output.contains('END ${region}\n'), out.output
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

fn test_autofree_rejects_noncloneable_array_field_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_field_rejection_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_noncloneable_array_field_source)!
	out := run_array_replacement_command(['-o', os.join_path(root, 'program'), source])
	assert out.exit_code != 0, out.output
	lines := out.output.split_into_lines()
	for typ in ['Resource', 'Wrapper'] {
		expected := 'cannot copy borrowed `${typ}` value'
		assert lines.any(it.contains(expected) && it.contains('has no compatible `clone()` method')), 'missing diagnostic for ${typ}: ${out.output}'
	}
}

// The slice of a fixed array copies the elements shallowly, so releasing the slice
// must leave the strings, which the fixed array still owns, alone.
const autofree_fixed_array_slice_owner_source = r"struct Named {
	name string
}

struct Holder {
mut:
	items []string
}

fn mk(i int) string {
	return 'value-${i}-heap'
}

fn check(values [3]string) {
	for i in 0 .. 3 {
		assert values[i] == 'value-${i + 1}-heap'
	}
}

fn total(values []string) int {
	mut sum := 0
	for value in values {
		sum += value.len
	}
	return sum
}

fn iterated() {
	values := [mk(1), mk(2), mk(3)]!
	mut sum := 0
	for value in values[..2] {
		sum += value.len
	}
	assert sum == 24
	check(values)
}

fn cloned() {
	values := [mk(1), mk(2), mk(3)]!
	copy := values[..].clone()
	assert copy.len == 3
	assert copy[2] == values[2]
	check(values)
}

fn reassigned() {
	values := [mk(1), mk(2), mk(3)]!
	mut part := values[..1]
	part = values[1..]
	assert part[0] == 'value-2-heap'
	part = values#[-1..]
	assert part[0] == 'value-3-heap'
	alias := part
	assert alias[0] == 'value-3-heap'
	check(values)
}

fn passed() {
	values := [mk(1), mk(2), mk(3)]!
	assert total(values[1..]) == 24
	assert total(values#[..-1]) == 24
	check(values)
}

fn returned_part() []string {
	values := [mk(1), mk(2), mk(3)]!
	part := values[1..]
	check(values)
	return part
}

fn returned() {
	part := returned_part()
	assert part.len == 2
	assert part[0] == 'value-2-heap'
	assert part[1] == 'value-3-heap'
}

fn stored() {
	values := [mk(1), mk(2), mk(3)]!
	mut holder := Holder{
		items: values[..2]
	}
	assert holder.items[1] == 'value-2-heap'
	holder.items = values[2..]
	assert holder.items[0] == 'value-3-heap'
	mut nested := [][]string{}
	nested << values[1..]
	assert nested[0][0] == 'value-2-heap'
	check(values)
}

fn appended() {
	values := [mk(1), mk(2), mk(3)]!
	mut part := values[..2]
	part << mk(4)
	assert part.len == 3
	assert part[0] == 'value-1-heap'
	assert part[2] == 'value-4-heap'
	mut joined := []string{}
	joined << values[1..]
	assert joined[1] == 'value-3-heap'
	check(values)
}

fn structs() {
	values := [Named{mk(1)}, Named{mk(2)}]!
	mut sum := 0
	for value in values[..] {
		sum += value.name.len
	}
	part := values[1..]
	assert sum == 24
	assert part[0].name == 'value-2-heap'
	assert values[0].name == 'value-1-heap'
	assert values[1].name == 'value-2-heap'
}

fn numbers() []int {
	values := [1, 2, 3]!
	part := values[1..]
	alias := part
	assert alias[0] + part[1] == 5
	mut kept := [][]int{}
	kept << part
	assert kept[0] == [2, 3]
	return part
}

fn main() {
	iterated()
	cloned()
	reassigned()
	passed()
	returned()
	stored()
	appended()
	structs()
	assert numbers() == [2, 3]
	println('ok')
}
"

fn test_autofree_fixed_array_slice_leaves_elements_to_the_array() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fixed_array_slice_owner_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fixed_array_slice_owner_source)!
	mut sanitizer_args := []string{}
	if os.getenv('V_TEST_AUTOFREE_ARRAY_SANITIZE') == '1' {
		sanitizer_args = ['-cc', 'clang', '-cflags', '-fsanitize=address -g -fno-omit-frame-pointer',
			'-ldflags', '-fsanitize=address']
	}
	modes := [['-no-parallel'], []string{}]
	mut commands := [][]string{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		commands << ['-no-memory-limit', ...sanitizer_args, ...mode, '-o', output, 'run', source]
	}
	// The buffer that a slice of a fixed array allocates is not released under -autofree.
	// Turn off leak detection for this program only; use-after-free and double free still fail.
	old_asan_options := os.getenv_opt('ASAN_OPTIONS')
	asan_options := if old := old_asan_options { '${old}:detect_leaks=0' } else { 'detect_leaks=0' }
	os.setenv('ASAN_OPTIONS', asan_options, true)
	defer {
		if old := old_asan_options {
			os.setenv('ASAN_OPTIONS', old, true)
		} else {
			os.unsetenv('ASAN_OPTIONS')
		}
	}
	for i, out in run_array_replacement_commands(commands) {
		assert out.exit_code == 0, '${modes[i]}: ${out.output}'
		// The compiler prints notices about implicit slice copies first.
		assert out.output.trim_space().ends_with('\nok'), '${modes[i]}: ${out.output}'
	}
}
