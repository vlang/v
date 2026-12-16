module eval

import os
import v.flat
import v.parser
import v.token

const implicit_slice_clone_program = '
struct SliceMutableField {
mut:
	items []int
}

struct SliceImmutableField {
	items []int
}

struct SliceInlineFields {
mut:
	inline [2]int
	items []int
}

struct SliceOrderedFields {
	before int
mut:
	items []int
	after int
}

type SliceChoice = []int | string

fn slice_declaration_values() []int {
	values := [1, 2, 3, 4]
	mut copied := values[1..3]
	copied[0] = 8
	mut mutable_values := [1, 2, 3, 4]
	snapshot := mutable_values[1..3]
	mut mutable_copy := mutable_values[1..3]
	mutable_copy[0] = 7
	mutable_values[2] = 9
	return [values[1], copied[0], snapshot[0], snapshot[1], mutable_values[1],
		mutable_copy[0], mutable_copy[1]]
}

fn slice_field_values() []int {
	values := [0, 1, 2, 3]
	mut copied := SliceMutableField{items: values[1..3]}
	copied.items[0] = 9
	mut mutable_values := [0, 1, 2, 3]
	snapshot := SliceImmutableField{items: mutable_values[1..3]}
	mut mutable_copy := SliceMutableField{items: mutable_values[1..3]}
	mutable_copy.items[0] = 8
	mutable_values[2] = 7
	return [values[1], copied.items[0], snapshot.items[0], snapshot.items[1],
		mutable_values[1], mutable_copy.items[0], mutable_copy.items[1]]
}

fn slice_assoc_values() []int {
	base := SliceMutableField{items: [0]}
	immutable_base := SliceImmutableField{items: [0]}
	mut values := [0, 1, 2, 3]
	mut copied := SliceMutableField{...base, items: values[1..3]}
	snapshot := SliceImmutableField{...immutable_base, items: values[1..3]}
	copied.items[0] = 9
	values[2] = 8
	return [base.items[0], values[1], copied.items[0], copied.items[1], snapshot.items[1]]
}

fn slice_smartcast_values() []int {
	mut choice := SliceChoice([1, 2])
	mut values := []int{}
	if mut choice is []int {
		snapshot := choice[..]
		choice[0] = 9
		values << snapshot[0]
	}
	mut matched := SliceChoice([3, 4])
	match mut matched {
		[]int {
			snapshot := matched[..]
			matched[0] = 8
			values << snapshot[0]
		}
		string { values << -1 }
	}
	return values
}

fn slice_nested_values() []int {
	values := [[[1, 2]], [[3, 4]]]
	mut copied := values[..]
	copied[0][0][0] = 9
	copied[1][0] << 7
	mut mutable_values := [[1, 2], [3, 4]]
	snapshot := mutable_values[..]
	mutable_values[0][0] = 8
	return [values[0][0][0], values[1][0].len, copied[0][0][0], copied[1][0].len,
		snapshot[0][0]]
}

fn slice_append_and_shift(mut items []int) []int {
	items << 3
	snapshot := items[..]
	return [items.len, items[0] << 1, snapshot[3] << 2]
}

fn slice_shift_values() []int {
	rows := [[1, 2]]
	mut copied := rows[..]
	copied[0] << 2
	return slice_append_and_shift(mut copied[0])
}

fn slice_clone_boundaries() []int {
	values := [[1, 2]!]
	mut copied := values[..]
	copied[0][0] = 9
	holders := [SliceInlineFields{inline: [1, 2]!, items: [3, 4]}]
	mut copied_holders := holders[..]
	copied_holders[0].inline[0] = 9
	copied_holders[0].items[0] = 8
	return [values[0][0], copied[0][0], holders[0].inline[0], holders[0].items[0]]
}

fn generic_slice[T](mut values []T) []T {
	snapshot := values[1..]
	return snapshot
}

fn generic_mutable_slice[T](values T) T {
	mut copied := values[..]
	return copied
}

fn slice_generic_values() []int {
	mut values := [[1, 2], [3, 4], [5, 6]]
	mut copied := generic_slice(mut values)
	copied[0][0] = 9
	values[2][0] = 8
	immutable_values := [1, 2, 3]
	mut other_copy := generic_mutable_slice(immutable_values)
	other_copy[0] = 7
	assert generic_mutable_slice("abc") == "abc"
	return [values[1][0], values[2][0], copied[0][0], copied[1][0],
		immutable_values[0], other_copy[0]]
}

fn slice_unsafe_values() []int {
	mut values := [0, 1, 2, 3]
	mut view := unsafe { values[1..3] }
	view[0] = 7
	values[2] = 8
	unsafe {
		mut block_view := values[..2]
		block_view[0] = 6
		mut holder := SliceMutableField{items: values[2..]}
		holder.items[0] = 9
	}
	mut expression_holder := SliceMutableField{items: unsafe { values[2..] }}
	expression_holder.items[1] = 5
	return [values[0], values[1], values[2], values[3], view[0], view[1]]
}

fn slice_safe_snapshot(mut values []int) []int {
	snapshot := values[..]
	values[0] = 9
	return snapshot
}

fn slice_deferred_unsafe(mut values []int) {
	unsafe {
		defer {
			mut view := values[..]
			view[1] = 8
		}
	}
}

fn slice_unsafe_scope_values() []int {
	mut values := [1, 2]
	snapshot := unsafe { slice_safe_snapshot(mut values) }
	mut deferred := [3, 4]
	slice_deferred_unsafe(mut deferred)
	mut captured_values := [5, 6]
	read := unsafe {
		fn [mut captured_values] () []int {
			view := captured_values[..]
			captured_values[0] = 7
			return view
		}
	}
	captured := read()
	return [snapshot[0], values[0], deferred[1], captured[0]]
}

fn slice_immutable_and_string_values() []int {
	values := [0, 1, 2, 3]
	view := values[..2]
	holder := SliceImmutableField{items: values[..2]}
	unsafe {
		mut shared := values[..]
		shared[0] = 9
	}
	text := "abcd"
	mut prefix := text[..2]
	assert prefix == "ab"
	prefix = "xy"
	assert text == "abcd"
	assert prefix == "xy"
	return [values[0], view[0], holder.items[0]]
}

fn slice_loop_values() []int {
	mut rows := [[1, 2], [3, 4]]
	mut snapshots := [][]int{}
	for mut row in rows {
		snapshot := row[..]
		row[0] += 10
		snapshots << snapshot
	}
	return [rows[0][0], rows[1][0], snapshots[0][0], snapshots[1][0]]
}

fn slice_captured_values() []int {
	mut values := [1, 2, 3]
	read := fn [mut values] () []int {
		snapshot := values[1..]
		values[1] = 9
		return snapshot
	}
	return read()
}

fn slice_assignment_and_branch_values() []int {
	mut values := [0, 1, 2, 3]
	mut assigned := []int{}
	assigned = values[1..3]
	conditional := if values.len > 0 { values[1..3] } else { []int{} }
	matched := match values.len {
		4 { values[1..3] }
		else { []int{} }
	}
	mut holder := SliceMutableField{}
	holder.items = values[1..3]
	assigned[0] = 7
	values[2] = 8
	return [values[1], assigned[1], conditional[0], conditional[1],
		matched[0], matched[1], holder.items[0], holder.items[1]]
}

fn slice_source(mut calls []int) []int {
	calls << 0
	return [0, 1, 2, 3]
}

fn slice_bound(mut calls []int, value int) int {
	calls << value
	return value
}

fn slice_effect_values() []int {
	mut calls := []int{}
	mut copied := slice_source(mut calls)[slice_bound(mut calls, 1)..slice_bound(mut calls, 3)]
	copied[0] = 9
	mut holder := SliceOrderedFields{
		before: slice_bound(mut calls, 4)
		items: slice_source(mut calls)[slice_bound(mut calls, 1)..slice_bound(mut calls, 3)]
		after: slice_bound(mut calls, 5)
	}
	holder.items[0] = 8
	calls << copied[0]
	calls << holder.items[0]
	return calls
}
'

const implicit_slice_clone_expectations = {
	'slice_declaration_values':           '[2, 8, 2, 3, 2, 7, 3]'
	'slice_field_values':                 '[1, 9, 1, 2, 1, 8, 2]'
	'slice_assoc_values':                 '[0, 1, 9, 2, 2]'
	'slice_smartcast_values':             '[1, 3]'
	'slice_nested_values':                '[1, 2, 9, 3, 1]'
	'slice_shift_values':                 '[4, 2, 12]'
	'slice_clone_boundaries':             '[1, 9, 1, 8]'
	'slice_generic_values':               '[3, 8, 9, 5, 1, 7]'
	'slice_unsafe_values':                '[6, 7, 9, 5, 7, 9]'
	'slice_unsafe_scope_values':          '[1, 9, 8, 7]'
	'slice_immutable_and_string_values':  '[9, 9, 9]'
	'slice_loop_values':                  '[11, 13, 1, 3]'
	'slice_captured_values':              '[2, 3]'
	'slice_assignment_and_branch_values': '[7, 8, 7, 8, 7, 8, 7, 8]'
	'slice_effect_values':                '[0, 1, 3, 4, 0, 1, 3, 5, 9, 8]'
}

fn implicit_slice_main(check_comptime bool) string {
	mut lines := ['fn main() {']
	for name, _ in implicit_slice_clone_expectations {
		if check_comptime {
			lines << '\tassert ${name}() == \$comptime(${name}())'
		}
		lines << '\tprintln(${name}())'
	}
	lines << '}'
	return lines.join('\n')
}

fn run_implicit_slice_program(args []string) string {
	mut process := os.new_process(@VEXE)
	process.set_args(args)
	process.set_redirect_stdio()
	process.wait()
	output := process.stdout_slurp()
	diagnostics := process.stderr_slurp()
	status := process.code
	process.close()
	assert status == 0, output + diagnostics
	return output
}

fn test_eval_implicit_slice_clones_match_native_and_comptime() ! {
	dir := os.join_path(os.vtmp_dir(), 'eval_implicit_slice_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	mut expected := ''
	for _, value in implicit_slice_clone_expectations {
		expected += value + '\n'
	}
	os.write_file(path, implicit_slice_clone_program + implicit_slice_main(true))!
	compiled := run_implicit_slice_program(['-no-parallel', '-no-prealloc', '-cc', @CCOMPILER,
		'-gc', 'none', 'run', path])
	assert compiled == expected
	mut runtime := create()
	runtime.run_text(implicit_slice_clone_program + implicit_slice_main(false))!
	assert runtime.stdout() == compiled
	os.write_file(path, implicit_slice_clone_program + implicit_slice_main(false))!
	interpreted := run_implicit_slice_program(['-gc', 'none', '-b', 'eval', 'run', path])
	assert interpreted == compiled
}

fn test_eval_implicit_slice_clones_without_checker_metadata() ! {
	for name, expected in implicit_slice_clone_expectations {
		mut e := create()
		mut p := parser.Parser.new(&e.prefs)
		a := p.parse_text('implicit_slice_clone_test.v', implicit_slice_clone_program +
			'\nconst answer = ${name}()')
		e.prepare_comptime(a)!
		mut evaluated := false
		for node in a.nodes {
			if node.kind == .const_field && node.value == 'answer' {
				value := e.evaluate_comptime(a.child(&node, 0), 'main', 'implicit_slice_clone_test.v', 0)!
				assert e.value_string(value) == expected, name
				evaluated = true
			}
		}
		assert evaluated, name
	}
}

fn test_eval_lowered_slice_clone_honors_depth_without_cloning_twice() ! {
	for depth, expected in ['[9, 3, 9, 7]', '[1, 3, 9, 7]'] {
		for is_comptime in [false, true] {
			mut e := create()
			mut p := parser.Parser.new(&e.prefs)
			p.parse_text('lowered_slice_clone.v', '
fn copied_values() []int {
	mut values := [[1, 2], [3, 4]]
	mut copied := array__clone_static_to_depth(values[..], ${depth})
	copied[0][0] = 9
	copied[1] = [7]
	return [values[0][0], values[1][0], copied[0][0], copied[1][0]]
}
const answer = copied_values()
fn main() { println(copied_values()) }
')
			// Model a lowered generic body: a generated callee wraps a slice whose
			// original checker marker remains attached to the index node.
			mut generated_callees := 0
			mut marked_slices := 0
			for i, node in p.a.nodes {
				if node.kind == .ident && node.value_text() == 'array__clone_static_to_depth' {
					p.a.set_node(flat.NodeId(i), flat.Node{ ...node, pos: token.Pos{} })
					generated_callees++
				} else if node.kind == .index && node.value == 'range' {
					p.a.set_node(flat.NodeId(i), flat.Node{
						...node
						flags: node.flags | flat.node_flag_implicit_slice_clone
					})
					marked_slices++
				}
			}
			assert p.diagnostics.len == 0, p.diagnostics.str()
			assert generated_callees == 1
			assert marked_slices == 1
			if is_comptime {
				e.prepare_comptime(p.a)!
				mut evaluated := false
				for node in p.a.nodes {
					if node.kind == .const_field && node.value == 'answer' {
						value := e.evaluate_comptime(p.a.child(&node, 0), 'main',
							'lowered_slice_clone.v', 0)!
						assert e.value_string(value) == expected
						evaluated = true
					}
				}
				assert evaluated
			} else {
				e.run_files(p.a)!
				assert e.stdout() == expected + '\n'
			}
		}
	}
}

fn test_eval_source_function_named_like_lowered_array_clone_still_runs() ! {
	mut e := create()
	e.run_text('
fn array__clone_static_to_depth(values []int, depth int) []int {
	return [values[0] + depth]
}
fn main() { println(array__clone_static_to_depth([2, 3], 5)) }
')!
	assert e.stdout() == '[7]\n'
}

fn test_eval_meta_only_program_retains_lowered_generic_slice_clone_helper() ! {
	dir := os.join_path(os.vtmp_dir(), 'eval_meta_slice_helper_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, '
fn generic_copy[T](values []T) []T {
	mut copied := values[..]
	return copied
}
fn unused_generic_caller() []int {
	return generic_copy([1, 2])
}
fn answer() int { return 42 }
fn main() { println(\$comptime(answer())) }
')!
	compiled := run_implicit_slice_program(['-no-parallel', '-no-prealloc', '-cc', @CCOMPILER,
		'-gc', 'none', 'run', path])
	assert compiled == '42\n'
}
