module eval

import os
import v.parser

const review_container_program = '
struct ReviewHolder {
mut:
	items []int
}

fn (holder &ReviewHolder) view() []int {
	return holder.items
}

fn review_first_of(view []int, mut owner []int) int {
	owner[1] = 9
	return view[0]
}

fn review_container_values() []int {
	mut owner := [0, 1, 2, 3]
	seen := review_first_of(owner[1..3], mut owner)
	mut holder := ReviewHolder{items: [1, 2]}
	view := holder.view()
	holder.items[0] = 9
	original := [[1, 2], [3, 4]]
	mut copied := original.clone()
	copied[0][0] = 9
	return [seen, view[0], original[0][0]]
}

fn review_deep_clone_values() []int {
	original := [[[0]], [[1, 2], [3, 4]], [[5, 6]]]
	mut copied := original[1..2].clone()
	copied[0][0][0] = 9
	copied[0] << [7]
	return [original[1][0][0], original[1].len, copied[0][0][0], copied[0].len]
}

fn review_clone_field_values() []int {
	holders := [ReviewHolder{items: [1, 2]}]
	mut copied_holders := holders.clone()
	copied_holders[0].items[0] = 9
	maps := [{"one": 1}]
	mut copied_maps := maps.clone()
	copied_maps[0]["one"] = 7
	return [holders[0].items[0], maps[0]["one"]]
}

fn review_plain_slice_values() []int {
	mut original := [1, 2, 3]
	mut copied := original[1..]
	copied[0] = 8
	original[2] = 9
	return [original[1], copied[1]]
}

fn review_unsafe_slice_values() []int {
	mut original := [1, 2, 3]
	mut view := unsafe { original[1..] }
	view[0] = 8
	original[2] = 9
	return [original[1], view[1]]
}

type ReviewRow = []int
type ReviewFixed = [2]int
type ReviewMatrix = [][]int

struct ReviewCloneHolder {
mut:
	inline [2]int
	items []int
}

fn review_clone_boundaries() []int {
	fixed := [[1, 2]!]
	mut copied_fixed := fixed.clone()
	copied_fixed[0][0] = 9
	nested := [[[1, 2], [3, 4]]!]
	mut copied_nested := nested.clone()
	copied_nested[0][0][0] = 9
	copied_nested[0][1] = [7]
	rows := [ReviewRow([1, 2])]
	mut copied_rows := rows.clone()
	copied_rows[0][0] = 9
	aliased_fixed := [ReviewFixed([1, 2]!)]
	mut copied_aliased_fixed := aliased_fixed.clone()
	copied_aliased_fixed[0][0] = 9
	matrix := ReviewMatrix([[1, 2]])
	mut copied_matrix := matrix.clone()
	copied_matrix[0][0] = 9
	holders := [ReviewCloneHolder{inline: [1, 2]!, items: [3, 4]}]
	mut copied_holders := holders.clone()
	copied_holders[0].inline[0] = 9
	copied_holders[0].items[0] = 8
	return [fixed[0][0], nested[0][0][0], nested[0][1][0], nested[0][1].len,
		rows[0][0], aliased_fixed[0][0], matrix[0][0], holders[0].inline[0], holders[0].items[0]]
}

fn review_if_map(values map[string]int) map[string]int {
	return if values.len > 0 { values } else { map[string]int{} }
}

fn review_match_map(values map[string]int) map[string]int {
	return match values.len {
		1 { values }
		else { map[string]int{} }
	}
}

fn review_option_map(values map[string]int) ?map[string]int {
	return values
}

fn review_result_map(values map[string]int) !map[string]int {
	return values
}

fn review_missing_map() ?map[string]int {
	return none
}

fn review_map_values() []int {
	mut values := {"one": 1}
	if_view := review_if_map(values)
	match_view := review_match_map(values)
	option_view := review_option_map(values) or { map[string]int{} }
	result_view := review_result_map(values) or { map[string]int{} }
	fallback_view := review_missing_map() or { values }
	values["one"] = 9
	return [if_view["one"], match_view["one"], option_view["one"], result_view["one"],
		fallback_view["one"]]
}
'

fn run_review_container_program(args []string) string {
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

fn test_eval_review_container_storage_matches_native_and_comptime() ! {
	dir := os.join_path(os.vtmp_dir(), 'eval_review_container_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	runtime_main := '
fn main() {
	println(review_container_values())
	println(review_deep_clone_values())
	println(review_clone_field_values())
	println(review_plain_slice_values())
	println(review_unsafe_slice_values())
	println(review_clone_boundaries())
	println(review_map_values())
}
'
	comptime_main := '
fn main() {
	assert review_container_values() == \$comptime(review_container_values())
	assert review_deep_clone_values() == \$comptime(review_deep_clone_values())
	assert review_clone_field_values() == \$comptime(review_clone_field_values())
	assert review_plain_slice_values() == \$comptime(review_plain_slice_values())
	assert review_unsafe_slice_values() == \$comptime(review_unsafe_slice_values())
	assert review_clone_boundaries() == \$comptime(review_clone_boundaries())
	assert review_map_values() == \$comptime(review_map_values())
	println(review_container_values())
	println(review_deep_clone_values())
	println(review_clone_field_values())
	println(review_plain_slice_values())
	println(review_unsafe_slice_values())
	println(review_clone_boundaries())
	println(review_map_values())
}
'
	os.write_file(path, review_container_program + comptime_main)!
	compiled := run_review_container_program(['-meta', '-no-parallel', '-no-prealloc', '-cc',
		@CCOMPILER, '-gc', 'none', 'run', path])
	assert compiled == '[9, 9, 1]\n[1, 2, 9, 3]\n[9, 7]\n[2, 3]\n[8, 9]\n[1, 9, 3, 2, 1, 1, 1, 1, 8]\n[9, 9, 9, 9, 9]\n'
	mut runtime := create()
	runtime.run_text(review_container_program + runtime_main)!
	assert runtime.stdout() == compiled
	// Exercise the checked runtime path as well as the direct evaluator.
	os.write_file(path, review_container_program + runtime_main)!
	interpreted := run_review_container_program(['-gc', 'none', '-b', 'eval', 'run', path])
	assert interpreted == compiled
}

fn test_eval_review_container_storage_without_checker_metadata() ! {
	for name, expected in {
		'review_container_values':    '[9, 9, 1]'
		'review_deep_clone_values':   '[1, 2, 9, 3]'
		'review_clone_field_values':  '[9, 7]'
		'review_plain_slice_values':  '[2, 3]'
		'review_unsafe_slice_values': '[8, 9]'
		'review_clone_boundaries':    '[1, 9, 3, 2, 1, 1, 1, 1, 8]'
		'review_map_values':          '[9, 9, 9, 9, 9]'
	} {
		mut e := create()
		mut p := parser.Parser.new(&e.prefs)
		a := p.parse_text('review_container_test.v', review_container_program + '\nconst answer = ${name}()')
		e.prepare_comptime(a)!
		mut evaluated := false
		for node in a.nodes {
			if node.kind == .const_field && node.value == 'answer' {
				value := e.evaluate_comptime(a.child(&node, 0), 'main', 'review_container_test.v', 0)!
				assert e.value_string(value) == expected, name
				evaluated = true
			}
		}
		assert evaluated, name
	}
}
