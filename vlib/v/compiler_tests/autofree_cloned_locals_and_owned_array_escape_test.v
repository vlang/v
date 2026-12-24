import arrays.parallel
import os

const autofree_modes = [['-no-parallel'], []string{}]

fn run_autofree_modes(source string, define string, extra_args []string) []os.Result {
	return parallel.amap(autofree_modes, fn [source, define, extra_args] (mode []string) os.Result {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		output := os.join_path(os.dir(source), name)
		return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', define, ...mode, ...extra_args, '-o', output, 'run', source])
	}, workers: 2)
}

const autofree_if_return_cloned_locals_source = r"fn own(s string) string {
	return s.clone()
}

fn forwarded(s string) string {
	return own(s)
}

fn compare(a string, b string) int {
	x := own(a)
	y := own(b)
	return if x < y { -1 } else { 1 }
}

fn assigned(a string, b string) int {
	x := own(a)
	y := own(b)
	result := if x < y { -1 } else { 1 }
	return result
}

fn chained(a string, b string) int {
	x := own(a)
	y := own(b)
	return if x < y { -1 } else if x == y { 0 } else { 1 }
}

fn nested(a string, b string) int {
	x := forwarded(a)
	y := forwarded(b)
	return if x < y { -1 } else { if x == y { 0 } else { 1 } }
}

fn returned_copy(s string) string {
	return s
}

fn borrowed_condition(a string, b string) int {
	return if a < b { -1 } else { 1 }
}

fn copied_condition(a string, b string) int {
	x := returned_copy(a)
	y := returned_copy(b)
	return if x < y { -1 } else { 1 }
}

fn main() {
	eprintln('BEGIN compare')
	assert compare('ab4444', 'c') == -1
	assert compare('c', 'ab4444') == 1
	eprintln('END compare')
	eprintln('BEGIN assigned')
	assert assigned('ab4444', 'c') == -1
	assert assigned('c', 'ab4444') == 1
	eprintln('END assigned')
	eprintln('BEGIN chained')
	assert chained('a', 'b') == -1
	assert chained('b', 'b') == 0
	assert chained('c', 'b') == 1
	eprintln('END chained')
	eprintln('BEGIN nested')
	assert nested('a', 'b') == -1
	assert nested('b', 'b') == 0
	assert nested('c', 'b') == 1
	eprintln('END nested')
	left := 'left'.clone()
	right := 'right'.clone()
	eprintln('BEGIN caller')
	assert compare(left, right) == -1
	assert compare(right, left) == 1
	assert left == 'left'
	assert right == 'right'
	eprintln('END caller')
	eprintln('BEGIN borrowed')
	assert borrowed_condition(left, right) == -1
	assert borrowed_condition(right, left) == 1
	assert left == 'left'
	assert right == 'right'
	eprintln('END borrowed')
	eprintln('BEGIN copied')
	assert copied_condition(left, right) == -1
	assert copied_condition(right, left) == 1
	assert left == 'left'
	assert right == 'right'
	eprintln('END copied')
}
"

fn test_autofree_if_return_frees_cloned_locals_after_the_condition() {
	root := os.join_path(os.vtmp_dir(), 'autofree_if_return_cloned_locals_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_if_return_cloned_locals_source)!
	for i, out in run_autofree_modes(source, 'trace_free', []string{}) {
		mode := autofree_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'compare':  4
			'assigned': 4
			'chained':  6
			'nested':   6
			'caller':   4
			'borrowed': 0
			'copied':   4
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

// Elements of owned local arrays (map, filter and literal results) that are returned,
// stored in an outer variable, appended to another array or kept in a global, directly or
// through a parameter, must stay live after the local array is released, and no block may
// be freed twice.
fn test_autofree_owned_array_elements_outlive_the_array() {
	root := os.join_path(os.vtmp_dir(), 'autofree_owned_array_escape_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_owned_array_escape.vv'),
		source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	for i, out in run_autofree_modes(source, 'track_heap', extra_args) {
		mode := autofree_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${mode}: ${out.output}'
	}
}
