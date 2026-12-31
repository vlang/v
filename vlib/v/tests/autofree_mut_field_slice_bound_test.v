import os

// With -autofree, a local that is passed as `mut` stays on the stack if the callee uses its fields
// only as the bounds of a slice, such as `items[state.n..]`.
const autofree_mut_field_slice_bound_source = "import os
struct State {
mut:
	n    int
	m    int
}
struct Own {
mut:
	n   int
	own []int
}
fn count(items []int) bool {
	return items.len == 1
}
fn text(s string) bool {
	return s.len == 1
}
fn from(items []int, mut s State) bool {
	s.m++
	return count(items[s.n..])
}
fn from_res(items []int, mut s State) !bool {
	return from(items, mut s)
}
fn upto(items []int, mut s State) bool {
	return count(items[..s.n])
}
fn upto_res(items []int, mut s State) !bool {
	return upto(items, mut s)
}
fn both(items []int, mut s State) !bool {
	return count(items[s.n..s.n + s.m])
}
fn str_bound(a string, mut s State) !bool {
	return text(a[s.n..s.n + 1])
}
fn part(items []int, mut s State) []int {
	return items[s.n..]
}
fn part_res(items []int, mut s State) ![]int {
	return part(items, mut s)
}
fn own_part(mut s Own) []int {
	return s.own[s.n..]
}
fn r_from(items []int) ! { mut s := State{n: 1} 
	assert from_res(items, mut s)!
	assert s.m == 1
}
fn r_upto(items []int) ! { mut s := State{n: 1}
	assert upto_res(items, mut s)!
}
fn r_both(items []int) ! { mut s := State{n: 1, m: 1}
	assert both(items, mut s)!
}
fn r_str(a string) ! { mut s := State{n: 1}
	assert str_bound(a, mut s)!
}
fn r_part(items []int) ! { mut s := State{n: 1}
	assert part_res(items, mut s)! == [2]
}
fn r_own() { mut s := Own{n: 1, own: [4, 5, 6]}
	a := own_part(mut s)
	s.own[1] = 9
	assert a[1] == 6
}
fn main() {
	items := [1, 2]
	a := 'ab'.repeat(os.args.len)
	eprintln('BEGIN from')
	for _ in 0 .. 3 { r_from(items)! }
	eprintln('END from')
	eprintln('BEGIN upto')
	for _ in 0 .. 3 { r_upto(items)! }
	eprintln('END upto')
	eprintln('BEGIN both')
	for _ in 0 .. 3 { r_both(items)! }
	eprintln('END both')
	eprintln('BEGIN str')
	for _ in 0 .. 3 { r_str(a)! }
	eprintln('END str')
	eprintln('BEGIN part')
	for _ in 0 .. 3 { r_part(items)! }
	eprintln('END part')
	eprintln('BEGIN own')
	for _ in 0 .. 3 { r_own() }
	eprintln('END own')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_mut_field_slice_bound() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mut_field_slice_bound_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mut_field_slice_bound_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['from', 'upto', 'both', 'str'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
