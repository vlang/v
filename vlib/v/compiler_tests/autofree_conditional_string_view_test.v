// vtest ownership
import os

// A conditional can produce a fresh string or borrow a view. Cleaning up the
// result must leave the source of the view intact.
const conditional_view_source = 'fn pick(s string, b bool) string {
	raw := unsafe { s.substr_unsafe(0, 3) }
	value := if b { raw.replace("a", "b") } else { raw }
	return value.clone()
}

fn nested(s string, b int) string {
	first := unsafe { s.substr_unsafe(1, 3) }
	second := unsafe { s.substr_unsafe(0, 2) }
	value := if b == 1 { first.replace("b", "z") } else if b == 2 { first } else { second }
	return value.clone()
}

fn main() {
	n := 1
	s := "abc \${n}"
	eprintln("BEGIN views")
	println(pick(s, false))
	println(pick(s, true))
	println(nested(s, 2))
	println(nested(s, 1))
	println(nested(s, 0))
	eprintln("END views")
	println(s)
}
'

fn test_autofree_conditional_string_view() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_conditional_view_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, conditional_view_source)!
	bin := os.join_path(dir, 'main.exe')
	res := os.exec([@VEXE, '-autofree', '-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc',
		'-d', 'trace_vcalloc', '-o', bin, source])
	assert res.exit_code == 0, res.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.contains('abc'), run.output
	assert run.output.contains('bbc'), run.output
	assert run.output.contains('zc'), run.output
	assert run.output.contains('abc 1'), run.output
	assert run.output.contains('BEGIN views\n') && run.output.contains('END views\n')
	trace := run.output.all_after('BEGIN views\n').all_before('END views\n')
	allocations := trace.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
	assert allocations > 0, run.output
	assert trace.count('free ptr:') == allocations, run.output
}
