// vtest ownership
import os

// A conditional with one fresh arm and one borrowed string view must stay a borrow,
// so dropping its result cannot free the view's source.
const conditional_view_source = 'fn pick(s string, b bool) string {
	raw := unsafe { s.substr_unsafe(0, 3) }
	value := if b { raw.replace("a", "b") } else { raw }
	return value.clone()
}

fn main() {
	n := 1
	s := "abc \${n}"
	println(pick(s, false))
	println(pick(s, true))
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
	res := os.exec([@VEXE, '-autofree', '-gc', 'none', '-o', bin, source])
	assert res.exit_code == 0, res.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.contains('abc'), run.output
	assert run.output.contains('bbc'), run.output
	assert run.output.contains('abc 1'), run.output
}
