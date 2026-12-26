// vtest ownership
import os

// An immutable alias of a returned local must not take over its storage.
const alias_return_source = 'fn title(k int) string {
	name := "item \${k}"
	shown := name
	println(shown)
	return name
}

fn main() {
	println(title(1))
}
'

fn test_autofree_string_alias_return() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_alias_return_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, alias_return_source)!
	bin := os.join_path(dir, 'main.exe')
	res := os.exec([@VEXE, '-autofree', '-gc', 'none', '-o', bin, source])
	assert res.exit_code == 0, res.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines().filter(it.trim_space() == 'item 1').len == 2, run.output
}
