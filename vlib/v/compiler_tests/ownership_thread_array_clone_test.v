// vtest ownership
import os

// A `[]thread T` whose payload type lives in another module needs its default
// clone helper emitted for both -ownership and -autofree.
const thread_array_source = 'import strings

fn work(n int) strings.Builder {
	mut sb := strings.new_builder(10)
	sb.write_string("part \${n}")
	return sb
}

fn main() {
	mut jobs := []thread strings.Builder{}
	jobs << spawn work(1)
	jobs << spawn work(2)
	println(jobs.wait().len)
}
'

fn test_ownership_thread_array_clone() {
	dir := os.join_path(os.vtmp_dir(), 'ownership_thread_array_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, thread_array_source)!
	flags := ['-ownership', '-autofree']
	binaries := flags.map(os.join_path(dir, 'main${it}.exe'))
	mut builds := []thread os.Result{}
	for i, flag in flags {
		builds << spawn os.exec([@VEXE, flag, '-o', binaries[i], source])
	}
	for i, res in builds.wait() {
		flag := flags[i]
		assert res.exit_code == 0, '${flag}: ${res.output}'
		run := os.exec([binaries[i]])
		assert run.exit_code == 0, '${flag}: ${run.output}'
		assert run.output.trim_space() == '2', '${flag}: ${run.output}'
	}
}
