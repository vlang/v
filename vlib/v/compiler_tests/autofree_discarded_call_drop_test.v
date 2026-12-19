import os

const discarded_call_source = "@[has_globals]
module main

__global dropped = 0

struct Res {
	id int
}

fn (r &Res) free() {
	unsafe { dropped++ }
}

fn work() Res {
	return Res{id: 1}
}

fn main() {
	work()
	assert unsafe { dropped } == 1
	_ = work()
	assert unsafe { dropped } == 2
	_ := work()
	assert unsafe { dropped } == 3
	println('ok')
}
"

fn test_autofree_discarded_call_results_are_released() ! {
	root := os.join_path(os.vtmp_dir(), 'autofree_discarded_call_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, discarded_call_source)!
	for flags in [['-autofree'], ['-ownership', '-autofree']] {
		for mode in [['-no-parallel'], []string{}] {
			out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', ...flags, ...mode, 'run', source])
			assert out.exit_code == 0, '${flags} ${mode}: ${out.output}'
			assert out.output.trim_space() == 'ok', '${flags} ${mode}: ${out.output}'
		}
	}
}
