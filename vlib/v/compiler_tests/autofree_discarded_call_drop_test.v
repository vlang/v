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
	mut commands := [][]string{}
	for flags in [['-autofree'], ['-ownership', '-autofree']] {
		for mode in [['-no-parallel'], []string{}] {
			output := os.join_path(root, 'program_${commands.len}')
			commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc',
				'none', ...flags, ...mode, '-o', output, 'run', source]
		}
	}
	mut jobs := []thread os.Result{cap: commands.len}
	for command in commands {
		jobs << spawn os.exec(command)
	}
	for i, out in jobs.wait() {
		assert out.exit_code == 0, '${commands[i]}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${commands[i]}: ${out.output}'
	}
}
