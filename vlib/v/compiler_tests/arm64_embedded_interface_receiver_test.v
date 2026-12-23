module main

import os
import v.cmdexec

fn test_arm64_mut_interface_method_on_later_embed() {
	$if !(macos && arm64) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'arm64_embedded_receiver_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Padding {
	x i64
}

struct Counter {
mut:
	value int
}

struct Holder {
	Padding
	Counter
}

fn (mut c Counter) increment() {
	c.value++
}

interface Incrementer {
mut:
	increment()
}

fn main() {
	mut holder := Holder{x: 7}
	mut counter := Incrementer(&holder)
	counter.increment()
	println(holder.x)
	println(holder.value)
}
')!
	for index, flags in [['-b', 'arm64'], ['-prod', '-b', 'arm64']] {
		output := os.join_path(root, 'main_${index}')
		mut build := flags.clone()
		build << ['-w', '-nocache', '-o', output, source]
		compiled := cmdexec.run(@VEXE, build)
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run(output, []string{})
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '7\n1', run.output
	}
}
