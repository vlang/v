// vtest vflags: -gc vgc
// vtest build: !musl? && !sanitized_job? && !race?
// A program and a V library that it loads each have a copy of vgc. The two must not stop each
// other's collector, or take each other's signal, and closing the library must leave the program's
// copy working.
import dl
import os

const vexe = @VEXE
const data_dir = os.join_path(os.dir(@FILE), 'testdata', 'vgc_two_copies')

fn run(args []string) os.Result {
	res := os.exec(args)
	assert res.exit_code == 0, '${args}\n${res.output}'
	return res
}

fn check_two_copies(name string, host_flags []string) {
	dir := os.join_path(os.vtmp_dir(), 'vgc_two_copies_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	compile := [vexe, '-gc', 'vgc', '-cc', @CCOMPILER]
	library := os.join_path(dir, 'library')
	host := os.join_path(dir, 'host.exe')
	run([...compile, '-shared', '-o', library, os.join_path(data_dir, 'library')])
	run([...compile, ...host_flags, '-o', host, os.join_path(data_dir, 'host.c.v')])
	res := run([host, library + dl.dl_ext])
	// Also without the message that a collection was skipped.
	assert res.output.trim_space().split_into_lines() == ['one thread: lost 0', 'six threads: lost 0',
		'end']
}

fn test_a_program_and_its_library_collect_at_the_same_time() {
	$if vgc ? {
		check_two_copies('own_heaps', [])
	}
}

fn test_a_library_that_uses_the_heap_of_the_program() {
	$if vgc ?&& linux {
		check_two_copies('one_heap', ['-cflags', '-rdynamic'])
	}
}
