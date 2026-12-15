module driver

import os
import v.cmdexec

// The objects that prebuild_c_link_objects builds ahead of the link loop are those that the
// loop reads, with the languages that `-x` flags give their sources.
fn test_c_link_object_jobs_follow_the_language_flags_of_the_link_loop() {
	flags := ['first.o', '-x', 'c++', 'second.o', '-D', 'third.o', '-xc', 'fourth.o', '-lm', 'fifth.o']
	jobs := c_link_object_jobs(flags, 1, 'objective-c')
	assert jobs.map(it.index) == [3, 7, 9]
	assert jobs.map(it.path) == ['second.o', 'fourth.o', 'fifth.o']
	assert jobs.map(it.language) == ['c++', 'c', 'c']
	assert c_link_object_jobs(flags, 0, '').map(it.language) == ['', 'c++', 'c', 'c']
}

// Two threads must not build one object: the lock of an object belongs to the process.
fn test_c_link_object_jobs_list_an_object_once() {
	flags := ['sub/a.o', 'b.o', '-x', 'c', 'sub/a.o', '-x', 'none', 'b.o', 'c.o']
	jobs := c_link_object_jobs(flags, 0, '')
	assert jobs.map(it.path) == ['sub/a.o', 'b.o', 'c.o']
	assert jobs.map(it.index) == [0, 1, 8]
}

// A cold build compiles the native objects of its `#flag` lines ahead of the link loop,
// several at a time, and links what it compiled.
fn test_cold_build_links_the_objects_that_it_compiles_ahead() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'c_link_object_prebuild_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	mut program := 'module main\n'
	for i in 0 .. 4 {
		os.write_file(os.join_path(root, 'part${i}.c'), 'int part${i}(void) { return ${i + 1}; }\n')!
		program += '#flag @DIR/part${i}.o\nfn C.part${i}() int\n'
	}
	program += 'fn main() {\n\tprintln(C.part0() + C.part1() + C.part2() + C.part3())\n}\n'
	source := os.join_path(root, 'main.v')
	os.write_file(source, program)!
	binary := os.join_path(root, 'main')
	mut flags := ['-cc', 'cc', '-v']
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			flags << '-glibc'
		}
	}
	built := cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-o', binary, source], root, {
		'VFLAGS':  ''
		'VJOBS':   '2'
		'VTMP':    os.join_path(root, 'tmp')
		'V3CACHE': os.join_path(root, 'cache')
	})
	assert built.exit_code == 0, built.output
	// The runtime's own objects (the GC helpers) are compiled too.
	misses := built.output.split_into_lines().filter(it.contains('C object cache misses'))
	assert misses.len == 1 && misses[0].all_after('misses').trim_space().int() >= 4, built.output
	assert cmdexec.run(binary, []).output.trim_space() == '10'
}
