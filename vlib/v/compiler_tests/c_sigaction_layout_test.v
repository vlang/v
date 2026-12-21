import os
import time
import v.cmdexec

const sigaction_program = "import os

fn on_usr2(_sig int) {}

fn main() {
	mut sa := C.sigaction{}
	sa.sa_handler = on_usr2
	sa.sa_flags = 0
	if C.sigaction(i32(os.Signal.usr2), &sa, unsafe { nil }) != 0 {
		panic('install failed')
	}
	mut old := C.sigaction{}
	old.sa_flags = 77
	if C.sigaction(i32(os.Signal.usr2), unsafe { nil }, &old) != 0 {
		panic('query failed')
	}
	// The libc writes the handler and flags at its own offsets.
	if voidptr(old.sa_handler) != voidptr(on_usr2) || old.sa_flags == 77 {
		panic('C.sigaction does not match the libc layout')
	}
	println('sigaction ok')
}
"

// C.sigaction must be a complete struct with the libc layout in the single unit,
// module-cache and parallel C compile paths alike.
fn test_c_sigaction_builds_and_matches_the_libc_layout() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'c_sigaction_layout_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, sigaction_program)!
	binary := os.join_path(root, 'program')
	for flags in [[]string{}, ['-parallel-cc'], ['-cc', 'cc'], ['-cc', 'cc', '-parallel-cc']] {
		mut args := flags.clone()
		args << ['-o', binary, source]
		built := cmdexec.run(@VEXE, args)
		assert built.exit_code == 0, '${flags}: ${built.output}'
		run := cmdexec.run(binary, []string{})
		assert run.exit_code == 0, '${flags}: ${run.output}'
		assert run.output.trim_space() == 'sigaction ok', '${flags}'
		os.rm(binary) or {}
	}
}
