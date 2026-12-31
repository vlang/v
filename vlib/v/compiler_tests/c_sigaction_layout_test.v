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
	// Pair a regular build with a parallel C build for each compiler.
	for i, compiler in [[]string{}, ['-cc', 'cc']] {
		modes := [compiler, [...compiler, '-parallel-cc']]
		base := os.join_path(root, 'program_${i}')
		binaries := [base, base + '_parallel']
		mut builds := []thread os.Result{}
		for j, flags in modes {
			builds << spawn cmdexec.run(@VEXE, [...flags, '-o', binaries[j], source])
		}
		for j, built in builds.wait() {
			flags := modes[j]
			assert built.exit_code == 0, '${flags}: ${built.output}'
			run := cmdexec.run(binaries[j], []string{})
			assert run.exit_code == 0, '${flags}: ${run.output}'
			assert run.output.trim_space() == 'sigaction ok', '${flags}'
		}
	}
}
