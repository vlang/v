module c

import os
import v.cmdexec

const startup_test_vexe = @VEXE

// generate_c compiles `source` with the given arguments and returns the
// generated C, so the entry-point matrix is checked on real output.
fn generate_c(target_args []string, source string) string {
	dir := os.join_path(os.vtmp_dir(), 'v_startup_test_${os.getpid()}_${target_args.join('_')}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	file := os.join_path(dir, 'main.v')
	os.write_file(file, source) or { panic(err) }
	out := os.join_path(dir, 'main.c')
	mut args := target_args.clone()
	args << ['-o', out, file]
	res := cmdexec.run(startup_test_vexe, args)
	assert res.exit_code == 0, res.output
	return os.read_file(out) or { panic(err) }
}

fn test_generated_startup_matrix() {
	source := "fn main() {\n\tprintln('hi')\n}\n"
	// A freestanding executable gets exactly one process entry, per target.
	for arch in ['amd64', 'arm64'] {
		code := generate_c(['-os', 'linux', '-arch', arch, '-freestanding'], source)
		assert code.count('_start:') == 1, code
	}
	// Hosted builds keep the CRT entry.
	assert generate_c([], source).count('_start:') == 0
	// So do library, object and explicitly disabled startup builds.
	assert generate_c(['-shared'], source).count('_start:') == 0
	assert generate_c(['-os', 'linux', '-arch', 'amd64', '-freestanding', '-d', 'v_bare_no_startup'], source).count('_start:') == 0
}
