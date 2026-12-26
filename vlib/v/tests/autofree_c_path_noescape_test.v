// vtest build: !windows
import os

// With -autofree, a C function that only reads its path has `@[noescape]` on its declaration,
// so a function that passes a parameter to it only reads the parameter, and the caller can
// free a temporary argument.
const autofree_c_path_noescape_source = "import os

fn new_path(i int) string {
	return 'missing/file\${i}'
}

fn try_access(path string) bool {
	return C.access(&char(path.str), 0) == 0
}

fn try_remove(path string) bool {
	return C.remove(&char(path.str)) == 0
}

fn try_rmdir(path string) bool {
	return C.rmdir(&char(path.str)) == 0
}

fn try_chdir(path string) bool {
	return C.chdir(&char(path.str)) == 0
}

fn try_chmod(path string) bool {
	return C.chmod(&char(path.str), 0o600) == 0
}

fn try_mkdir(path string) bool {
	return unsafe { C.mkdir(&char(path.str), 0o700) } == 0
}

fn try_chown(path string) bool {
	return C.chown(&char(path.str), 0, 0) == 0
}

fn try_rename(path string) bool {
	return C.rename(&char(path.str), &char(path.str)) == 0
}

fn try_symlink(path string) bool {
	return C.symlink(&char(path.str), &char(path.str)) == 0
}

fn try_link(path string) bool {
	return C.link(&char(path.str), &char(path.str)) == 0
}

fn try_fopen(path string) bool {
	return C.fopen(&char(path.str), c'r') != unsafe { nil }
}

fn try_opendir(path string) bool {
	return C.opendir(&char(path.str)) != unsafe { nil }
}

fn try_realpath(path string) bool {
	return C.realpath(&char(path.str), unsafe { nil }) != unsafe { nil }
}

fn try_stat(path string) bool {
	mut buf := C.stat{}
	return unsafe { C.stat(&char(path.str), &buf) } == 0
}

fn try_lstat(path string) bool {
	mut buf := C.stat{}
	return unsafe { C.lstat(&char(path.str), &buf) } == 0
}

fn try_utime(path string) bool {
	times := [8]u64{}
	return C.utime(&char(path.str), &C.utimbuf(voidptr(&times[0]))) == 0
}

fn try_popen(path string) bool {
	pipe := unsafe { C.popen(&char(path.str), c'r') }
	return pipe != unsafe { nil } && unsafe { C.pclose(pipe) } == 0
}

fn main() {
	os.chdir(os.args[1])!
	eprintln('BEGIN access')
	for i in 0 .. 3 {
		assert !try_access(new_path(i))
	}
	eprintln('END access')
	eprintln('BEGIN remove')
	for i in 0 .. 3 {
		assert !try_remove(new_path(i))
	}
	eprintln('END remove')
	eprintln('BEGIN rmdir')
	for i in 0 .. 3 {
		assert !try_rmdir(new_path(i))
	}
	eprintln('END rmdir')
	eprintln('BEGIN chdir')
	for i in 0 .. 3 {
		assert !try_chdir(new_path(i))
	}
	eprintln('END chdir')
	eprintln('BEGIN chmod')
	for i in 0 .. 3 {
		assert !try_chmod(new_path(i))
	}
	eprintln('END chmod')
	eprintln('BEGIN mkdir')
	for i in 0 .. 3 {
		assert !try_mkdir(new_path(i))
	}
	eprintln('END mkdir')
	eprintln('BEGIN chown')
	for i in 0 .. 3 {
		assert !try_chown(new_path(i))
	}
	eprintln('END chown')
	eprintln('BEGIN rename')
	for i in 0 .. 3 {
		assert !try_rename(new_path(i))
	}
	eprintln('END rename')
	eprintln('BEGIN symlink')
	for i in 0 .. 3 {
		assert !try_symlink(new_path(i))
	}
	eprintln('END symlink')
	eprintln('BEGIN link')
	for i in 0 .. 3 {
		assert !try_link(new_path(i))
	}
	eprintln('END link')
	eprintln('BEGIN fopen')
	for i in 0 .. 3 {
		assert !try_fopen(new_path(i))
	}
	eprintln('END fopen')
	eprintln('BEGIN opendir')
	for i in 0 .. 3 {
		assert !try_opendir(new_path(i))
	}
	eprintln('END opendir')
	eprintln('BEGIN realpath')
	for i in 0 .. 3 {
		assert !try_realpath(new_path(i))
	}
	eprintln('END realpath')
	eprintln('BEGIN stat')
	for i in 0 .. 3 {
		assert !try_stat(new_path(i))
	}
	eprintln('END stat')
	eprintln('BEGIN lstat')
	for i in 0 .. 3 {
		assert !try_lstat(new_path(i))
	}
	eprintln('END lstat')
	eprintln('BEGIN utime')
	for i in 0 .. 3 {
		assert !try_utime(new_path(i))
	}
	eprintln('END utime')
	eprintln('BEGIN popen')
	for i in 0 .. 3 {
		assert try_popen('exit \${i - i}')
	}
	eprintln('END popen')
	eprintln('BEGIN os.exists')
	for i in 0 .. 3 {
		assert !os.exists(new_path(i))
	}
	eprintln('END os.exists')
	eprintln('BEGIN os.is_file')
	for i in 0 .. 3 {
		assert !os.is_file(new_path(i))
	}
	eprintln('END os.is_file')
	eprintln('BEGIN os.is_executable')
	for i in 0 .. 3 {
		assert !os.is_executable(new_path(i))
	}
	eprintln('END os.is_executable')
	println('ok')
}
"

const c_functions = ['access', 'remove', 'rmdir', 'chdir', 'chmod', 'mkdir', 'chown', 'rename',
	'symlink', 'link', 'fopen', 'opendir', 'realpath', 'stat', 'lstat', 'utime', 'popen', 'os.exists',
	'os.is_file', 'os.is_executable']

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_c_path_noescape() {
	root := os.join_path(os.vtmp_dir(), 'autofree_c_path_noescape_${os.getpid()}')
	os.mkdir(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_c_path_noescape_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source, root])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		mut leaks := []string{}
		for name in c_functions {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, '${jobs} ${name}: ${out.output}'
			frees := r.count('free ptr:')
			if frees != allocs {
				leaks << '${name}: ${frees} of ${allocs}'
			}
		}
		assert leaks == [], jobs
	}
}
