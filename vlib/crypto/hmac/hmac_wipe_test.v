// vtest build: !sanitized_job?
import os

// build_prog builds `prog` with `flags` into `dir` and returns the program's path.
fn build_prog(dir string, name string, flags []string, prog string) string {
	exe := os.join_path(dir, name)
	mut build := [@VEXE]
	build << flags
	build << ['-o', exe, prog]
	built := os.exec(build)
	assert built.exit_code == 0, '${name}: ${built.output}'
	return exe
}

// After `wipe` through one copy of an `Hmac` value, every copy must stop the program, not go on
// with wiped or released state, in every memory mode. An `Hmac` that `new_hmac` did not make
// stops it too, and wiping copies more than once does nothing.
fn test_hmac_used_after_wipe_panics() {
	// Ignore the caller's VFLAGS, so that each memory mode below is the one that runs.
	os.unsetenv('VFLAGS')
	prog := os.join_path(@DIR, 'testdata', 'use_after_wipe.vv')
	// Each build gets its own file, so that test runs at the same time do not share one.
	dir := os.join_path(os.vtmp_dir(), 'hmac_use_after_wipe_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	modes := {
		'default':   []string{}
		'gc_none':   ['-gc', 'none']
		'prealloc':  ['-prealloc', '-gc', 'none']
		'autofree':  ['-autofree']
		'ownership': ['-ownership']
	}
	for mode, flags in modes {
		exe := build_prog(dir, mode, flags, prog)
		for row in ['copy_write', 'orig_sum', 'copy_reset', 'copy_size', 'zero_write'] {
			res := os.exec([exe, row])
			assert res.exit_code != 0, '${mode} ${row}: ${res.output}'
			assert res.output.contains('hmac: used after wipe'), '${mode} ${row}: ${res.output}'
			assert !res.output.contains('used:'), '${mode} ${row}: ${res.output}'
		}
		both := os.exec([exe, 'both'])
		assert both.exit_code == 0 && both.output.contains('both wiped'), '${mode} both: ${both.output}'
	}
}
