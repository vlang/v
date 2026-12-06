module main

import os
import time

fn test_cache_restart_cleans_its_first_build_directory() ! {
	root := os.join_path(os.vtmp_dir(), 'cache_restart_cleanup_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	with_os := os.join_path(root, 'with_os.v')
	plain := os.join_path(root, 'plain.v')
	script := os.join_path(root, 'script.vsh')
	os.write_file(with_os, 'import os\nfn main() { println(os.args.len) }\n')!
	os.write_file(plain, 'fn main() { println(1) }\n')!
	os.write_file(script, 'println(3)\n')!
	os_cache := os.join_path(root, 'cache_os')
	run_cache_restart_probe(root, os_cache, with_os, '1')!
	run_cache_restart_probe(root, os_cache, plain, '1')!

	plain_cache := os.join_path(root, 'cache_plain')
	snapshot := os.join_path(root, 'cache_plain_snapshot')
	run_cache_restart_probe(root, plain_cache, plain, '1')!
	if os.is_dir(plain_cache) {
		os.cp_all(plain_cache, snapshot, false)!
	}
	run_cache_restart_probe(root, plain_cache, with_os, '1')!
	// Start the script with the same cache state and paths as the OS probe.
	if os.is_dir(plain_cache) {
		os.rmdir_all(plain_cache)!
	}
	if os.is_dir(snapshot) {
		os.mv(snapshot, plain_cache)!
	}
	run_cache_restart_probe(root, plain_cache, script, '3')!
}

fn run_cache_restart_probe(root string, cache string, source string, expected string) ! {
	mut args := []string{}
	job := os.getenv('GITHUB_JOB')
	if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
		// Exercise the cache restarts without building or linking Boehm GC.
		args << ['-gc', 'none']
		$if linux {
			// The Ubuntu shard uses glibc, so the child can skip libc detection.
			args << ['-d', 'glibc']
			if job == 'sanitize-memory-clang' {
				args << ['-d', 'no_segfault_handler']
			}
		}
	}
	args << ['run', source]
	mut process := os.new_process(@VEXE)
	process.set_args(args)
	mut environment := os.environ()
	environment.delete('VFLAGS')
	environment.delete('VEXE')
	environment['V3CACHE'] = cache
	process.set_environment(environment)
	process.set_redirect_stdio()
	process.wait()
	stdout := process.stdout_slurp()
	stderr := process.stderr_slurp()
	output := stdout + stderr
	assert process.code == 0, output
	assert stdout.trim_space() == expected, output
	process.close()
	for entry in os.ls(root)! {
		assert !entry.contains('.v3cc.'), 'leaked C build directory: ${entry}'
	}
}
