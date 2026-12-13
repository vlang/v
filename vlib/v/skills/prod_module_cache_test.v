module main

import os

fn test_production_array_access_does_not_use_native_module_objects() ! {
	$if linux || macos {
		cc := os.find_abs_path_of_executable('cc') or { return }
		root := os.join_path(os.vtmp_dir(), 'prod_cache_lto_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'hello.v')
		executable := os.join_path(root, 'hello')
		cache := os.join_path(root, 'cache')
		os.write_file(source, 'import os
fn main() {
	mut a := []f32{len: 8}
	b := []f32{len: 8, init: f32(index)}
	for _ in 0 .. 2 {
		for i in 0 .. a.len {
			a[i] = a[i] * f32(0.5) + b[i]
		}
	}
	println(os.args.len)
	println(a[7])
}
')!
		mut environment := os.environ()
		environment.delete('VFLAGS')
		environment['V3CACHE'] = cache
		mut args := ['-showcc', '-prod', '-cc', cc, '-gc', 'none']
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// Keep the production link and its LTO while reducing C optimizer work.
			args << ['-cflags', '-O0']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
		mut process := os.new_process(@VEXE)
		process.set_environment(environment)
		process.set_args([...args, '-o', executable, source])
		process.set_redirect_stdio()
		process.wait()
		output := process.stdout_slurp() + process.stderr_slurp()
		code := process.code
		process.close()
		assert code == 0, output
		assert output.contains('-flto'), output
		objects := os.walk_ext(cache, '.o')
		// Imported V bodies must stay in the program translation unit so that
		// the C optimizer can inline array access even with default cache flags.
		assert objects.len == 0, objects.str()
		result := os.exec([executable])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '1\n10.5'
		// Explicitly disabling the cache must preserve the same result.
		process = os.new_process(@VEXE)
		process.set_environment(environment)
		process.set_args([...args, '-nocache', '-o', executable, source])
		process.set_redirect_stdio()
		process.wait()
		uncached_output := process.stdout_slurp() + process.stderr_slurp()
		uncached_code := process.code
		process.close()
		assert uncached_code == 0, uncached_output
		uncached_result := os.exec([executable])
		assert uncached_result.exit_code == 0, uncached_result.output
		assert uncached_result.output == result.output
	}
}
