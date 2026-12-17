module main

import os
import time
import v.cmdexec

const fastc_nil_context_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

struct FastcNilRejection {
	name       string
	source     string
	diagnostic string
}

fn test_c_checker_rejects_invalid_nil_contexts() {
	$if !macos && !linux {
		return
	}

	cases := [
		FastcNilRejection{
			name:       'tuple_return'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/tuple_return.vv').to_string()
			diagnostic: 'cannot return `voidptr` as `bool`'
		},
		FastcNilRejection{
			name:       'integer_compare'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/integer_compare.vv').to_string()
			diagnostic: 'cannot compare with `nil`'
		},
		FastcNilRejection{
			name:       'pointer_arithmetic'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/pointer_arithmetic.vv').to_string()
			diagnostic: 'cannot use `+` with `nil`'
		},
		FastcNilRejection{
			name:       'function_value'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/function_value.vv').to_string()
			diagnostic: 'cannot assign to `callback`'
		},
		FastcNilRejection{
			name:       'callback_field'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/callback_field.vv').to_string()
			diagnostic: 'cannot assign to `h.callback`'
		},
		FastcNilRejection{
			name:       'function_alias'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/function_alias.vv').to_string()
			diagnostic: 'cannot assign to `callback`'
		},
		FastcNilRejection{
			name:       'grouped_argument'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/grouped_argument.vv').to_string()
			diagnostic: '`nil` is only allowed in `unsafe` code'
		},
		FastcNilRejection{
			name:       'struct_argument'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/struct_argument.vv').to_string()
			diagnostic: '`nil` is only allowed in `unsafe` code'
		},
	]
	root := os.join_path(os.vtmp_dir(), 'fastc_nil_negative_${os.getpid()}')
	c_root := os.join_path(root, 'c')
	os.mkdir_all(c_root)!
	defer { os.rmdir_all(root) or {} }

	mut calls := []string{cap: cases.len}
	for case in cases {
		os.write_file(os.join_path(c_root, '${case.name}.v'),
			case.source.replace_once('\nfn main() {', '\nfn reject_${case.name}() {'))!
		calls << '\treject_${case.name}()'
	}

	// The C checker reports all cases together. Match an error to each source.
	os.write_file(os.join_path(c_root, 'main.v'),
		'module main\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	mut args := ['-b', 'c', '-no-builtin', '-nocache', '-gc', 'none']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// The Ubuntu shard already selected glibc.
			args << '-glibc'
		}
	}
	args << ['-o', os.join_path(c_root, 'program'), c_root]
	result := cmdexec.run_in_merged_with_env(@VEXE, args, '', fastc_nil_context_compiler_env)
	assert result.exit_code != 0, 'c unexpectedly accepted nil'
	lines := result.output.split_into_lines()
	for case in cases {
		assert lines.any(it.contains('${case.name}.v:') && it.contains('error:') && it.contains(case.diagnostic)), result.output
	}
}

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
