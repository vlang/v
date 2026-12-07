import os
import v.cmdexec

// A diagnostic about a declaration of a module that the build read from its cache header
// names the source that declares it, as a build of that module from source does, never the
// header in the cache.
fn test_details_name_the_source_of_a_cached_declaration() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_declaration_diagnostic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	cache := os.join_path(root, 'cache')
	environment := {
		'VFLAGS':  ''
		'V3CACHE': cache
	}
	mut args := []string{}
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
	}
	warm := os.join_path(root, 'warm.v')
	os.write_file(warm, 'fn main() {\n\tprintln(os_args_len())\n}\n\nfn os_args_len() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	warm_build := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', os.join_path(root, 'warm'),
		warm],
		@VEXEROOT, environment)
	assert warm_build.exit_code == 0, warm_build.output
	if !os.walk_ext(cache, '.vh').any(os.file_name(it).starts_with('builtin_')) {
		// This environment builds without the module cache: nothing to map.
		return
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Option {}\n\nfn main() {\n\tprintln(1)\n}\n') or { panic(err) }
	result := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', os.join_path(root, 'main'),
		source],
		@VEXEROOT, environment)
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot register struct `Option`'), result.output
	assert result.output.contains('vlib/builtin/chan_option_result.v:'), result.output
	assert result.output.contains('struct Option {'), result.output
	assert !result.output.contains('.vh:'), result.output
}
