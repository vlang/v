import os
import v.cmdexec

fn test_stdlib_imports_ignore_application_submodule_names() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'skill_stdlib_imports_' + os.getpid().str())
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'repro')
	module_dir := os.join_path(project, 'io')
	vtmp := os.join_path(root, 'tmp')
	for dir in [module_dir, vtmp] {
		os.mkdir_all(dir)!
	}
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'repro' }\n")!
	os.write_file(os.join_path(module_dir, 'reader.v'),
		'module io\nimport encoding.binary\npub fn value() u16 { return binary.little_endian_u16([u8(42), 0]) }\n')!
	main_file := os.join_path(project, 'main.v')
	os.write_file(main_file, 'module main\nimport repro.io\nfn main() { println(io.value()) }\n')!
	test_file := os.join_path(module_dir, 'reader_test.v')
	os.write_file(test_file, 'module io\nfn test_value() { assert value() == 42 }\n')!

	for source in [main_file, test_file] {
		cache := os.join_path(root, os.file_name(source) + '_cache')
		environment := {
			'VFLAGS':                              ''
			'VMODULES':                            root
			'V3CACHE':                             cache
			'VTMP':                                vtmp
			'V3_CACHE_FORCE_SOURCE':               ''
			'V3_INTERNAL_CACHE_FORCE_SOURCE':      ''
			'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
			'V3_DISABLE_UNCHANGED_BUILD_CACHE':    '1'
		}
		for phase in ['cold', 'warm'] {
			program := os.join_path(root, os.file_name(source) + '_' + phase)
			compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-no-retry-compilation',
				'-no-parallel', '-cc', 'cc', '-skip-running', '-o', program, source], root,
				environment)
			assert compiled.exit_code == 0, source + ' (' + phase + '): ' + compiled.output
			result := cmdexec.run_with_timeout(program, [], 10_000)
			assert result.exit_code == 0, source + ' (' + phase + '): ' + result.output
			if source == main_file {
				assert result.output.trim_space() == '42', result.output
			}
		}
	}
}
