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

	// Each source has its own cache. Complete both cold builds before testing reuse.
	sources := [main_file, test_file]
	for phase in ['cold', 'warm'] {
		mut jobs := []thread os.Result{}
		mut programs := []string{}
		for source in sources {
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
			program := os.join_path(root, os.file_name(source) + '_' + phase)
			programs << program
			jobs << spawn cmdexec.run_in_merged_with_env(@VEXE, [
				'-no-retry-compilation',
				'-no-parallel',
				'-cc',
				'cc',
				'-skip-running',
				'-o',
				program,
				source,
			], root,
				environment)
		}
		for i, compiled in jobs.wait() {
			source := sources[i]
			program := programs[i]
			assert compiled.exit_code == 0, source + ' (' + phase + '): ' + compiled.output
			result := cmdexec.run_with_timeout(program, [], 10_000)
			assert result.exit_code == 0, source + ' (' + phase + '): ' + result.output
			if source == main_file {
				assert result.output.trim_space() == '42', result.output
			}
		}
	}
}

fn test_workflow_workspace_import_order_matches_the_compiler() ! {
	work := os.join_path(os.vtmp_dir(), 'skill_workspace_order_${os.getpid()}')
	defer { os.rmdir_all(work) or {} }
	workspace := os.join_path(work, 'workspace')
	library := os.join_path(workspace, 'packages', 'different_directory')
	application := os.join_path(workspace, 'packages', 'application')
	installed_root := os.join_path(work, 'installed')
	installed := os.join_path(installed_root, 'skill_workspace_lib')
	for dir in [library, application, installed] {
		os.mkdir_all(dir)!
	}
	os.write_file(os.join_path(workspace, 'v.mod'),
		"Module { name: 'workspace' workspaces: ['packages/*'] }\n")!
	os.write_file(os.join_path(library, 'v.mod'), "Module { name: 'skill_workspace_lib' }\n")!
	os.write_file(os.join_path(application, 'v.mod'), "Module { name: 'application' }\n")!
	os.write_file(os.join_path(library, 'library.v'),
		"module skill_workspace_lib\npub fn source() string { return 'workspace' }\n")!
	os.write_file(os.join_path(installed, 'library.v'),
		"module skill_workspace_lib\npub fn source() string { return 'installed' }\n")!
	main_file := os.join_path(application, 'main.v')
	os.write_file(main_file,
		'import skill_workspace_lib\nfn main() { println(skill_workspace_lib.source()) }\n')!
	env := {
		'VMODULES': installed_root
	}
	local_job := spawn cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-o',
		os.join_path(work, 'local_app'), 'run', main_file], '', env)
	explicit := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-path', '@vlib|@vmodules',
		'-o', os.join_path(work, 'installed_app'), 'run', main_file], '', env)
	local := local_job.wait()
	assert local.exit_code == 0, local.output
	// The workspace resolver warns on stderr on Windows (os.glob is partial there), and cmdexec
	// merges both streams, so match the program's line instead of the whole output.
	lines := local.output.trim_space().split('\n').map(it.trim_space())
	assert lines.contains('workspace'), local.output
	assert explicit.exit_code == 0, explicit.output
	assert explicit.output.trim_space() == 'installed'
}
