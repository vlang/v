import os

// The v-tools skill recommends these options on the existing compiler, without a tracev build.
fn test_compiler_stage_profiling_options() {
	root := os.join_path(os.vtmp_dir(), 'skill_compiler_profiling_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("profile") }')!
	flags := ['-v', '-show-timings', '-show-instructions']
	mut workers := []thread os.Result{}
	for flag in flags {
		output := os.join_path(root, '${flag}.c')
		workers << spawn os.exec([@VEXE, flag, '-gc', 'none', '-nocache', '-o', output, source])
	}
	for i, result in workers.wait() {
		flag := flags[i]
		assert result.exit_code == 0, result.output
		assert os.is_file(os.join_path(root, '${flag}.c'))
		for stage in ['parse .v', 'check', 'cgen', 'total'] {
			assert result.output.contains(stage), result.output
		}
		assert result.output.contains(' ms'), result.output
		if flag == '-v' {
			assert result.output.contains('parsed .v lines'), result.output
		}
		$if macos {
			if flag == '-show-instructions' {
				assert result.output.contains('G instructions')
					|| result.output.contains('instruction counts are unavailable'), result.output
			}
		}
	}
}

fn test_tracev_skill_note_reports_retirement() {
	result := os.exec([@VEXE, '-no-prod-options', 'tracev'])
	assert result.exit_code == 1, result.output
	assert result.output.contains('`v tracev` is retired'), result.output
}

fn test_sibling_programs_do_not_shadow_a_standard_module() {
	root := os.join_path(os.vtmp_dir(), 'skill_sibling_programs_${os.getpid()}')
	examples := os.join_path(root, 'examples')
	programs := os.join_path(examples, 'wasm')
	consumer := os.join_path(examples, 'wasm_codegen', 'memory.v')
	os.mkdir_all(programs)!
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.dir(consumer))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sample' }\n")!
	os.write_file(os.join_path(programs, 'add.v'), 'module main\nfn main() {}\n')!
	os.write_file(os.join_path(programs, 'hello.v'), 'fn main() {}\n')!
	os.write_file(consumer, 'import wasm\nfn main() { _ := wasm.Module{} }\n')!
	result := os.exec([@VEXE, '-check', consumer])
	assert result.exit_code == 0, result.output
}

fn test_project_sibling_module_is_the_same_in_full_builds_and_submodule_tests() {
	root := os.join_path(os.vtmp_dir(), 'skill_project_sibling_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, '.v.mod.stop'), '')!
	for has_manifest in [false, true] {
		project := os.join_path(root, has_manifest.str())
		sources := os.join_path(project, 'src')
		api := os.join_path(sources, 'api')
		config := os.join_path(sources, 'config')
		os.mkdir_all(api)!
		os.mkdir_all(config)!
		if has_manifest {
			os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'project' }\n")!
		}
		os.write_file(os.join_path(config, 'config.v'),
			'module config\npub fn defaults() int { return 42 }\n')!
		os.write_file(os.join_path(api, 'api.v'),
			'module api\nimport config\npub fn value() int { return config.defaults() }\n')!
		test_file := os.join_path(api, 'api_test.v')
		os.write_file(test_file, 'module api\nfn test_local_config() { assert value() == 42 }\n')!
		os.write_file(os.join_path(sources, 'main.v'),
			'module main\nimport api\nfn main() { assert api.value() == 42 }\n')!
		program := os.join_path(project, 'program')
		test_binary := os.join_path(project, 'api_test')
		full_build := spawn os.exec([@VEXE, '-nocache', '-o', program, 'run', sources])
		individual := os.exec([@VEXE, '-nocache', '-o', test_binary, test_file])
		full := full_build.wait()
		assert full.exit_code == 0, full.output
		assert individual.exit_code == 0, individual.output
		for marker in ['v.mod', '.git', '.v.mod.stop'] {
			boundary_file := os.join_path(api, marker)
			os.write_file(boundary_file,
				if marker == 'v.mod' { "Module { name: 'api' }\n" } else { '' })!
			boundary := os.exec([@VEXE, '-check', test_file])
			assert boundary.exit_code != 0, '${marker}: ${boundary.output}'
			assert boundary.output.contains('unknown function: config.defaults'), boundary.output
			os.rm(boundary_file)!
		}
	}
}
