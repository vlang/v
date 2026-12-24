module main

import os
import rand
import test_utils { cmd_fail_args, cmd_ok_args }
import v.vmod

const memory_test_path = os.join_path(os.temp_dir(), 'vpm_memory_test_${rand.ulid()}')

const memory_exe = os.executable()

fn testsuite_begin() {
	if os.args.len > 1 && parse_vpm_command(os.args[1..]) != '' {
		main()
		exit(0)
	}
	test_utils.set_test_env(memory_test_path)
	os.mkdir_all(memory_test_path) or { panic(err) }
	os.setenv('VEXE', @VEXE, true)
	os.unsetenv('CI')
}

fn testsuite_end() {
	os.rmdir_all(memory_test_path) or {}
}

fn memory_args(args []string) []string {
	mut all := [memory_exe, 'memory']
	all << args
	return all
}

fn run_memory(args []string, expect_failure bool) os.Result {
	if expect_failure {
		return cmd_fail_args(@LOCATION, memory_args(args))
	}
	return cmd_ok_args(@LOCATION, memory_args(args))
}

fn write_memory_mod(dir string, content string) {
	os.mkdir_all(dir) or { panic(err) }
	os.write_file(os.join_path(dir, 'v.mod'), content) or { panic(err) }
}

fn test_compatibility_rule() {
	mut all_models := vmod.valid_memory_models.clone()
	all_models << 'unspecified'
	for root_model in ['', 'gc'] {
		for dep_model in all_models {
			assert memory_compatible(root_model, dep_model), '${root_model} / ${dep_model}'
		}
	}
	for root_model in non_gc_memory_models {
		for dep_model in non_gc_memory_models {
			assert memory_compatible(root_model, dep_model), '${root_model} / ${dep_model}'
		}
		assert !memory_compatible(root_model, 'gc'), root_model
		assert !memory_compatible(root_model, 'unspecified'), root_model
	}
}

fn test_table_lists_root_local_path_and_installed_deps() {
	base := os.join_path(memory_test_path, 'table')
	project := os.join_path(base, 'app')
	write_memory_mod(project, "Module {
	name: 'app'
	memory: 'none'
	dependencies: ['./deps/a', 'libb', 'absent']
}
")
	write_memory_mod(os.join_path(project, 'deps', 'a'), "Module {
	name: 'a'
	memory: 'nogc'
	dependencies: ['./sub']
}
")
	write_memory_mod(os.join_path(project, 'deps', 'a', 'sub'), "Module {
	name: 'sub'
	memory: 'freestanding'
}
")
	write_memory_mod(os.join_path(memory_test_path, 'libb'), "Module {
	name: 'libb'
	memory: 'gc'
}
")
	expected := [
		'MODULE    MEMORY',
		'app       none',
		'./deps/a  nogc',
		'libb      gc',
		'absent    unspecified',
		'./sub     freestanding',
	].join('\n') + '\n'
	assert run_memory([project], false).output.replace('\r\n', '\n') == expected
}

fn test_strict_mode_rejects_gc_and_unspecified_deps() {
	base := os.join_path(memory_test_path, 'strict')
	project := os.join_path(base, 'app')
	write_memory_mod(project, "Module {
	name: 'app'
	memory: 'none'
	dependencies: ['./gc_dep', './plain_dep', './nogc_dep']
}
")
	write_memory_mod(os.join_path(project, 'gc_dep'), "Module {
	name: 'gc_dep'
	memory: 'gc'
}
")
	write_memory_mod(os.join_path(project, 'plain_dep'), "Module {
	name: 'plain_dep'
}
")
	write_memory_mod(os.join_path(project, 'nogc_dep'), "Module {
	name: 'nogc_dep'
	memory: 'freestanding'
}
")
	ok := run_memory([project], false).output.replace('\r\n', '\n')
	assert ok.contains('app          none'), ok
	assert ok.contains('./nogc_dep   freestanding'), ok
	res := run_memory(['--strict-memory', project], true)
	out := res.output.replace('\r\n', '\n')
	assert out.contains('`./gc_dep` declares memory `gc`, incompatible with root `app` memory `none`'), out
	assert out.contains('`./plain_dep` does not declare a compatible memory model (unspecified)'), out
	assert !out.contains('`./nogc_dep`'), out
}

fn test_strict_mode_accepts_gc_and_unspecified_roots() {
	base := os.join_path(memory_test_path, 'gc_root')
	for root in ['gc', ''] {
		name := if root == '' { 'plain' } else { 'gcapp' }
		project := os.join_path(base, name)
		mut content := "Module {\n\tname: '${name}'\n"
		if root != '' {
			content += "\tmemory: '${root}'\n"
		}
		content += "\tdependencies: ['./gc_dep', './plain_dep']\n}\n"
		write_memory_mod(project, content)
		write_memory_mod(os.join_path(project, 'gc_dep'), "Module { name: 'gc_dep' memory: 'gc' }\n")
		write_memory_mod(os.join_path(project, 'plain_dep'), "Module { name: 'plain_dep' }\n")
		out := run_memory(['--strict-memory', project], false).output.replace('\r\n', '\n')
		assert out.contains('./gc_dep     gc'), out
		assert out.contains('./plain_dep  unspecified'), out
	}
}

fn test_strict_mode_accepts_all_non_gc_models() {
	base := os.join_path(memory_test_path, 'non_gc')
	project := os.join_path(base, 'fr')
	mut content := "Module {\n\tname: 'fr'\n\tmemory: 'freestanding'\n\tdependencies: ["
	for model in non_gc_memory_models {
		content += "'./${model}', "
		write_memory_mod(os.join_path(project, model), "Module { name: '${model}' memory: '${model}' }\n")
	}
	content += ']\n}\n'
	write_memory_mod(project, content)
	out := run_memory(['--strict-memory', project], false).output.replace('\r\n', '\n')
	assert out.contains('fr              freestanding'), out
	assert out.contains('./none          none'), out
	assert out.contains('./nogc          nogc'), out
	assert out.contains('./freestanding  freestanding'), out
}

fn test_missing_root_vmod_and_invalid_dir() {
	empty := os.join_path(memory_test_path, 'empty')
	os.mkdir_all(empty) or { panic(err) }
	mut res := run_memory([empty], true)
	assert res.output.contains('no v.mod found'), res.output
	missing := os.join_path(memory_test_path, 'does_not_exist')
	res = run_memory([missing], true)
	assert res.output.contains('is not a directory'), res.output
	many := os.exec(memory_args([empty, empty]))
	assert many.exit_code == 2, many.output
	assert many.output.contains('expects at most one directory'), many.output
}
