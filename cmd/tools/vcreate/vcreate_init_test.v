// vtest retry: 3
module main

import os
import v.vmod

const vcreate_exe = os.executable()
// Expect has to be installed for the test.
const expect_exe = os.find_abs_path_of_executable('expect') or {
	eprintln('skipping test, since expect is missing')
	exit(0)
}
// Directory that contains the Expect scripts used in the test.
const expect_tests_path = os.join_path(@VEXEROOT, 'cmd', 'tools', 'vcreate', 'tests')
const test_project_dir_name = 'test_project'
// Running tests appends a tsession path to VTMP, which is automatically cleaned up after the test.
// The following will result in e.g. `$VTMP/tsession_7fe8e93bd740_1612958707536/test_project/`.
const test_path = os.join_path(os.vtmp_dir(), test_project_dir_name)

// Running tests appends a tsession path to VTMP, which is automatically cleaned up after the test.
// The following will result in e.g. `$VTMP/tsession_7fe8e93bd740_1612958707536/test_vcreate_input/`.
const test_module_path = os.join_path(os.vtmp_dir(), 'test_vcreate_input')

fn testsuite_begin() {
	// Start the linked CLI in Expect's terminal without building a tool during the prompt timeout.
	if os.args.len > 1 && os.args[1] in ['init', 'new'] {
		main()
		exit(0)
	}
	dump(expect_exe)
	dump(test_module_path)
	dump(expect_tests_path)
}

fn testsuite_end() {
	os.chdir(os.wd_at_startup) or {}
	os.rmdir_all(test_module_path) or {}
	os.rmdir_all(test_path) or {}
}

fn init_and_check() ! {
	// Initialize project.
	os.exec_or_exit([expect_exe, os.join_path(expect_tests_path, 'init.expect'), vcreate_exe])

	// Without `--agents-md`, no `AGENTS.md` is written.
	assert !os.exists('AGENTS.md')

	assert os.read_file('main.v')! == [
		'module main\n',
		'fn main() {',
		"	println('Hello World!')",
		'}',
		'',
	].join_lines()

	assert os.read_file('v.mod')! == [
		'Module {',
		"\tname: '${test_project_dir_name}'",
		"	description: ''",
		"	version: '0.0.0'",
		"	license: 'MIT'",
		'	dependencies: []',
		'}',
		'',
	].join_lines()

	assert os.read_file('.gitignore')! == [
		'# Binaries for programs and plugins',
		'main',
		'${test_project_dir_name}',
		'*.exe',
		'*.exe~',
		'*.so',
		'*.dylib',
		'*.dll',
		'',
		'# Ignore binary output folders',
		'bin/',
		'',
		'# Ignore common editor/system specific metadata',
		'.DS_Store',
		'.idea/',
		'.vscode/',
		'*.iml',
		'',
		'# ENV',
		'.env',
		'',
		'# Web assets and local databases',
		'*.db',
		'*.js',
		'',
		'# Modules installed with `v install --local` land beside this file, one',
		'# directory per module. Add them here if they should stay out of the repo.',
		'',
	].join_lines()

	assert os.read_file('.gitattributes')! == [
		'* text=auto eol=lf',
		'*.bat eol=crlf',
		'',
		'*.v linguist-language=V',
		'*.vv linguist-language=V',
		'*.vsh linguist-language=V',
		'v.mod linguist-language=V',
		'.vdocignore linguist-language=ignore',
		'',
	].join_lines()

	assert os.read_file('.editorconfig')! == [
		'[*]',
		'charset = utf-8',
		'end_of_line = lf',
		'insert_final_newline = true',
		'trim_trailing_whitespace = true',
		'',
		'[*.v]',
		'indent_style = tab',
		'',
	].join_lines()
}

fn test_v_init_creates_agents_md() {
	prepare_test_path(test_path)!
	os.exec_or_exit([expect_exe, os.join_path(expect_tests_path, 'init_with_agents_md.expect'),
		vcreate_exe])
	assert os.exists('AGENTS.md')
	content := os.read_file('AGENTS.md') or {
		assert false, err.str()
		return
	}
	assert content.contains('# AGENTS.md - ${test_project_dir_name}')
	assert content.contains('## Commands')
	assert content.contains('## Layout')
	assert content.contains('## Conventions')
}

fn prepare_test_path(path string) ! {
	os.chdir(os.wd_at_startup)!
	os.rmdir_all(path) or {}
	os.mkdir_all(path)!
	os.chdir(path)!
}

fn test_v_init() {
	prepare_test_path(test_path)!
	init_and_check()!
	// Both init variants check the same generated source. Run it once.
	result := os.exec_or_exit([@VEXE, 'run', '.'])
	assert result.output.trim_space() == 'Hello World!'
}

fn test_v_init_in_git_dir() {
	prepare_test_path(test_path)!
	os.exec_or_exit(['git', 'init', '.'])
	init_and_check()!
}

fn test_v_init_no_overwrite_gitignore() {
	prepare_test_path(test_path)!
	os.write_file('.gitignore', 'foo')!
	os.exec_or_exit([expect_exe, os.join_path(expect_tests_path, 'init.expect'), vcreate_exe])
	assert os.read_file('.gitignore')! == 'foo'
}

fn test_v_init_no_overwrite_gitattributes_and_editorconfig() {
	git_attributes_content := '*.v linguist-language=V text=auto eol=lf'
	editor_config_content := '[*]
charset = utf-8
end_of_line = lf
insert_final_newline = true
trim_trailing_whitespace = true

[*.v]
indent_style = tab
'
	prepare_test_path(test_path)!
	os.write_file('.gitattributes', git_attributes_content)!
	os.write_file('.editorconfig', editor_config_content)!
	res :=
		os.exec_or_exit([expect_exe, os.join_path(expect_tests_path, 'init.expect'), vcreate_exe])
	assert res.output.contains('Created binary (application) project `${test_project_dir_name}`')
	assert os.read_file('.gitattributes')! == git_attributes_content
	assert os.read_file('.editorconfig')! == editor_config_content
}

fn test_v_init_in_dir_with_invalid_mod_name_input() {
	// A project with a directory name with hyphens, which is invalid for a module name.
	dir_name_with_invalid_mod_name := 'my-proj'
	corrected_mod_name := 'my_proj'
	proj_path := os.join_path(os.vtmp_dir(), dir_name_with_invalid_mod_name)
	os.rmdir_all(proj_path) or {}
	os.mkdir_all(proj_path) or {}
	defer {
		os.rmdir_all(proj_path) or {}
	}
	os.chdir(proj_path)!
	os.exec_or_exit([expect_exe,
		os.join_path(expect_tests_path, 'init_in_dir_with_invalid_mod_name.expect'), vcreate_exe,
		dir_name_with_invalid_mod_name, '${corrected_mod_name}'])
	// Assert mod data set in `new_with_model_arg.expect`.
	mod := vmod.from_file(os.join_path(proj_path, 'v.mod')) or {
		assert false, err.str()
		return
	}
	assert mod.name == corrected_mod_name
}

fn test_v_init_with_model_arg_input() {
	prepare_test_path(test_path)!
	model := '--lib'
	res := os.exec_or_exit([expect_exe, os.join_path(expect_tests_path, 'init_with_model_arg.expect'),
		vcreate_exe, '${model}'])
	assert res.output.contains('Created library project `${test_project_dir_name}`'), res.output
	project_path := os.join_path(test_path)
	mod := vmod.from_file(os.join_path(project_path, 'v.mod')) or {
		assert false, err.str()
		return
	}
	assert mod.name == test_project_dir_name
	assert mod.description == 'My Awesome V Application.'
	assert mod.version == '0.0.1'
	assert mod.license == 'MIT'
	// Assert existence of a model-specific file.
	assert os.exists(os.join_path(project_path, 'tests', 'square_test.v'))
}

fn test_new_with_no_arg_input() {
	prepare_test_path(test_module_path)!
	project_name := 'my_project'
	cmd := '${expect_exe} ${os.join_path(expect_tests_path, 'new_with_no_arg.expect')} ${vcreate_exe} ${project_name}'
	os.exec_opt([expect_exe, os.join_path(expect_tests_path, 'new_with_no_arg.expect'), vcreate_exe,
		'${project_name}']) or {
		dump(cmd)
		assert false, err.msg()
	}
	// Assert mod data set in `new_no_arg.expect`.
	mod := vmod.from_file(os.join_path(test_module_path, project_name, 'v.mod')) or {
		assert false, err.str()
		return
	}
	assert mod.name == project_name
	assert mod.description == 'My Awesome V Project.'
	assert mod.version == '0.1.0'
	assert mod.license == 'GPL'
}

fn test_new_with_name_arg_input() {
	prepare_test_path(test_module_path)!
	project_name := 'my_other_project'
	cmd := '${expect_exe} ${os.join_path(expect_tests_path, 'new_with_name_arg.expect')} ${vcreate_exe} ${project_name}'
	os.exec_opt([expect_exe, os.join_path(expect_tests_path, 'new_with_name_arg.expect'), vcreate_exe,
		'${project_name}']) or {
		dump(cmd)
		assert false, err.msg()
	}
	// Assert mod data set in `new_with_name_arg.expect`.
	mod := vmod.from_file(os.join_path(test_module_path, project_name, 'v.mod')) or {
		assert false, err.str()
		return
	}
	assert mod.name == project_name
	assert mod.description == ''
	assert mod.version == '0.0.0'
	assert mod.license == 'MIT'
	// Without `--agents-md`, no `AGENTS.md` is written.
	assert !os.exists(os.join_path(test_module_path, project_name, 'AGENTS.md'))
}

fn test_new_with_model_arg_input() {
	prepare_test_path(test_module_path)!
	project_name := 'my_lib'
	model := '--lib'
	cmd := '${expect_exe} ${os.join_path(expect_tests_path, 'new_with_model_arg.expect')} ${vcreate_exe} ${model} ${project_name}'
	os.exec_opt([expect_exe, os.join_path(expect_tests_path, 'new_with_model_arg.expect'), vcreate_exe,
		'${model}', '${project_name}']) or {
		dump(cmd)
		assert false, err.msg()
	}
	project_path := os.join_path(test_module_path, project_name)
	// Assert mod data set in `new_with_model_arg.expect`.
	mod := vmod.from_file(os.join_path(project_path, 'v.mod')) or {
		assert false, err.str()
		return
	}
	assert mod.name == project_name
	assert mod.description == 'My Awesome V Project.'
	assert mod.version == '0.0.1'
	assert mod.license == 'MIT'
	// Assert existence of a model-specific file.
	assert os.exists(os.join_path(project_path, 'tests', 'square_test.v'))
}

fn test_new_creates_agents_md() {
	prepare_test_path(test_module_path)!
	project_name := 'my_agents_project'
	cmd := '${expect_exe} ${os.join_path(expect_tests_path, 'new_with_agents_md_arg.expect')} ${vcreate_exe} ${project_name}'
	os.exec_opt([expect_exe, os.join_path(expect_tests_path, 'new_with_agents_md_arg.expect'),
		vcreate_exe, '${project_name}']) or {
		dump(cmd)
		assert false, err.msg()
	}
	agents_path := os.join_path(test_module_path, project_name, 'AGENTS.md')
	assert os.exists(agents_path)
	content := os.read_file(agents_path) or {
		assert false, err.str()
		return
	}
	assert content.contains('# AGENTS.md - ${project_name}')
	assert content.contains('## Commands')
	assert content.contains('## Layout')
	assert content.contains('## Conventions')
}
