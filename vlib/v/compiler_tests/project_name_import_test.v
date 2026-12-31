import os
import v.cmdexec
import v.tempname

fn write_project_files(root string, files map[string]string) {
	for path, content in files {
		full_path := os.join_path(root, path)
		os.mkdir_all(os.dir(full_path)) or { panic(err) }
		os.write_file(full_path, content) or { panic(err) }
	}
}

// Programs in a workspace can run together because each has its own executable path.
fn check_project_programs(name string, sources map[string]string, expected map[string][]string) {
	root := project_workspace(name)
	write_project_files(root, sources)
	files := expected.keys()
	mut jobs := []thread os.Result{}
	for file in files {
		jobs << spawn cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', 'run',
			os.join_path(root, file)], root, {
			'VMODULES': os.join_path(root, 'installed')
			'VFLAGS':   ''
		})
	}
	results := jobs.wait()
	// An assertion failure in a helper can skip the caller's deferred cleanup.
	os.rmdir_all(root) or {}
	for i, res in results {
		file := files[i]
		assert res.exit_code == 0, '${file}: ${res.output}'
		assert res.output.trim_space().split_into_lines() == expected[file], file
	}
}

fn module_source(name string, value string) string {
	return "module ${name}\n\npub fn who() string {\n\treturn '${value}'\n}\n"
}

fn project_workspace(name string) string {
	root := os.join_path(os.vtmp_dir(), 'project_name_import_${name}_${tempname.unique_token()}')
	os.mkdir_all(os.join_path(root, 'installed')) or { panic(err) }
	return root
}

const mylib_manifest = "Module { name: 'mylib' }\n"

const mylib_user = 'module main

import mylib
import mylib.greet

fn main() {
	println(mylib.who())
	println(greet.who())
}
'

fn test_a_checkout_inside_another_checkout_imports_its_own_modules() {
	check_project_programs('nested', {
		'mylib/v.mod':                      mylib_manifest
		'mylib/mylib.v':                    module_source('mylib', 'outer root')
		'mylib/greet/greet.v':              module_source('greet', 'outer greet')
		'mylib/only_outer/only_outer.v':    module_source('only_outer', 'outer only')
		'mylib/no_source/no_source.v':      module_source('no_source', 'outer no_source')
		'mylib/tests/use.v':                mylib_user
		'mylib/wt/copy/v.mod':              mylib_manifest
		'mylib/wt/copy/mylib.v':            module_source('mylib', 'copy root')
		'mylib/wt/copy/greet/greet.v':      module_source('greet', 'copy greet')
		'mylib/wt/copy/no_source/a_test.v': 'module no_source\n\nfn test_a() {}\n'
		'mylib/wt/copy/tests/use.v':        mylib_user
		'mylib/wt/copy/tests/use_outer.v':  'module main

import mylib.only_outer
import mylib.no_source

fn main() {
	println(only_outer.who())
	println(no_source.who())
}
'
	}, {
		'mylib/wt/copy/tests/use.v':       ['copy root', 'copy greet']
		'mylib/tests/use.v':               ['outer root', 'outer greet']
		// What the inner checkout does not have is still looked up above it.
		'mylib/wt/copy/tests/use_outer.v': ['outer only', 'outer no_source']
	})
}

// The tests of a project can be a project of their own, with another name.
fn test_a_project_inside_an_inner_checkout_imports_the_modules_of_that_checkout() {
	check_project_programs('nested_tests', {
		'mylib/v.mod':                 mylib_manifest
		'mylib/mylib.v':               module_source('mylib', 'outer root')
		'mylib/greet/greet.v':         module_source('greet', 'outer greet')
		'mylib/wt/copy/v.mod':         mylib_manifest
		'mylib/wt/copy/mylib.v':       module_source('mylib', 'copy root')
		'mylib/wt/copy/greet/greet.v': module_source('greet', 'copy greet')
		'mylib/wt/copy/tests/v.mod':   "Module { name: 'mylib_tests' }\n"
		'mylib/wt/copy/tests/use.v':   mylib_user
	}, {
		'mylib/wt/copy/tests/use.v': ['copy root', 'copy greet']
	})
}

fn test_an_inner_checkout_with_a_base_url_imports_its_own_modules() {
	manifest := "Module { name: 'mylib' base_url: 'src' }\n"
	check_project_programs('base_url', {
		'mylib/v.mod':                 manifest
		'mylib/src/mylib.v':           module_source('mylib', 'outer root')
		'mylib/src/greet/a.v':         module_source('greet', 'outer greet')
		'mylib/tests/use.v':           mylib_user
		'mylib/wt/copy/v.mod':         manifest
		'mylib/wt/copy/src/mylib.v':   module_source('mylib', 'copy root')
		'mylib/wt/copy/src/greet/a.v': module_source('greet', 'copy greet')
		'mylib/wt/copy/tests/use.v':   mylib_user
	}, {
		'mylib/wt/copy/tests/use.v': ['copy root', 'copy greet']
		'mylib/tests/use.v':         ['outer root', 'outer greet']
	})
}

// `sync.pool` imports the `runtime` of vlib, which is another module than the one
// of the project.
fn test_a_project_module_and_a_vlib_module_with_the_same_last_name() {
	check_project_runtime_module('vlib_name', mylib_manifest, 'runtime')
}

fn test_a_project_module_with_base_url_and_a_vlib_module_with_the_same_last_name() {
	check_project_runtime_module('vlib_name_src', "Module { name: 'mylib' base_url: 'src' }\n",
		'src/runtime')
}

fn check_project_runtime_module(name string, manifest string, runtime_dir string) {
	body := '
fn skip(mut _ pool.PoolProcessor, _ int, _ int) voidptr {
	return unsafe { nil }
}

fn main() {
	mut processor := pool.new_pool_processor(callback: skip)
	processor.work_on_items([1, 2, 3])
	println(own.who())
}
'
	check_project_programs(name, {
		'mylib/v.mod':                            manifest
		'mylib/${runtime_dir}/runtime.v':         module_source('runtime', 'outer runtime')
		'mylib/wt/copy/v.mod':                    manifest
		'mylib/wt/copy/${runtime_dir}/runtime.v': module_source('runtime', 'copy runtime')
		'mylib/wt/copy/tests/first.v':            'module main\n\nimport mylib.runtime as own\nimport sync.pool\n' + body
		'mylib/wt/copy/tests/last.v':             'module main\n\nimport sync.pool\nimport mylib.runtime as own\n' + body
	}, {
		'mylib/wt/copy/tests/first.v': ['copy runtime']
		'mylib/wt/copy/tests/last.v':  ['copy runtime']
	})
}

// A program can carry the name of the library that it uses, and have a module or a
// folder of programs with the name of one of the library's modules.
fn test_a_program_named_like_a_library_still_imports_the_library() {
	library := ['library root', 'library greet']
	check_project_programs('named_like_library', {
		'mylib/v.mod':                      mylib_manifest
		'mylib/mylib.v':                    module_source('mylib', 'library root')
		'mylib/greet/greet.v':              module_source('greet', 'library greet')
		'mylib/examples/demo/v.mod':        mylib_manifest
		'mylib/examples/demo/main.v':       mylib_user
		'mylib/examples/demo/greet/tool.v': "/*\nmodule greet\n*/\nmodule main\n\nfn main() {\n\tprintln('example:\nmodule greet\n')\n}\n"
		'app/v.mod':                        mylib_manifest
		'app/main.v':                       mylib_user
		'app/greet/greet.v':                module_source('greet', 'app greet')
	}, {
		'mylib/examples/demo/main.v': library
		'app/main.v':                 library
	})
}

fn test_a_project_inside_another_project_still_imports_the_outer_one() {
	check_project_programs('other_name', {
		'mylib/v.mod':                       mylib_manifest
		'mylib/mylib.v':                     module_source('mylib', 'outer root')
		'mylib/greet/greet.v':               module_source('greet', 'outer greet')
		'mylib/examples/demo/v.mod':         "Module { name: 'demo' }\n"
		'mylib/examples/demo/greet/greet.v': module_source('greet', 'demo greet')
		'mylib/examples/demo/main.v':        mylib_user
	}, {
		'mylib/examples/demo/main.v': ['outer root', 'outer greet']
	})
}

fn test_installed_modules_keep_their_priority_over_an_inner_checkout() {
	check_project_programs('priority', {
		'installed/mylib/v.mod':         mylib_manifest
		'installed/mylib/mylib.v':       module_source('mylib', 'installed root')
		'installed/mylib/greet/greet.v': module_source('greet', 'installed greet')
		'mylib/v.mod':                   mylib_manifest
		'mylib/mylib.v':                 module_source('mylib', 'outer root')
		'mylib/greet/greet.v':           module_source('greet', 'outer greet')
		'mylib/wt/copy/v.mod':           mylib_manifest
		'mylib/wt/copy/mylib.v':         module_source('mylib', 'copy root')
		'mylib/wt/copy/greet/greet.v':   module_source('greet', 'copy greet')
		'mylib/wt/copy/tests/use.v':     mylib_user
	}, {
		'mylib/wt/copy/tests/use.v': ['installed root', 'installed greet']
	})
}

fn test_missing_cli_suggests_install_only_for_the_extracted_module() {
	root := project_workspace('cli')
	defer { os.rmdir_all(root) or {} }
	write_project_files(root, {
		'v.mod':  "Module { name: 'demo' }\n"
		'main.v': 'module main\nimport cli\nfn main() { println(cli.who()) }\n'
	})
	env := {
		'VMODULES': os.join_path(root, 'installed')
		'VFLAGS':   ''
	}
	args := ['-nocache', '-check', 'main.v']
	missing := cmdexec.run_in_merged_with_env(@VEXE, args, root, env)
	assert missing.exit_code != 0
	assert missing.output.contains('cannot import module "cli" (not found)'), missing.output
	assert missing.output.contains('v install cli'), missing.output

	write_project_files(root, {
		'installed/cli/cli.v': module_source('cli', 'installed')
	})
	installed := cmdexec.run_in_merged_with_env(@VEXE, args, root, env)
	assert installed.exit_code == 0, installed.output
	assert !installed.output.contains('v install cli'), installed.output
}
