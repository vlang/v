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

// run_program_with_modules runs `file` below `root` with the installed modules of
// `root`/installed, and returns the lines that it prints.
fn run_program_with_modules(root string, file string) []string {
	res := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', 'run',
		os.join_path(root, file)], root, {
		'VMODULES': os.join_path(root, 'installed')
		'VFLAGS':   ''
	})
	assert res.exit_code == 0, '${file}: ${res.output}'
	return res.output.trim_space().split_into_lines()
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
	root := project_workspace('nested')
	defer { os.rmdir_all(root) or {} }
	write_project_files(root, {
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
	})
	assert run_program_with_modules(root, 'mylib/wt/copy/tests/use.v') == ['copy root', 'copy greet']
	assert run_program_with_modules(root, 'mylib/tests/use.v') == ['outer root', 'outer greet']
	// What the inner checkout does not have is still looked up above it.
	assert run_program_with_modules(root, 'mylib/wt/copy/tests/use_outer.v') == [
		'outer only',
		'outer no_source',
	]
}

// The tests of a project can be a project of their own, with another name.
fn test_a_project_inside_an_inner_checkout_imports_the_modules_of_that_checkout() {
	root := project_workspace('nested_tests')
	defer { os.rmdir_all(root) or {} }
	write_project_files(root, {
		'mylib/v.mod':                 mylib_manifest
		'mylib/mylib.v':               module_source('mylib', 'outer root')
		'mylib/greet/greet.v':         module_source('greet', 'outer greet')
		'mylib/wt/copy/v.mod':         mylib_manifest
		'mylib/wt/copy/mylib.v':       module_source('mylib', 'copy root')
		'mylib/wt/copy/greet/greet.v': module_source('greet', 'copy greet')
		'mylib/wt/copy/tests/v.mod':   "Module { name: 'mylib_tests' }\n"
		'mylib/wt/copy/tests/use.v':   mylib_user
	})
	assert run_program_with_modules(root, 'mylib/wt/copy/tests/use.v') == ['copy root', 'copy greet']
}

fn test_an_inner_checkout_with_a_base_url_imports_its_own_modules() {
	root := project_workspace('base_url')
	defer { os.rmdir_all(root) or {} }
	manifest := "Module { name: 'mylib' base_url: 'src' }\n"
	write_project_files(root, {
		'mylib/v.mod':                 manifest
		'mylib/src/mylib.v':           module_source('mylib', 'outer root')
		'mylib/src/greet/a.v':         module_source('greet', 'outer greet')
		'mylib/tests/use.v':           mylib_user
		'mylib/wt/copy/v.mod':         manifest
		'mylib/wt/copy/src/mylib.v':   module_source('mylib', 'copy root')
		'mylib/wt/copy/src/greet/a.v': module_source('greet', 'copy greet')
		'mylib/wt/copy/tests/use.v':   mylib_user
	})
	assert run_program_with_modules(root, 'mylib/wt/copy/tests/use.v') == ['copy root', 'copy greet']
	assert run_program_with_modules(root, 'mylib/tests/use.v') == ['outer root', 'outer greet']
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
	root := project_workspace(name)
	defer { os.rmdir_all(root) or {} }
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
	write_project_files(root, {
		'mylib/v.mod':                            manifest
		'mylib/${runtime_dir}/runtime.v':         module_source('runtime', 'outer runtime')
		'mylib/wt/copy/v.mod':                    manifest
		'mylib/wt/copy/${runtime_dir}/runtime.v': module_source('runtime', 'copy runtime')
		'mylib/wt/copy/tests/first.v':            'module main\n\nimport mylib.runtime as own\nimport sync.pool\n' + body
		'mylib/wt/copy/tests/last.v':             'module main\n\nimport sync.pool\nimport mylib.runtime as own\n' + body
	})
	for file in ['first.v', 'last.v'] {
		assert run_program_with_modules(root, 'mylib/wt/copy/tests/${file}') == [
			'copy runtime',
		], file
	}
}

// A program can carry the name of the library that it uses, and have a module or a
// folder of programs with the name of one of the library's modules.
fn test_a_program_named_like_a_library_still_imports_the_library() {
	root := project_workspace('named_like_library')
	defer { os.rmdir_all(root) or {} }
	write_project_files(root, {
		'mylib/v.mod':                      mylib_manifest
		'mylib/mylib.v':                    module_source('mylib', 'library root')
		'mylib/greet/greet.v':              module_source('greet', 'library greet')
		'mylib/examples/demo/v.mod':        mylib_manifest
		'mylib/examples/demo/main.v':       mylib_user
		'mylib/examples/demo/greet/tool.v': "/*\nmodule greet\n*/\nmodule main\n\nfn main() {\n\tprintln('example:\nmodule greet\n')\n}\n"
		'app/v.mod':                        mylib_manifest
		'app/main.v':                       mylib_user
		'app/greet/greet.v':                module_source('greet', 'app greet')
	})
	library := ['library root', 'library greet']
	assert run_program_with_modules(root, 'mylib/examples/demo/main.v') == library
	assert run_program_with_modules(root, 'app/main.v') == library
}

fn test_a_project_inside_another_project_still_imports_the_outer_one() {
	root := project_workspace('other_name')
	defer { os.rmdir_all(root) or {} }
	write_project_files(root, {
		'mylib/v.mod':                       mylib_manifest
		'mylib/mylib.v':                     module_source('mylib', 'outer root')
		'mylib/greet/greet.v':               module_source('greet', 'outer greet')
		'mylib/examples/demo/v.mod':         "Module { name: 'demo' }\n"
		'mylib/examples/demo/greet/greet.v': module_source('greet', 'demo greet')
		'mylib/examples/demo/main.v':        mylib_user
	})
	assert run_program_with_modules(root, 'mylib/examples/demo/main.v') == [
		'outer root',
		'outer greet',
	]
}

fn test_installed_modules_keep_their_priority_over_an_inner_checkout() {
	root := project_workspace('priority')
	defer { os.rmdir_all(root) or {} }
	write_project_files(root, {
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
	})
	assert run_program_with_modules(root, 'mylib/wt/copy/tests/use.v') == [
		'installed root',
		'installed greet',
	]
}
