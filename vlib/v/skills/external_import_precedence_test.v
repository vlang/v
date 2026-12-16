import os
import v.tempname

fn test_external_dependency_imports_stdlib_despite_project_shadow() {
	root := os.join_path(os.vtmp_dir(), 'v3_external_import_scope_${tempname.unique_token()}')
	previous_modules := os.getenv_opt('VMODULES')
	defer {
		if value := previous_modules {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
		os.rmdir_all(root) or {}
	}
	project := os.join_path(root, 'project')
	local := os.join_path(project, 'math')
	sub := os.join_path(project, 'sub')
	callback := os.join_path(project, 'project_callback')
	installed := os.join_path(root, 'installed')
	dependency := os.join_path(installed, 'project_scope_dep')
	for dir in [local, sub, callback, dependency] {
		os.mkdir_all(dir)!
	}
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'project' }\n")!
	os.write_file(os.join_path(dependency, 'v.mod'), "Module { name: 'project_scope_dep' }\n")!
	os.write_file(os.join_path(callback, 'callback.v'),
		'module project_callback\npub fn input() f64 { return 1.0 }\n')!
	os.write_file(os.join_path(dependency, 'dep.v'),
		'module project_scope_dep\nimport math\nimport project_callback\npub fn finite() bool { return math.is_finite(project_callback.input()) }\n')!
	os.write_file(os.join_path(local, 'math.v'),
		'module math\npub fn custom_only() int { return 42 }\n')!
	dep_main := os.join_path(project, 'main.v')
	local_main := os.join_path(sub, 'main.v')
	os.write_file(dep_main,
		'import project_scope_dep\nfn main() { println(project_scope_dep.finite()) }\n')!
	os.write_file(local_main, 'import math\nfn main() { println(math.custom_only()) }\n')!

	os.setenv('VMODULES', installed, true)
	for file, expected in {
		dep_main:   'true'
		local_main: '42'
	} {
		program := os.join_path(root, 'app')
		result := os.exec([@VEXE, '-nocache', '-o', program, 'run', file])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == expected
	}
}
