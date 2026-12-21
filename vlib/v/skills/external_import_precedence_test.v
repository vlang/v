import os
import v.cmdexec
import v.tempname

fn test_external_dependency_imports_stdlib_despite_project_shadow() {
	root := os.join_path(os.vtmp_dir(), 'v_external_import_scope_${tempname.unique_token()}')
	defer { os.rmdir_all(root) or {} }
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

	env := {
		'VMODULES': installed
	}
	dep_job := spawn cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-o',
		os.join_path(root, 'dep_app'), 'run', dep_main], '', env)
	project_run := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-o',
		os.join_path(root, 'local_app'), 'run', local_main], '', env)
	dep_run := dep_job.wait()
	assert dep_run.exit_code == 0, dep_run.output
	assert dep_run.output.trim_space() == 'true'
	assert project_run.exit_code == 0, project_run.output
	assert project_run.output.trim_space() == '42'
}
