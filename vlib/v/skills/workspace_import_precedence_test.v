import os

fn test_workflow_workspace_import_order_matches_the_compiler() ! {
	work := os.join_path(os.vtmp_dir(), 'skill_workspace_order_${os.getpid()}')
	previous_modules := os.getenv_opt('VMODULES')
	defer {
		if value := previous_modules {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
		os.rmdir_all(work) or {}
	}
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
	os.setenv('VMODULES', installed_root, true)
	program := os.join_path(work, 'app')
	local := os.exec([@VEXE, '-nocache', '-o', program, 'run', main_file])
	assert local.exit_code == 0, local.output
	assert local.output.trim_space() == 'workspace'
	explicit := os.exec([@VEXE, '-nocache', '-path', '@vlib|@vmodules', '-o', program, 'run',
		main_file])
	assert explicit.exit_code == 0, explicit.output
	assert explicit.output.trim_space() == 'installed'
}
