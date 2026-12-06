module util

import os
import time

const concurrent_install_probe = 'module-install-wait-probe'

fn testsuite_begin() {
	if os.args.len != 2 || os.args[1] != concurrent_install_probe {
		return
	}
	ensure_modules_for_tool_are_installed('vdoc', '', false) or {
		eprintln(err)
		exit(1)
	}
	exit(0)
}

fn test_dev_dependencies_for_tool() {
	base := os.join_path(os.vtmp_dir(), 'util_module_deps_manifest_${os.getpid()}')
	os.rmdir_all(base) or {}
	old_vexe := os.getenv_opt('VEXE')
	os.setenv('VEXE', os.join_path(base, 'v'), true)
	write_tool_manifest(base)!
	defer {
		restore_env('VEXE', old_vexe)
		os.rmdir_all(base) or {}
	}
	// A tool declares its dependencies in its own `v.mod`, so this reads the tool
	// rather than a table the compiler carries.
	assert dev_dependencies_for_tool('vdoc') == ['markdown']
	assert external_modules_for_tool('vdoc') == ['markdown']
	// A tool with no `v.mod`, and a name that is not a tool.
	assert dev_dependencies_for_tool('vfmt') == []
	assert dev_dependencies_for_tool('') == []
	assert dev_dependencies_for_tool('../vdoc') == []
}

fn test_the_bundled_vdoc_has_no_dev_dependencies() {
	// vdoc renders markdown with `x.markdown` from vlib, so it needs nothing to be installed.
	assert dev_dependencies_for_tool('vdoc') == []
}

fn write_tool_manifest(root string) ! {
	dir := os.join_path(root, 'cmd', 'tools', 'vdoc')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'v.mod'), "Module {\n\tdev_dependencies: ['markdown']\n}\n")!
}

fn test_ensure_modules_for_tool_are_installed_keeps_installed_modules() {
	base := os.join_path(os.vtmp_dir(), 'util_module_deps_${os.getpid()}')
	os.rmdir_all(base) or {}
	vmodules := os.join_path(base, 'vmodules')
	markdown_dir := os.join_path(vmodules, 'markdown')
	os.mkdir_all(markdown_dir)!
	os.write_file(os.join_path(markdown_dir, 'v.mod'), "Module {\n\tname: 'markdown'\n}\n")!
	old_vmodules := os.getenv_opt('VMODULES')
	old_vexe := os.getenv_opt('VEXE')
	// VEXE points to a missing program, so that a clone or an update would fail.
	os.setenv('VEXE', os.join_path(base, 'missing_v'), true)
	write_tool_manifest(base)!
	os.setenv('VMODULES', vmodules, true)
	defer {
		restore_env('VMODULES', old_vmodules)
		restore_env('VEXE', old_vexe)
		os.rmdir_all(base) or {}
	}
	// An already installed module must be reused as is, without cloning or updating it.
	ensure_modules_for_tool_are_installed('vdoc', '', false)!
	assert os.ls(markdown_dir)! == ['v.mod']
	// Tools without external dependencies install nothing.
	ensure_modules_for_tool_are_installed('vfmt', '', false)!
	assert os.ls(vmodules)! == ['markdown']
}

fn write_markdown_module(root string) ! {
	markdown_dir := os.join_path(root, 'markdown')
	os.mkdir_all(markdown_dir)!
	os.write_file(os.join_path(markdown_dir, 'v.mod'), "Module {\n\tname: 'markdown'\n}\n")!
	os.write_file(os.join_path(markdown_dir, 'markdown.v'), 'module markdown\n')!
}

fn restore_env(name string, value ?string) {
	if v := value {
		os.setenv(name, v, true)
	} else {
		os.unsetenv(name)
	}
}

// install_is_attempted reports whether the `markdown` module of `vdoc` had to be installed,
// since it could not be found. The tests point VEXE at a missing program, so that every
// install attempt fails at once, and the network is never reached.
fn install_is_attempted(tool_source string) bool {
	ensure_modules_for_tool_are_installed('vdoc', tool_source, false) or {
		assert err.msg().contains('Install it with `v install markdown`')
		return true
	}
	return false
}

fn test_ensure_modules_for_tool_are_installed_searches_every_module_root() {
	base := os.join_path(os.vtmp_dir(), 'util_module_deps_roots_${os.getpid()}')
	os.rmdir_all(base) or {}
	first_root := os.join_path(base, 'first')
	later_root := os.join_path(base, 'later')
	os.mkdir_all(first_root)!
	old_vmodules := os.getenv_opt('VMODULES')
	old_vexe := os.getenv_opt('VEXE')
	os.setenv('VEXE', os.join_path(base, 'missing_v'), true)
	write_tool_manifest(base)!
	os.setenv('VMODULES', [first_root, later_root].join(os.path_delimiter), true)
	defer {
		restore_env('VMODULES', old_vmodules)
		restore_env('VEXE', old_vexe)
		os.rmdir_all(base) or {}
	}
	// A module that no root has is installed, and a failed install says how to do it manually.
	assert install_is_attempted('')
	// A module in the `vlib` next to VEXE is used, since the compiler searches that first.
	vlib := os.join_path(base, 'vlib')
	write_markdown_module(vlib)!
	assert !install_is_attempted('')
	os.rmdir_all(vlib)!
	// A module in a later VMODULES root is used, even though the first root does not have it.
	write_markdown_module(later_root)!
	assert !install_is_attempted('')
	// So is a package with a `v.mod`, that keeps its sources elsewhere, like in `src/`.
	os.rmdir_all(os.join_path(later_root, 'markdown'))!
	package_dir := os.join_path(later_root, 'markdown')
	os.mkdir_all(os.join_path(package_dir, 'src'))!
	os.write_file(os.join_path(package_dir, 'v.mod'), "Module {\n\tname: 'markdown'\n\tbase_url: 'src'\n}\n")!
	os.write_file(os.join_path(package_dir, 'src', 'markdown.v'), 'module markdown\n')!
	assert !install_is_attempted('')
	assert os.ls(first_root)! == []
}

fn test_ensure_modules_for_tool_are_installed_searches_the_tool_project_and_its_parents() {
	base := os.join_path(os.vtmp_dir(), 'util_module_deps_project_${os.getpid()}')
	os.rmdir_all(base) or {}
	vmodules := os.join_path(base, 'vmodules')
	workspace := os.join_path(base, 'workspace')
	project := os.join_path(workspace, 'project')
	tool_source := os.join_path(project, 'cmd', 'tools', 'vdoc')
	os.mkdir_all(vmodules)!
	os.mkdir_all(tool_source)!
	os.write_file(os.join_path(project, 'v.mod'), "Module {\n\tname: 'project'\n}\n")!
	os.write_file(os.join_path(tool_source, 'vdoc.v'), 'module main\n\nimport markdown\n')!
	old_vmodules := os.getenv_opt('VMODULES')
	old_vexe := os.getenv_opt('VEXE')
	os.setenv('VEXE', os.join_path(base, 'missing_v'), true)
	write_tool_manifest(base)!
	os.setenv('VMODULES', vmodules, true)
	defer {
		restore_env('VMODULES', old_vmodules)
		restore_env('VEXE', old_vexe)
		os.rmdir_all(base) or {}
	}
	// The compiler resolves a module in the tool's project root, like `<vroot>/markdown`.
	write_markdown_module(project)!
	assert !install_is_attempted(tool_source)
	assert !install_is_attempted(os.join_path(tool_source, 'vdoc.v'))
	// It also resolves one that is checked out next to the project.
	os.rmdir_all(os.join_path(project, 'markdown'))!
	write_markdown_module(workspace)!
	assert !install_is_attempted(tool_source)
	assert os.ls(vmodules)! == []
}

fn test_ensure_modules_for_tool_are_installed_accepts_a_module_installed_concurrently() {
	$if windows {
		return
	}
	base := os.join_path(os.vtmp_dir(), 'util_module_deps_concurrent_${os.getpid()}')
	os.rmdir_all(base) or {}
	vmodules := os.join_path(base, 'vmodules')
	os.mkdir_all(vmodules)!
	// This stands in for `v retry -- git clone <url> <destination>`, while another `v` process
	// installs the module first: the destination gets populated, and this clone fails, like a
	// `git clone` into a folder that is not empty does.
	fake_vexe := os.join_path(base, 'fake_v')
	os.write_file(fake_vexe, '#!/bin/sh\nmkdir -p "\$6" && echo "module markdown" > "\$6/markdown.v"\nexit 128\n')!
	os.chmod(fake_vexe, 0o755)!
	old_vmodules := os.getenv_opt('VMODULES')
	old_vexe := os.getenv_opt('VEXE')
	os.setenv('VEXE', fake_vexe, true)
	write_tool_manifest(base)!
	os.setenv('VMODULES', vmodules, true)
	defer {
		restore_env('VMODULES', old_vmodules)
		restore_env('VEXE', old_vexe)
		os.rmdir_all(base) or {}
	}
	ensure_modules_for_tool_are_installed('vdoc', '', false)!
	assert os.is_file(os.join_path(vmodules, 'markdown', 'markdown.v'))
}

fn test_ensure_modules_for_tool_are_installed_waits_for_a_concurrent_install_to_finish() {
	$if windows {
		return
	}
	base := os.join_path(os.vtmp_dir(), 'util_module_deps_in_progress_${os.getpid()}')
	os.rmdir_all(base) or {}
	vmodules := os.join_path(base, 'vmodules')
	os.mkdir_all(vmodules)!
	// The failed clone finds the other install's repository before it has any module sources.
	fake_vexe := os.join_path(base, 'fake_v')
	os.write_file(fake_vexe, '#!/bin/sh\nmkdir -p "\$6/.git"\nexit 128\n')!
	os.chmod(fake_vexe, 0o755)!
	old_vmodules := os.getenv_opt('VMODULES')
	old_vexe := os.getenv_opt('VEXE')
	os.setenv('VEXE', fake_vexe, true)
	write_tool_manifest(base)!
	os.setenv('VMODULES', vmodules, true)
	defer {
		restore_env('VMODULES', old_vmodules)
		restore_env('VEXE', old_vexe)
		os.rmdir_all(base) or {}
	}

	mut child := os.new_process(os.executable())
	child.set_args([concurrent_install_probe])
	child.set_redirect_stdio_merged()
	child.use_pgroup = true
	child.run()
	defer {
		if child.is_alive() {
			child.signal_pgkill()
		}
		child.wait()
		child.close()
	}
	module_file := os.join_path(vmodules, 'markdown', 'markdown.v')
	wait := time.new_stopwatch()
	mut output := ''
	mut observed_wait := false
	for child.is_alive() && wait.elapsed() < 10 * time.second {
		output += child.stdout_read()
		if !observed_wait && output.contains('Waiting for another process to finish installing the module') {
			// Complete the simulated install after the child has entered the wait loop.
			os.write_file(module_file, 'module markdown\n')!
			observed_wait = true
		}
		time.sleep(10 * time.millisecond)
	}
	output += child.stdout_read()
	assert !child.is_alive(), output
	assert observed_wait, output
	assert child.code == 0, output
	assert os.read_file(module_file)! == 'module markdown\n'
}

fn test_ensure_modules_for_tool_are_installed_reports_an_interrupted_install() {
	base := os.join_path(os.vtmp_dir(), 'util_module_deps_interrupted_${os.getpid()}')
	os.rmdir_all(base) or {}
	vmodules := os.join_path(base, 'vmodules')
	markdown_dir := os.join_path(vmodules, 'markdown')
	// An interrupted `git clone` leaves the destination with only its `.git` folder, which
	// then does not change anymore.
	git_dir := os.join_path(markdown_dir, '.git')
	os.mkdir_all(git_dir)!
	os.write_file(os.join_path(git_dir, 'HEAD'), 'ref: refs/heads/master\n')!
	an_hour_ago := time.now().unix() - 3600
	for path in [os.join_path(git_dir, 'HEAD'), git_dir, markdown_dir] {
		os.utime(path, an_hour_ago, an_hour_ago)!
	}
	old_vmodules := os.getenv_opt('VMODULES')
	old_vexe := os.getenv_opt('VEXE')
	os.setenv('VEXE', os.join_path(base, 'missing_v'), true)
	write_tool_manifest(base)!
	os.setenv('VMODULES', vmodules, true)
	defer {
		restore_env('VMODULES', old_vmodules)
		restore_env('VEXE', old_vexe)
		os.rmdir_all(base) or {}
	}
	// That is reported at once, instead of waiting for it to finish, and it is left as it is.
	started := time.now()
	mut reported := false
	ensure_modules_for_tool_are_installed('vdoc', '', false) or {
		assert err.msg().contains('looks like an interrupted install: remove ${markdown_dir}')
		reported = true
	}
	assert reported
	assert time.since(started) < concurrent_install_stale_time
	assert os.ls(markdown_dir)! == ['.git']
}

fn test_wait_for_concurrent_install_gives_up() {
	base := os.join_path(os.vtmp_dir(), 'util_module_deps_wait_${os.getpid()}')
	os.rmdir_all(base) or {}
	defer {
		os.rmdir_all(base) or {}
	}
	mod_dir := os.join_path(base, 'markdown')
	// Without an install in progress, there is nothing to wait for.
	assert !wait_for_concurrent_install(mod_dir, time.minute, time.minute)!
	os.mkdir_all(mod_dir)!
	assert !wait_for_concurrent_install(mod_dir, time.minute, time.minute)!
	// An install that does not finish in time counts as failed.
	git_dir := os.join_path(mod_dir, '.git')
	os.mkdir_all(git_dir)!
	timeout := 100 * time.millisecond
	wait := time.new_stopwatch()
	mut failed := false
	wait_for_concurrent_install(mod_dir, timeout, time.minute) or {
		assert err.msg().contains('another process started installing it into ${mod_dir}, but did not finish')
		failed = true
	}
	assert failed
	assert wait.elapsed() >= timeout
	// Old timestamps represent an interrupted install.
	an_hour_ago := time.now().unix() - 3600
	for path in [git_dir, mod_dir] {
		os.utime(path, an_hour_ago, an_hour_ago)!
	}
	failed = false
	wait_for_concurrent_install(mod_dir, time.minute, time.second) or {
		assert err.msg().contains('looks like an interrupted install')
		failed = true
	}
	assert failed
	assert wait.elapsed() < time.minute
}
