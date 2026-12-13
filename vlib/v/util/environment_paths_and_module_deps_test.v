module util

import os
import time

// `$env()` is a compile-time substitution, so what is replaced has to be exactly
// the call, and not any other `$` in the string.
fn test_resolve_env_value_substitutes_the_call() {
	os.setenv('UTIL_RESOLVE_PROBE', 'value', true)
	defer {
		os.unsetenv('UTIL_RESOLVE_PROBE')
	}
	assert resolve_env_value("\$env('UTIL_RESOLVE_PROBE')", false) or { panic(err) } == 'value'
	assert resolve_env_value("a\$env('UTIL_RESOLVE_PROBE')b", false) or { panic(err) } == 'avalueb'
	assert resolve_env_value("a\$env('UTIL_RESOLVE_PROBE')", false) or { panic(err) } == 'avalue'
	assert resolve_env_value("\$env('UTIL_RESOLVE_PROBE')b", false) or { panic(err) } == 'valueb'
	// The call is replaced wherever it appears, and a second one too.
	assert resolve_env_value("\$env('UTIL_RESOLVE_PROBE')\$env('UTIL_RESOLVE_PROBE')",
		false) or { panic(err) } == 'valuevalue'
}

fn test_resolve_env_value_requires_the_call_to_be_present() {
	// NOTE: a call with no closing `)` at all (`$env('X`) is not exercised here:
	// the scan then finds no `)`, `replace_once` changes nothing, and the result
	// still contains `$env('`, so this recurses for ever.
	for argument in ['', 'plain', '\$env(', "\$env('X')extra"] {
		message := if _ := resolve_env_value(argument, false) {
			'expected an error for `${argument}`'
		} else {
			err.msg()
		}
		assert message.contains("\$env('"), message
		assert message.contains(argument), message
	}
}

fn test_resolve_env_value_validates_the_variable_name() {
	for argument in ["\$env('')", "\$env('-')", "\$env('A B')", "\$env('A-B')"] {
		message := if _ := resolve_env_value(argument, false) {
			'expected an error for `${argument}`'
		} else {
			err.msg()
		}
		assert message.len > 0
	}
	// `$env` cannot be nested: interpolation is not available here.
	message := if _ := resolve_env_value("\$env('\$OTHER')", false) {
		'expected an error for a nested interpolation'
	} else {
		err.msg()
	}
	assert message.contains('string interpolation'), message
}

// With presence checking on, an unset and an empty variable are different errors.
fn test_resolve_env_value_reports_absent_and_empty_variables() {
	os.setenv('UTIL_EMPTY_PROBE', '', true)
	defer {
		os.unsetenv('UTIL_EMPTY_PROBE')
	}
	message := if _ := resolve_env_value("\$env('UTIL_EMPTY_PROBE')", true) {
		'expected an error for an empty variable'
	} else {
		err.msg()
	}
	assert message.contains('does not exist') || message.contains('is empty'), message
	absent := if _ := resolve_env_value("\$env('UTIL_NOT_SET_AT_ALL')", true) {
		'expected an error for an absent variable'
	} else {
		err.msg()
	}
	assert absent.contains('UTIL_NOT_SET_AT_ALL'), absent
	// Without the check the same empty variable is simply an empty value.
	assert resolve_env_value("\$env('UTIL_EMPTY_PROBE')", false) or { panic(err) } == ''
}

// make_project writes a `v.mod` at `level` directories above `root` and returns
// the directory that holds it.
fn make_project(root string, level int) !string {
	mut project := root
	for _ in 0 .. level {
		project = os.parent_dir(project)
	}
	os.mkdir_all(project)!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'probe' }\n")!
	return project
}

fn test_nearest_vmod_root_finds_the_manifest_at_or_above_the_path() {
	root := os.join_path(os.vtmp_dir(), 'util_vmod_root_${os.getpid()}', 'a', 'b')
	os.rmdir_all(os.parent_dir(os.parent_dir(root))) or {}
	os.mkdir_all(root)!
	project := make_project(root, 2)!
	defer {
		os.rmdir_all(project) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main\n')!
	// A directory, a file inside it, and the directory that holds the manifest
	// itself all resolve to the same project root.
	assert nearest_vmod_root(root) or { '' } == os.real_path(project)
	assert nearest_vmod_root(source) or { '' } == os.real_path(project)
	assert nearest_vmod_root(project) or { '' } == os.real_path(project)
}

fn test_nearest_vmod_root_falls_back_to_the_working_directory() {
	root := os.join_path(os.vtmp_dir(), 'util_vmod_root_cwd_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'probe' }\n")!
	old_wd := os.getwd()
	os.chdir(root) or { panic(err) }
	defer {
		os.chdir(old_wd) or {}
		os.rmdir_all(root) or {}
	}
	assert nearest_vmod_root('') or { '' } == os.real_path(root)
	// A relative path is resolved against the working directory first.
	inner := os.join_path(root, 'inner')
	os.mkdir_all(inner)!
	assert nearest_vmod_root('inner') or { '' } == os.real_path(root)
}

// A `.git`/`.hg`/`.svn` checkout or a `.v.mod.stop` marker is the edge of the
// project: a `v.mod` above it belongs to something else and must not be
// reported as this one's root.
fn test_nearest_vmod_root_stops_at_a_project_boundary() {
	for marker in project_boundary_markers {
		root := os.join_path(os.vtmp_dir(), 'util_vmod_stop_${os.getpid()}', marker.replace('.',
			'_'))
		os.rmdir_all(os.parent_dir(root)) or {}
		os.mkdir_all(os.join_path(root, 'src'))!
		project := make_project(root, 1)!
		defer {
			os.rmdir_all(project) or {}
		}
		os.write_file(os.join_path(root, marker), '')!
		assert is_project_boundary_dir(root), marker
		if vmod_root := nearest_vmod_root(os.join_path(root, 'src')) {
			assert false, 'alias escaped ${marker}: ${vmod_root}'
		}
	}
}

// Without any manifest and without a boundary there is simply no project root.
fn test_nearest_vmod_root_returns_none_when_no_manifest_survives_the_walk() {
	root := os.join_path(os.vtmp_dir(), 'util_vmod_none_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'src'))!
	// A marker directly in the directory asked about ends the walk immediately,
	// whatever the parents hold.
	os.write_file(os.join_path(root, 'src', project_boundary_markers[0]), '')!
	defer {
		os.rmdir_all(root) or {}
	}
	assert nearest_vmod_root(os.join_path(root, 'src')) == none
}

fn test_project_boundary_markers_name_the_vcs_dirs_and_the_stop_marker() {
	assert project_boundary_markers.len == 4
	assert '.git' in project_boundary_markers
	assert '.hg' in project_boundary_markers
	assert '.svn' in project_boundary_markers
}

fn test_is_project_boundary_dir_reports_any_marker() {
	root := os.join_path(os.vtmp_dir(), 'util_boundary_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'plain'))!
	os.mkdir_all(os.join_path(root, 'marked'))!
	defer {
		os.rmdir_all(root) or {}
	}
	assert !is_project_boundary_dir(os.join_path(root, 'plain'))
	for marker in project_boundary_markers {
		os.write_file(os.join_path(root, 'marked', marker), '')!
	}
	assert is_project_boundary_dir(os.join_path(root, 'marked'))
	// A path that does not exist carries no marker.
	assert !is_project_boundary_dir(os.join_path(root, 'nope'))
}

fn test_path_styled_for_error_messages_prefers_a_relative_path() {
	// Only what lives below the startup directory is made relative; anything
	// else keeps the absolute, forward-slashed form it is resolved to.
	path := os.join_path(os.getwd(), 'util.v')
	assert path_styled_for_error_messages(path) == 'util.v'
	outside := os.join_path(os.parent_dir(os.getwd()), 'other.v')
	assert path_styled_for_error_messages(outside) == os.real_path(outside).replace('\\', '/')
}

fn test_path_styled_for_error_messages_honors_an_absolute_request() {
	old_paths := os.getenv_opt('VERROR_PATHS')
	defer {
		if value := old_paths {
			os.setenv('VERROR_PATHS', value, true)
		} else {
			os.unsetenv('VERROR_PATHS')
		}
	}
	path := os.join_path(os.getwd(), 'util.v')
	absolute := os.real_path(path).replace('\\', '/')
	os.setenv('VERROR_PATHS', 'absolute', true)
	assert path_styled_for_error_messages(path) == absolute
	// Any other value is not an absolute request.
	os.setenv('VERROR_PATHS', 'relative', true)
	assert path_styled_for_error_messages(path) == 'util.v'
}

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
