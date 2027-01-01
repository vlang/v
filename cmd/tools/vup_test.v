import arrays
import os
import v.cmdexec
import v.skills

const vexe = @VEXE
const vroot = os.dir(vexe)
const vup_report_dir = os.join_path(os.vtmp_dir(), 'vup_report_${os.getpid()}')
const vup_test_tools_dir = os.join_path(os.abs_path(os.vtmp_dir()), 'vup_test_tools_${os.getpid()}')

fn testsuite_begin() {
	os.rmdir_all(vup_test_tools_dir) or {}
}

fn testsuite_end() {
	os.rmdir_all(vup_test_tools_dir) or {}
}

fn vup_test_tool(name string) !string {
	tool := os.join_path(vup_test_tools_dir, name)
	if !os.is_executable(tool) {
		os.mkdir_all(vup_test_tools_dir)!
		build := os.exec([vexe, '-o', tool, os.join_path(vroot, 'cmd', 'tools', name + '.v')])
		if build.exit_code != 0 {
			os.rm(tool) or {}
			return error('could not build ${name}: ${build.output}')
		}
	}
	return tool
}

fn vup_host_fixture() !string {
	tool := os.join_path(vup_test_tools_dir, 'vup_host_fixture')
	if os.is_executable(tool) {
		return tool
	}
	os.mkdir_all(vup_test_tools_dir)!
	source := os.read_file(os.join_path(vroot, 'cmd', 'tools', 'vup.v'))!
	deferred := 'defer_cleanup := $if windows {'
	arm64 := '$if windows && arm64 {'
	assert source.count(deferred) == 1
	assert source.count(arm64) == 3
	assert source.count('@VCURRENTHASH') == 1
	// Simulate the platforms per invocation and match the fallback fixture's revision.
	file := '${tool}.v'
	os.write_file(file, source.replace_each([
		deferred,
		'defer_cleanup := if os.getenv("VUP_TEST_HOST") == "windows" {',
		'$else {\n\t\tfalse',
		'else {\n\t\tfalse',
		arm64,
		'if os.getenv("VUP_TEST_HOST") == "windows-arm64" {',
		'$else {\n\t\tcommand = if',
		'else {\n\t\tcommand = if',
		'@VCURRENTHASH',
		"'abcdef0'",
	]))!
	build := os.exec([vexe, '-o', tool, file])
	if build.exit_code != 0 {
		os.rm(tool) or {}
		return error('could not build the vup host fixture: ${build.output}')
	}
	return tool
}

// held_back_line and held_back_hint are what `v up` says about the skills it
// leaves alone, whether they were edited or have no install record.
const held_back_line = '> skills: left alone because they were edited locally or have no install record: '
const held_back_hint = '> skills: run `v skills update --global --dry-run` to see why, or `v skills update --global --force` to overwrite them'

// skills_fixture builds a fake V checkout holding `bundled` skill bundles, plus
// an install directory to install them into. It returns the checkout, the
// install directory, and the root holding both, which the caller removes.
fn skills_fixture(bundled []string) !(string, string, string) {
	root := os.join_path(os.vtmp_dir(), 'vup_skills_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'vroot', 'vlib', 'v', 'skills'))!
	fake_vroot := os.join_path(root, 'vroot')
	for name in bundled {
		dir := os.join_path(fake_vroot, 'vlib', 'v', 'skills', name)
		os.mkdir_all(os.join_path(dir, 'references'))!
		os.write_file(os.join_path_single(dir, skills.entry_file),
			'---\nname: ${name}\ndescription: Test the ${name} skill.\n---\n\n# ${name}\n')!
		os.write_file(os.join_path(dir, 'references', 'note.md'), 'note\n')!
	}
	install_dir := os.join_path(root, 'installed')
	os.mkdir_all(install_dir)!
	return fake_vroot, install_dir, root
}

// install copies the bundled `name` into `dir` through the real installer, so
// the test exercises the provenance that `v skills add` would leave behind.
fn install(fake_vroot string, dir string, name string) ! {
	skill := skills.find(fake_vroot, name) or {
		panic('no bundled skill called ${name}')
	}
	skills.install(skill, dir, skills.InstallOptions{})!
}

// rebundle rewrites the bundled `SKILL.md` of `name`, leaving the installation
// behind it.
fn rebundle(fake_vroot string, name string) ! {
	os.write_file(os.join_path_single(os.join_path(fake_vroot, 'vlib', 'v', 'skills', name),
		skills.entry_file),
		'---\nname: ${name}\ndescription: Test the ${name} skill.\n---\n\n# ${name}\n\nNew body.\n')!
}

// vup_report_fixture adds the real tool to the checkout. Host simulations build their own.
fn vup_report_fixture() !(string, string, string, string) {
	root, home, bin_dir := vup_report_checkout(vup_report_dir)!
	return root, home, vup_test_tool('vup')!, bin_dir
}

// vup_report_checkout builds a checkout `v up` can run against without a network:
// stand-ins for git and make, a compiler stub reporting one fixed revision, and
// an empty home directory for the skills. The checkout holds bundles for
// `alpha`, `beta` and `gamma`, so a test can install them and then decide which
// of them go stale and which are edited in place.
// It returns the checkout, the home directory and a PATH holding only the stand-ins.
fn vup_report_checkout(path string) !(string, string, string) {
	mut root := path
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	// Match the checkout's physical path when macOS exposes /tmp through /private/tmp.
	root = os.real_path(root)
	home := os.join_path(root, 'home')
	os.mkdir_all(os.join_path(home, '.agents', 'skills')) or { panic(err) }
	for name in ['alpha', 'beta', 'gamma'] {
		dir := os.join_path(root, 'vlib', 'v', 'skills', name)
		os.mkdir_all(os.join_path(dir, 'references'))!
		os.write_file(os.join_path_single(dir, skills.entry_file),
			'---\nname: ${name}\ndescription: The ${name} skill.\n---\n\n# ${name}\n')!
		os.write_file(os.join_path(dir, 'references', 'note.md'), 'note\n')!
	}

	// The stub reports the revision the checkout claims to be at, so `v up` takes
	// the "already updated" path and returns without rebuilding anything. That is
	// the path a routine `v up` takes, and the one that reaches the report.
	git_refs := os.join_path(root, '.git', 'refs', 'heads')
	os.mkdir_all(git_refs)!
	os.write_file(os.join_path(root, '.git', 'HEAD'), 'ref: refs/heads/master\n')!
	os.write_file(os.join_path(git_refs, 'master'),
		'abcdef0123456789abcdef0123456789abcdef01\n')!
	os.mkdir_all(os.join_path(root, 'thirdparty', 'tcc', '.git'))!

	bin_dir := os.join_path(root, 'bin')
	os.mkdir_all(bin_dir)!
	// OpenBSD's POSIX shell has no printf builtin; expose it to the isolated PATH.
	printf := os.find_abs_path_of_executable('printf')!
	os.symlink(printf, os.join_path(bin_dir, 'printf'))!
	// Every stand-in records its call in `calls.log`, so a test can tell that an
	// update never started.
	log_call := 'printf "%s %s\\n" "\${0##*/}" "\$*" >> ' +
		os.quoted_path(os.join_path(root, 'calls.log')) + '\n'
	write_executable(os.join_path(bin_dir, 'git'), '#!/bin/sh\n' + log_call +
		'if [ "\$1" = "-C" ]; then\n  echo "1111111111111111111111111111111111111111"\n' +
		'elif [ "\$1" = "pull" ]; then\n  echo "Already up to date."\nfi\nexit 0\n')!
	write_executable(os.join_path(bin_dir, 'make'), '#!/bin/sh\n' + log_call + 'exit 0\n')!
	// The BSDs and Solaris refresh TCC with `gmake`, which has to be found on PATH.
	write_executable(os.join_path(bin_dir, 'gmake'), '#!/bin/sh\n' + log_call + 'exit 0\n')!
	// `v up -skills` reaches the refresh through the compiler, so the stub answers
	// it and records the call. The log is how a swallowed call would show up, and
	// the exit status is non-zero because it held a skill back, which must not make
	// the compiler update fail.
	write_executable(os.join_path(root, 'v'), '#!/bin/sh\n' + log_call +
		'if [ "\$1" = "skills" ]; then\n  printf "skills %s\\n" "\$*" >> ' +
		os.quoted_path(os.join_path(root, 'skills.log')) +
		'\n  echo "alpha: updated 2 file(s)"\n  echo "beta was edited" >&2\n  exit 1\nfi\n' +
		'echo "V 0.5.2 abcdef0"\nexit 0\n')!

	return root, home, bin_dir
}

// run_vup runs the built tool with only the stand-ins on PATH and `home` as the
// home directory the skills live in.
fn run_vup(root string, home string, tool string, bin_dir string, extra ...string) !os.Result {
	mut args := ['env', 'PATH=${bin_dir}', 'HOME=${home}', 'VEXE=' + os.join_path(root, 'v'), tool]
	args << extra
	return os.exec(args)
}

struct VupCacheFixture {
	command     []string
	log         string
	cache       string
	tmp         string
	v3cache     string
	targets     []string
	config_dirs []string
}

fn vup_cache_fixture(name string, tool string, wipe_tool string) !VupCacheFixture {
	root, home, bin_dir := vup_report_checkout(os.join_path(vup_test_tools_dir, name))!
	write_executable(os.join_path(bin_dir, 'cc'), '#!/bin/sh\nexit 0\n')!
	log := os.join_path(root, 'compiler_calls.log')
	write_executable(os.join_path(root, 'v'), '#!/bin/sh\n' +
		'printf "%s\\n" "\$*" >> ' + os.quoted_path(log) + '\n' +
		'if [ "\$1" = "wipe-cache" ]; then exec ' + os.quoted_path(wipe_tool) + '; fi\n' +
		'echo "V 0.5.2 abcdef0"\nexit 0\n')!
	cache := os.join_path(root, 'module cache')
	tmp := os.join_path(root, 'tmp cache')
	v3cache := os.join_path(root, 'v3 cache')
	tools := os.join_path(root, 'tool cache')
	xdg_cache := os.join_path(home, '.cache')
	targets := [cache, tmp, v3cache, tools, tools + '.untrusted-old',
		os.join_path(xdg_cache, 'v', 'tools'), os.join_path(home, '.vtools'),
		os.join_path(home, '.v', 'tools')]
	config_root := os.join_path(v3cache, 'v3_module_cache_deadbeef')
	config_dirs := []string{len: 128, init: os.join_path(config_root, 'configuration_${index}')}
	command := ['env', 'PATH=${bin_dir}', 'HOME=${home}', 'XDG_CACHE_HOME=${xdg_cache}',
		'VCACHE=${cache}', 'VTMP=${tmp}', 'V3CACHE=${v3cache}', 'VTOOLS_CACHE_DIR=${tools}',
		'VEXE=' + os.join_path(root, 'v'), tool]
	return VupCacheFixture{
		command:     command
		log:         log
		cache:       cache
		tmp:         tmp
		v3cache:     v3cache
		targets:     targets
		config_dirs: config_dirs
	}
}

fn (f VupCacheFixture) seed() ! {
	for target in f.targets {
		os.mkdir_all(target)!
		os.write_file(os.join_path(target, 'stale'), 'old cache data')!
	}
	// Historical configurations, including test selectors, must never be replayed.
	for dir in f.config_dirs {
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, 'stale'), '-gc none -run-only test_selected')!
	}
}

fn (f VupCacheFixture) check_update(result os.Result, should_wipe bool) ! {
	assert result.exit_code == 0, result.output
	for target in f.targets {
		assert os.exists(os.join_path(target, 'stale')) == !should_wipe, target
	}
	if should_wipe {
		assert os.ls(f.cache)!.len == 0
		assert os.ls(f.tmp)!.len == 0
		assert os.ls(f.v3cache)!.len == 0
	} else {
		for dir in f.config_dirs {
			assert os.read_file(os.join_path(dir, 'stale'))! == '-gc none -run-only test_selected'
		}
	}

	calls := os.read_file(f.log)!.split_into_lines()
	assert calls.filter(it == 'wipe-cache').len == if should_wipe { 1 } else { 0 }, calls.str()
	assert !calls.any(it.contains('vup_cache_refresh_') || it.contains('-run-only')), calls.str()
	assert !result.output.contains('Refreshing module cache'), result.output
	assert !result.output.contains('build configurations checked'), result.output
	assert result.output.contains('was wiped.') == should_wipe, result.output
}

fn test_vup_preserves_caches_without_updates_and_wipes_after_rebuilds() ! {
	$if windows {
		return
	}
	// Build the two independent tools concurrently on a cold run.
	os.mkdir_all(vup_test_tools_dir)!
	wipe_build := spawn vup_test_tool('vwipe-cache')
	tool := vup_test_tool('vup') or {
		wipe_build.wait() or {}
		return err
	}
	wipe_tool := wipe_build.wait()!
	primary := vup_cache_fixture('current', tool, wipe_tool)!
	primary.seed()!
	// Repeat the already-current path against the same cache.
	for _ in 0 .. 2 {
		os.write_file(primary.log, '')!
		primary.check_update(os.exec(primary.command), false)!
	}
	// Each forced rebuild needs its own checkout, compiler log and wipe targets.
	fixtures := [primary, vup_cache_fixture('prod', tool, wipe_tool)!,
		vup_cache_fixture('skip_self', tool, wipe_tool)!]
	options := ['-skip_current', '-prod', '-skip_v_self']
	for i, fixture in fixtures {
		if i != 0 {
			fixture.seed()!
		}
		os.write_file(fixture.log, '')!
	}
	mut workers := []thread os.Result{}
	for i, fixture in fixtures {
		workers << spawn os.exec([...fixture.command, options[i]])
	}
	for i, result in workers.wait() {
		fixtures[i].check_update(result, true)!
	}
	primary.seed()!
	os.write_file(primary.log, '')!
	primary.check_update(os.exec([...primary.command, '-v']), false)!
}

fn test_vup_resolves_relative_cache_paths_before_entering_checkout() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	previous_dir := os.getwd()
	defer {
		os.chdir(previous_dir) or {}
		os.rmdir_all(root) or {}
	}
	project := os.join_path(root, 'project with spaces')
	os.mkdir_all(project)!
	log := os.join_path(root, 'cache_paths.log')
	write_executable(os.join_path(root, 'v'), '#!/bin/sh\n' +
		'if [ "\$1" = "wipe-cache" ]; then\n' +
		'  printf "%s\\n" "\$VCACHE" "\$VTMP" "\$V3CACHE" "\$VTOOLS_CACHE_DIR" > ' +
		os.quoted_path(log) + '\n  exit 0\nfi\necho "V 0.5.2 abcdef0"\nexit 0\n')!
	os.chdir(project)!
	for options in [['-prod'], ['-skip_current']] {
		result := os.exec(['env', 'PATH=${bin_dir}', 'HOME=${home}', 'VEXE=' + os.join_path(root, 'v'),
			'VCACHE=.module cache', 'VTMP=.tmp cache', 'V3CACHE=.v3 cache',
			'VTOOLS_CACHE_DIR=.tool cache', tool, ...options])
		assert result.exit_code == 0, result.output
		assert os.read_file(log)!.split_into_lines() == ['.module cache', '.tmp cache', '.v3 cache',
			'.tool cache'].map(os.join_path(project, it))
	}
}

// A relative cache setting is joined to the folder `v up` was started from as it is written, so a
// `..` after a link in it is taken as the system takes it, by the update's own builds and by the
// cache wipe alike. A `v up` started from a folder that was removed stops at a relative setting,
// before it calls the compiler.
fn test_vup_takes_relative_cache_paths_as_the_system_does() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	previous_dir := os.getwd()
	defer {
		os.chdir(previous_dir) or {}
		os.rmdir_all(root) or {}
	}
	project := os.join_path(root, 'project')
	elsewhere := os.join_path(root, 'elsewhere')
	os.mkdir_all(project)!
	os.mkdir_all(os.join_path(elsewhere, 'deep'))!
	os.symlink(os.join_path(elsewhere, 'deep'), os.join_path(project, 'link'))!
	log := os.join_path(root, 'cache_paths.log')
	write_executable(os.join_path(root, 'v'), '#!/bin/sh\n' +
		'printf "%s|%s|%s|%s|%s\\n" "\$1" "\$VCACHE" "\$VTMP" "\$V3CACHE" "\$VTOOLS_CACHE_DIR" >> ' +
		os.quoted_path(log) + '\necho "V 0.5.2 abcdef0"\nexit 0\n')!
	settings := ['link/../module cache', 'link/../tmp cache', 'link/../v3 cache', 'link/../tool cache']
	os.chdir(project)!
	os.write_file(log, '')!
	result := os.exec(['env', 'PATH=${bin_dir}', 'HOME=${home}', 'VEXE=' + os.join_path(root, 'v'),
		'VCACHE=${settings[0]}', 'VTMP=${settings[1]}', 'V3CACHE=${settings[2]}',
		'VTOOLS_CACHE_DIR=${settings[3]}', tool, '-skip_current'])
	assert result.exit_code == 0, result.output
	calls := os.read_file(log)!.split_into_lines()
	expected := settings.map(project + os.path_separator + it).join('|')
	assert calls.len >= 2 && calls.any(it.starts_with('wipe-cache|')), calls.str()
	for call in calls {
		assert call.all_after('|') == expected, calls.str()
	}
	// The system takes `link/..` to be `elsewhere`, where `v up` made the VTMP folder.
	assert os.is_dir(os.join_path(elsewhere, 'tmp cache')), result.output
	assert !os.exists(os.join_path(project, 'tmp cache')), result.output
	gone := os.join_path(root, 'gone')
	os.mkdir_all(gone)!
	os.chdir(gone)!
	os.rmdir(gone)!
	for name in ['VCACHE', 'VTMP', 'V3CACHE', 'VTOOLS_CACHE_DIR'] {
		os.write_file(log, '')!
		mut env := ['PATH=${bin_dir}', 'HOME=${home}', 'VEXE=' + os.join_path(root, 'v')]
		for other in ['VCACHE', 'VTMP', 'V3CACHE', 'VTOOLS_CACHE_DIR'] {
			env << if other == name {
				'${other}=relative'
			} else {
				'${other}=' + os.join_path(root, 'absolute ${other}')
			}
		}
		stopped := os.exec(['env', ...env, tool])
		assert stopped.exit_code == 1, '${name}: ${stopped.output}'
		assert stopped.output.contains('v up: ${name} holds the relative path `relative`'), stopped.output
		assert os.read_file(log)! == '', '${name}: ${stopped.output}'
	}
}

fn test_vup_wipes_caches_when_the_checkout_changes_without_rebuilding() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	// Simulate a documentation-only pull: the checkout moves, but the compiler
	// implementation still matches the existing executable.
	ref := os.join_path(root, '.git', 'refs', 'heads', 'master')
	write_executable(os.join_path(bin_dir, 'git'), '#!/bin/sh\n' +
		'if [ "\$1" = "-C" ]; then\n  echo "1111111111111111111111111111111111111111"\n' +
		'elif [ "\$1" = "pull" ]; then\n' +
		'  echo "fedcba9876543210fedcba9876543210fedcba98" > ' + os.quoted_path(ref) +
		'\nfi\nexit 0\n')!
	updated := run_vup(root, home, tool, bin_dir)!
	assert updated.exit_code == 0, updated.output
	assert updated.output.contains('not recompiling V.'), updated.output
	log := os.join_path(root, 'calls.log')
	assert os.read_file(log)!.contains('v wipe-cache\n')
	// On the next run neither checkout changes. The compiler's older recorded
	// revision must not cause another cache wipe.
	os.write_file(log, '')!
	unchanged := run_vup(root, home, tool, bin_dir)!
	assert unchanged.exit_code == 0, unchanged.output
	assert !os.read_file(log)!.contains('v wipe-cache\n')
}

struct VupRelativeCacheCase {
	args           []string
	project        string
	caller_cache   string
	checkout_cache string
}

fn vup_relative_cache_case(tool string, option string) !VupRelativeCacheCase {
	root, home, bin_dir := vup_report_checkout(os.join_path(vup_test_tools_dir, 'relative_${option}'))!
	write_executable(os.join_path(root, 'v'), '#!/bin/sh\n' +
		'if [ "\$1" = "wipe-cache" ]; then exec ' + os.quoted_path(vexe) + ' wipe-cache; fi\n' +
		'echo "V 0.5.2 abcdef0"\nexit 0\n')!
	project := os.join_path(root, 'project')
	os.mkdir_all(project)!
	caller_cache := os.join_path(project, '.vmodules with spaces', '.cache')
	checkout_cache := os.join_path(root, '.vmodules with spaces', '.cache')
	for cache in [caller_cache, checkout_cache] {
		os.mkdir_all(cache)!
		os.write_file(os.join_path(cache, 'stale'), 'cached object')!
	}
	args := ['-u', 'VCACHE', 'PATH=${bin_dir}', 'HOME=${home}',
		'XDG_CACHE_HOME=' + os.join_path(home, '.cache'), 'VEXE=' + os.join_path(root, 'v'),
		'VMODULES=.vmodules with spaces${os.path_delimiter}.other modules',
		'VTMP=' + os.join_path(root, 'tmp'), 'V3CACHE=' + os.join_path(root, 'v3cache'),
		'VTOOLS_CACHE_DIR=' + os.join_path(root, 'tools'), tool, option]
	return VupRelativeCacheCase{
		args:           args
		project:        project
		caller_cache:   caller_cache
		checkout_cache: checkout_cache
	}
}

fn test_vup_wipes_default_cache_from_relative_vmodules() ! {
	$if windows {
		return
	}
	tool := vup_test_tool('vup')!
	cases := [vup_relative_cache_case(tool, '-prod')!, vup_relative_cache_case(tool, '-skip_current')!]
	// Resolve relative VMODULES from each child project without changing the test process's cwd.
	mut workers := []thread os.Result{}
	for c in cases {
		workers << spawn cmdexec.run_in_merged('env', c.args, c.project)
	}
	for i, result in workers.wait() {
		caller_cache := cases[i].caller_cache
		assert result.exit_code == 0, result.output
		assert !os.exists(os.join_path(caller_cache, 'stale')), result.output
		assert os.read_file(os.join_path(cases[i].checkout_cache, 'stale'))! == 'cached object'
		assert result.output.contains('V cache folder ${caller_cache} was wiped.'), result.output
	}
}

struct VupCacheFailureCase {
	command []string
	cache   string
}

fn vup_cache_failure_case(path string, cleanup string, operation string, option string) !VupCacheFailureCase {
	root, home, bin_dir := vup_report_checkout(path)!
	tool := vup_test_tool('vup')!
	locked := os.join_path(root, 'cache', 'locked')
	write_executable(os.join_path(root, 'v'), '#!/bin/sh\n' +
		'if [ "\$1" = "wipe-cache" ]; then exec ' + os.quoted_path(cleanup) + ' wipe-cache; fi\n' +
		'echo "V 0.5.2 abcdef0"\nexit 0\n')!
	cache := if operation == 'remove' {
		os.mkdir_all(locked)!
		os.write_file(os.join_path(locked, 'object.o'), 'cached object')!
		os.chmod(locked, 0o500)!
		os.dir(locked)
	} else {
		blocker := os.join_path(root, 'not_a_directory')
		os.write_file(blocker, 'a file cannot contain a cache directory')!
		os.join_path(blocker, 'cache')
	}
	command := ['env', 'PATH=${bin_dir}', 'HOME=${home}',
		'XDG_CACHE_HOME=' + os.join_path(home, '.cache'), 'VEXE=' + os.join_path(root, 'v'),
		'VCACHE=${cache}', 'VTMP=' + os.join_path(root, 'tmp'),
		'V3CACHE=' + os.join_path(root, 'v3cache'), 'VTOOLS_CACHE_DIR=' + os.join_path(root, 'tools'),
		tool, option]
	return VupCacheFailureCase{command, cache}
}

fn test_vup_reports_real_cache_filesystem_failures() ! {
	$if windows {
		return
	}
	wipe_tool := vup_test_tool('vwipe-cache')!
	mut paths := []string{}
	defer {
		for path in paths {
			os.chmod(os.join_path(path, 'cache', 'locked'), 0o700) or {}
			os.rmdir_all(path) or {}
		}
	}
	for operation in ['remove', 'create'] {
		if operation == 'remove' && os.getuid() == 0 { continue }
		// Run both wipe implementations and update modes in independent checkouts.
		mut cases := []VupCacheFailureCase{}
		for i, cleanup in [vexe, wipe_tool] {
			for option in ['-prod', '-skip_current'] {
				path := os.join_path(vup_test_tools_dir, 'failure_${operation}_${i}_${option}')
				paths << path
				cases << vup_cache_failure_case(path, cleanup, operation, option)!
			}
		}
		mut workers := []thread os.Result{}
		for c in cases {
			workers << spawn os.exec(c.command)
		}
		for i, result in workers.wait() {
			cache := cases[i].cache
			assert result.exit_code != 0, result.output
			assert result.output.contains('could not ${operation} V cache folder ${cache}:'), result.output
			assert result.output.contains('v up: wiping caches failed'), result.output
			assert !result.output.contains('V cache folder ${cache} was wiped.'), result.output
			if operation == 'remove' {
				locked := os.join_path(cache, 'locked')
				os.chmod(locked, 0o700)!
				assert os.read_file(os.join_path(locked, 'object.o'))! == 'cached object'
			}
		}
	}
}

struct VupDeferredFixture {
	command []string
	log     string
	bin_dir string
}

fn vup_deferred_fixture(path string, tool string) !VupDeferredFixture {
	root, home, bin_dir := vup_report_checkout(path)!
	command := ['env', 'PATH=${bin_dir}', 'HOME=${home}', 'VEXE=' + os.join_path(root, 'v'),
		'VUP_TEST_HOST=windows', 'VUP_DEFER_CACHE_WIPE=1', tool]
	install(root, os.join_path(home, '.agents', 'skills'), 'alpha')!
	rebundle(root, 'alpha')!
	log := os.join_path(root, 'calls.log')
	os.write_file(log, '')!
	return VupDeferredFixture{command, log, bin_dir}
}

fn test_vup_requests_deferred_windows_cleanup_only_after_success() ! {
	$if windows {
		return
	}
	tool := vup_host_fixture()!
	root := os.join_path(vup_test_tools_dir, 'deferred')
	defer { os.rmdir_all(root) or {} }
	// Keep each update's compiler log and installed skills in its own checkout.
	primary := vup_deferred_fixture(os.join_path(root, 'current'), tool)!
	skip := vup_deferred_fixture(os.join_path(root, 'skip'), tool)!
	prod := vup_deferred_fixture(os.join_path(root, 'prod'), tool)!
	mut workers := []thread os.Result{}
	workers << spawn os.exec(primary.command)
	workers << spawn os.exec([...skip.command, '-skip_current'])
	workers << spawn os.exec([...prod.command, '-prod'])
	logs := [primary.log, skip.log, prod.log]
	for i, result in workers.wait() {
		// Only the two forced rebuilds request deferred cleanup.
		expected := if i == 0 { 0 } else { 80 }
		assert result.exit_code == expected, result.output
		calls := os.read_file(logs[i])!
		assert !calls.contains('wipe-cache'), calls
		assert result.output.contains('Current V version:'), result.output
		assert result.output.contains('skills: can be refreshed: alpha'), result.output
	}
	for option in ['-h', '--unknown'] {
		os.write_file(primary.log, '')!
		result := os.exec([...primary.command, option])
		expected := if option == '-h' { 0 } else { 1 }
		assert result.exit_code == expected, result.output
		calls := os.read_file(primary.log)!
		assert !calls.contains('wipe-cache'), calls
		assert calls == '', calls
	}
	// TCC refresh uses gmake on the BSDs and Solaris, and make on other Unix hosts.
	for make_name in ['make', 'gmake'] {
		write_executable(os.join_path(primary.bin_dir, make_name), '#!/bin/sh\nexit 9\n')!
	}
	failed := os.exec(primary.command)
	assert failed.exit_code == 1, failed.output
	assert !failed.output.contains('Current V version:') || failed.output.contains('Updating TCC *failed*.'), failed.output
}

fn test_vup_reports_cache_wipe_failures() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	write_executable(os.join_path(root, 'v'), '#!/bin/sh\n' +
		'if [ "\$1" = "wipe-cache" ]; then echo "cache cleanup failed" >&2; exit 9; fi\n' +
		'echo "V 0.5.2 abcdef0"\nexit 0\n')!
	for options in [['-prod'], ['-skip_current']] {
		result := run_vup(root, home, tool, bin_dir, ...options)!
		assert result.exit_code != 0, result.output
		assert result.output.contains('cache cleanup failed'), result.output
		assert result.output.contains('v up: wiping caches failed'), result.output
	}
}

struct VupRebuildFixture {
	root     string
	sources  string
	log      string
	ref_path string
	command  []string
}

fn vup_rebuild_fixture(path string, repo string, git string, hash string, tool string) !VupRebuildFixture {
	root, home, bin_dir := vup_report_checkout(path)!
	sources := os.join_path(root, 'source comparison')
	os.cp_all(repo, sources, false)!
	for name in ['cc', 'clang', 'gcc', 'tcc'] {
		write_executable(os.join_path(bin_dir, name), '#!/bin/sh\nexit 0\n')!
	}
	log := os.join_path(root, 'calls.log')
	write_executable(os.join_path(root, 'v'), '#!/bin/sh\n' +
		'printf "v %s\\n" "\$*" >> ' + os.quoted_path(log) + '\n' +
		'echo "V 0.5.2 ${hash[..7]}"\nexit 0\n')!
	write_executable(os.join_path(bin_dir, 'git'), '#!/bin/sh\n' +
		'if [ "\$1" = "-C" ]; then\n  echo "1111111111111111111111111111111111111111"\nfi\n' +
		'if [ "\$1" = "diff" ]; then\n  exec ' + os.quoted_path(git) + ' -C ' +
		os.quoted_path(sources) + ' "\$@"\nfi\nexit 0\n')!
	return VupRebuildFixture{
		root:     root
		sources:  sources
		log:      log
		ref_path: os.join_path(root, '.git', 'refs', 'heads', 'master')
		command:  ['env', 'PATH=${bin_dir}', 'HOME=${home}', 'VEXE=' + os.join_path(root, 'v'),
			tool]
	}
}

fn test_vup_rebuilds_for_transitive_dependencies_and_honors_rebuild_options() ! {
	$if windows {
		return
	}
	tool := vup_test_tool('vup')!
	root := os.join_path(vup_test_tools_dir, 'rebuild')
	defer {
		os.rmdir_all(root) or {}
	}
	git := os.find_abs_path_of_executable('git')!
	sources := os.join_path(root, 'source comparison')
	os.mkdir_all(sources)!
	paths := ['cmd/v/v.v', 'vlib/crypto/sha256/sha256.v', 'vlib/runtime/runtime.v', 'vlib/sync/sync.v',
		'vlib/json2/encode.v', 'thirdparty/headers/compiler.h', 'v.mod',
		'vlib/crypto/sha256/sha256_test.v', 'doc/docs.md']
	for path in paths {
		file := os.join_path(sources, path)
		os.mkdir_all(os.dir(file))!
		os.write_file(file, 'original\n')!
	}
	for arguments in [['init', '-q'], ['add', '.'], ['-c', 'user.name=V test', '-c',
		'user.email=test@example.invalid', 'commit', '-qm', 'fixture']] {
		mut command := [git, '-C', sources]
		command << arguments
		result := os.exec(command)
		assert result.exit_code == 0, result.output
	}
	revision := os.exec([git, '-C', sources, 'rev-parse', 'HEAD'])
	assert revision.exit_code == 0, revision.output
	hash := revision.output.trim_space()
	// Reuse one isolated checkout per concurrent update so each diff sees only one change.
	options := ['-prod', '-skip_current', '-skip_v_self']
	different_hash := '0000000000000000000000000000000000000001'
	mut fixtures := []VupRebuildFixture{}
	for option in options {
		fixture := vup_rebuild_fixture(os.join_path(root, option), sources, git, hash, tool)!
		os.write_file(fixture.ref_path, different_hash + '\n')!
		fixtures << fixture
	}
	for batch in arrays.chunk(paths, fixtures.len) {
		for i, path in batch {
			os.write_file(os.join_path(fixtures[i].sources, path), 'changed\n')!
			os.write_file(fixtures[i].log, '')!
		}
		mut workers := []thread os.Result{}
		for fixture in fixtures[..batch.len] {
			workers << spawn os.exec(fixture.command)
		}
		for i, result in workers.wait() {
			path := batch[i]
			assert result.exit_code == 0, '${path}: ${result.output}'
			calls := os.read_file(fixtures[i].log)!
			should_rebuild := !path.ends_with('_test.v') && !path.ends_with('.md')
			assert calls.contains('v self\n') == should_rebuild, '${path}: ${calls}'
			assert calls.contains('v wipe-cache\n') == should_rebuild, '${path}: ${calls}'
			assert result.output.contains('not recompiling V.') == !should_rebuild, result.output
			os.write_file(os.join_path(fixtures[i].sources, path), 'original\n')!
		}
	}
	for checkout_hash in [different_hash, hash] {
		for fixture in fixtures {
			os.write_file(fixture.ref_path, checkout_hash + '\n')!
			os.write_file(fixture.log, '')!
		}
		mut workers := []thread os.Result{}
		for i, fixture in fixtures {
			workers << spawn os.exec([...fixture.command, options[i]])
		}
		for i, result in workers.wait() {
			option := options[i]
			assert result.exit_code == 0, result.output
			assert !result.output.contains('not recompiling V.'), result.output
			assert !result.output.contains('V is already updated.'), result.output
			calls := os.read_file(fixtures[i].log)!
			if option == '-skip_v_self' {
				assert calls.contains('make \n'), calls
			} else {
				assert calls.contains(if option == '-prod' { 'v -prod self\n' } else { 'v self\n' }), calls
			}
		}
	}
	first := fixtures[0]
	os.write_file(first.ref_path, different_hash + '\n')!
	// An unavailable revision must conservatively rebuild, rather than skip.
	os.rm(os.join_path(first.sources, '.git', 'HEAD'))!
	os.write_file(first.log, '')!
	result := os.exec(first.command)
	assert result.exit_code == 0, result.output
	assert os.read_file(first.log)!.contains('v self\n')
	// The filesystem revision is also needed before the same-revision shortcut.
	os.rm(os.join_path(first.root, '.git', 'HEAD'))!
	os.write_file(first.log, '')!
	unknown_checkout := os.exec(first.command)
	assert unknown_checkout.exit_code == 0, unknown_checkout.output
	assert !unknown_checkout.output.contains('V is already updated.'), unknown_checkout.output
	assert os.read_file(first.log)!.contains('v self\n')
}

fn test_vup_preserves_native_windows_arm64_on_bootstrap_rebuild() ! {
	$if windows {
		return
	}
	root, home, bin_dir := vup_report_checkout(vup_report_dir)!
	defer { os.rmdir_all(root) or {} }
	tool := vup_host_fixture()!
	command := ['env', 'PATH=${bin_dir}', 'HOME=${home}', 'VEXE=' + os.join_path(root, 'v'),
		'VUP_TEST_HOST=windows-arm64', tool, '-skip_v_self']
	bootstrap_log := os.join_path(root, 'bootstrap.log')
	bootstrap := os.join_path(root, 'cmd', 'tools', 'builders', 'windows_arm64_release.ps1')
	write_executable(os.join_path(bin_dir, 'pwsh'), '#!/bin/sh\n' +
		'printf "%s\\n" "\$@" > ' + os.quoted_path(bootstrap_log) + '\nexit 0\n')!
	result := os.exec(command)
	assert result.exit_code == 0, result.output
	assert os.read_file(bootstrap_log)!.split_into_lines() == ['-NoProfile', '-ExecutionPolicy',
		'Bypass', '-File', bootstrap]
	calls := os.read_file(os.join_path(root, 'calls.log'))!
	assert !calls.contains('make'), calls
	assert !calls.contains('latest_tcc'), calls
	write_executable(os.join_path(bin_dir, 'pwsh'), '#!/bin/sh\necho "ARM64 bootstrap failed"\nexit 9\n')!
	failed := os.exec(command)
	assert failed.exit_code != 0, failed.output
	assert failed.output.contains('ARM64 bootstrap failed'), failed.output
	assert failed.output.contains('Recompiling V *failed*.'), failed.output
}

fn test_vup_suggests_fmt_hook_for_checkout_with_nested_sources() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'cmd', 'v'))!
	os.write_file(os.join_path(root, 'cmd', 'v', 'v.v'), 'module main\n')!
	tip := 'Tip: run `v git-fmt-hook install`'
	missing := run_vup(root, home, tool, bin_dir)!
	assert missing.exit_code == 0, missing.output
	assert missing.output.contains(tip), missing.output

	hooks := os.join_path(root, '.git', 'hooks')
	os.mkdir_all(hooks)!
	os.write_file(os.join_path(hooks, 'pre-commit'), '# custom hook\n')!
	installed := run_vup(root, home, tool, bin_dir)!
	assert installed.exit_code == 0, installed.output
	assert !installed.output.contains(tip), installed.output
}

fn test_vup_reports_both_groups_and_names_the_scope_to_use() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	dir := os.join_path(home, '.agents', 'skills')
	install(root, dir, 'alpha')!
	install(root, dir, 'beta')!
	// alpha moved on upstream; beta was edited here.
	rebundle(root, 'alpha')!
	os.write_file(os.join_path(os.join_path_single(dir, 'beta'), skills.entry_file), 'edited\n')!

	result := run_vup(root, home, tool, bin_dir)!
	assert result.exit_code == 0, result.output
	assert result.output.contains('can be refreshed: alpha'), result.output
	assert result.output.contains('${held_back_line}beta\n'), result.output
	assert result.output.contains(held_back_hint), result.output
	// The report reads the home directory, so the command it suggests has to say so.
	assert result.output.contains('v skills update --global'), result.output
	// Reporting is not refreshing.
	assert !os.exists(os.join_path(root, 'skills.log')), os.read_file(os.join_path(root, 'skills.log')) or { '' }
}

fn test_vup_with_skills_forwards_the_refresh_and_still_names_what_it_held_back() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	dir := os.join_path(home, '.agents', 'skills')
	install(root, dir, 'alpha')!
	install(root, dir, 'beta')!
	rebundle(root, 'alpha')!
	os.write_file(os.join_path(os.join_path_single(dir, 'beta'), skills.entry_file), 'edited\n')!

	result := run_vup(root, home, tool, bin_dir, '-skills')!
	// The stub exits non-zero because it held a skill back; the compiler update
	// still succeeded, so this has to exit 0 too.
	assert result.exit_code == 0, result.output
	log := os.read_file(os.join_path(root, 'skills.log')) or {
		panic('-skills did not reach `v skills`')
	}
	assert log.contains('skills update --global'), log
	// The child's own words reach the user rather than being captured and dropped.
	assert result.output.contains('alpha: updated 2 file(s)'), result.output
	// So do the ones it writes to standard error, which name what it held back.
	assert result.output.contains('beta was edited'), result.output
}

fn test_vup_with_skills_still_names_held_back_skills_when_there_is_nothing_to_refresh() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	dir := os.join_path(home, '.agents', 'skills')
	install(root, dir, 'gamma')!
	// gamma was edited here and nothing is stale, so there is nothing to hand to
	// `v skills`: the report has to speak for itself or say nothing at all.
	os.write_file(os.join_path(os.join_path_single(dir, 'gamma'), skills.entry_file), 'edited\n')!

	result := run_vup(root, home, tool, bin_dir, '-skills')!
	assert result.exit_code == 0, result.output
	assert result.output.contains('${held_back_line}gamma\n'), result.output
	assert result.output.contains(held_back_hint), result.output
	// Nothing to refresh, so the compiler was never asked to.
	assert !os.exists(os.join_path(root, 'skills.log')), os.read_file(os.join_path(root, 'skills.log')) or { '' }
}

// On Windows `v up` takes a setting that is no whole path as Windows and the wipe take it: from the
// folder that is current on the drive it names (`C:cache`), from the root of the current drive
// (`\cache`), or from the working folder, with `..` as text, also when that folder is a link, which
// is not followed. `v up` builds and runs tools there that a test cannot stand in for, so its
// `caller_path` is built from vup.v's own source into a small program, which this test runs. The
// paths it must give are spelled out from the folders the test makes, not asked of V.
fn test_vup_takes_settings_as_windows_and_the_wipe_take_them() ! {
	$if !windows {
		return
	}
	// A checkout can have Windows line ends.
	source := os.read_file(os.join_path(vroot, 'cmd', 'tools', 'vup.v'))!.replace('\r\n', '\n')
	imports := source.split_into_lines().filter(it.starts_with('import ') && it != 'import os')
	start := source.index('\nfn caller_path(') or { return error('vup.v has no caller_path') }
	length := source[start + 1..].index('\n}\n') or { return error('caller_path has no end') }
	function := source[start..start + 1 + length + 3]
	root := os.join_path(os.abs_path(os.vtmp_dir()), 'vup_caller_path_${os.getpid()}')
	project := os.join_path(root, 'project')
	plain := os.join_path(project, 'plain')
	link := os.join_path(project, 'link')
	deep := os.join_path(root, 'elsewhere', 'deep')
	previous_dir := os.getwd()
	previous_vtmp := os.getenv_opt('VTMP')
	os.mkdir_all(plain)!
	os.mkdir_all(deep)!
	defer {
		os.chdir(previous_dir) or {}
		if value := previous_vtmp {
			os.setenv('VTMP', value, true)
		} else {
			os.unsetenv('VTMP')
		}
		// The junction itself, before what is around it.
		os.rmdir(link) or {}
		os.rmdir_all(root) or {}
	}
	junction := os.exec(['cmd', '/c', 'mklink', '/J', link, deep])
	assert junction.exit_code == 0, junction.output
	file := os.join_path(root, 'caller_path.v')
	os.write_file(file, 'import os\n' +
		imports.filter(function.contains('${it.all_after_last('.')}.')).join('\n') +
		'\n' + function +
		'\nfn main() {\n\tprintln(caller_path(os.args[1], os.args[2], os.getwd()))\n}\n')!
	tool := os.join_path(root, 'caller_path.exe')
	build := os.exec([vexe, '-o', tool, file])
	assert build.exit_code == 0, build.output
	drive := root[..2]
	assert drive[1] == `:`, root
	for wd in [link, plain] {
		os.chdir(wd)!
		for written, expected in {
			'${drive}cache':                  os.join_path_single(wd, 'cache')
			'${drive}..\\cache':              os.join_path_single(project, 'cache')
			'${drive}../cache':               os.join_path_single(project, 'cache')
			'${drive}':                       wd
			'${drive}.':                      wd
			'\\v_rooted_setting':             '${drive}\\v_rooted_setting'
			'/v_rooted_setting':              '${drive}\\v_rooted_setting'
			'cache':                          os.join_path_single(wd, 'cache')
			'cache.':                         os.join_path_single(wd, 'cache')
			'..\\cache':                      os.join_path_single(project, 'cache')
			'../cache':                       os.join_path_single(project, 'cache')
			'${root}\\whole\\cache':          '${root}\\whole\\cache'
			// Windows reads such a path as it stands, and would make another folder's of it.
			'\\\\?\\${root}\\whole\\dotted.': '\\\\?\\${root}\\whole\\dotted.'
		} {
			os.setenv('VTMP', root, true)
			result := os.exec([tool, 'VTMP', written])
			assert result.exit_code == 0, result.output
			assert result.output.trim_space() == expected, '${wd}: ${written}: ${result.output}'
			if written.ends_with('cache') || written.ends_with('cache.') {
				// What `v up` makes of a setting is the folder that a wipe started here takes it for.
				os.setenv('VTMP', written, true)
				wipe := os.exec([vexe, 'wipe-cache', '--vtmp', '--dry-run'])
				assert wipe.exit_code == 0, wipe.output
				assert wipe.output.contains(' folder ${expected}'), '${wd}: ${written}: ${wipe.output}'
			}
		}
	}
}

fn test_refresh_candidates_splits_refreshable_from_held_back() ! {
	fake_vroot, dir, root := skills_fixture(['alpha', 'beta', 'gamma'])!
	defer {
		os.rmdir_all(root) or {}
	}
	install(fake_vroot, dir, 'alpha')!
	install(fake_vroot, dir, 'beta')!
	install(fake_vroot, dir, 'gamma')!
	rebundle(fake_vroot, 'alpha')!
	rebundle(fake_vroot, 'beta')!
	// A skill edited after it was installed cannot be refreshed without
	// discarding the edit, so it belongs with the ones that are held back.
	os.write_file(os.join_path(os.join_path_single(dir, 'beta'), skills.entry_file), 'edited\n')!

	refreshable, held_back := skills.refresh_candidates(fake_vroot, dir)
	assert refreshable == ['alpha'], refreshable.str()
	assert held_back == ['beta'], held_back.str()
	assert skills.origin_state(fake_vroot, dir, 'gamma') == .current
}

fn test_refresh_candidates_is_empty_when_everything_matches() ! {
	fake_vroot, dir, root := skills_fixture(['alpha'])!
	defer {
		os.rmdir_all(root) or {}
	}
	install(fake_vroot, dir, 'alpha')!
	refreshable, held_back := skills.refresh_candidates(fake_vroot, dir)
	assert refreshable.len == 0, refreshable.str()
	assert held_back.len == 0, held_back.str()
}

fn test_refresh_candidates_is_empty_for_an_empty_directory() ! {
	_, dir, root := skills_fixture([])!
	defer {
		os.rmdir_all(root) or {}
	}
	refreshable, held_back := skills.refresh_candidates(os.join_path(root, 'vroot'), dir)
	assert refreshable.len == 0, refreshable.str()
	assert held_back.len == 0, held_back.str()
}

fn test_refresh_candidates_holds_back_an_install_with_no_record() ! {
	fake_vroot, dir, root := skills_fixture(['alpha'])!
	defer {
		os.rmdir_all(root) or {}
	}
	install(fake_vroot, dir, 'alpha')!
	// An installation from before the record existed: nothing proves the files
	// are the ones that were installed, so it is not refreshable.
	os.rm(os.join_path_single(dir, skills.origin_file))!
	refreshable, held_back := skills.refresh_candidates(fake_vroot, dir)
	assert refreshable.len == 0, refreshable.str()
	assert held_back == ['alpha'], held_back.str()
}

struct VupWindowsTarget {
	arch string
	cc   string
}

fn test_vup_generates_windows_c_without_handle_type_errors() ! {
	test_root := os.join_path(os.vtmp_dir(), 'vup_windows_handles_${os.getpid()}')
	os.mkdir_all(test_root)!
	defer {
		os.rmdir_all(test_root) or {}
	}
	source := os.join_path(vroot, 'cmd', 'tools', 'vup.v')
	targets := [
		VupWindowsTarget{'amd64', 'msvc'},
		VupWindowsTarget{'amd64', 'gcc'},
		VupWindowsTarget{'amd64', 'tcc'},
		VupWindowsTarget{'arm64', 'msvc'},
	]
	// Generating C exercises the Windows checker without needing a Windows SDK.
	// Limit concurrent compilers to two and join both before checking their outputs.
	for batch in arrays.chunk(targets, 2) {
		mut workers := []thread os.Result{}
		mut files := []string{}
		for target in batch {
			c_file := os.join_path(test_root, 'vup_${target.arch}_${target.cc}.c')
			files << c_file
			workers << spawn os.exec([vexe, '-g', '-gc', 'none', '-nocache', '-os', 'windows',
				'-arch', target.arch, '-cc', target.cc, '-o', c_file, source])
		}
		for i, result in workers.wait() {
			assert result.exit_code == 0, '${files[i]}: ${result.output}'
			assert os.is_file(files[i])
		}
	}
}

fn write_executable(path string, content string) ! {
	os.write_file(path, content)!
	os.chmod(path, 0o755)!
}

fn test_vup_help_lists_the_flags_without_touching_anything() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	calls_log := os.join_path(root, 'calls.log')
	// `up` is how the launcher passes the command name along with the options.
	for help in [['-h'], ['-help'], ['--help'], ['help'], ['up', '-h']] {
		result := run_vup(root, home, tool, bin_dir, ...help)!
		assert result.exit_code == 0, '${help}: ${result.output}'
		// Every flag the tool reads is named, which is how `-skip_v_self` and
		// `-skip_current` stop being invisible.
		for flag in [
			'-v',
			'-prod',
			'-skills',
			'-skip_v_self',
			'-skip_current',
			'--no-mcp',
			'--kill-mcp',
			'-h, -help, --help',
		] {
			assert result.output.contains(flag), '${help}: ${flag} missing from:\n${result.output}'
		}
		// Asking how to use the command must not run it.
		assert !os.exists(calls_log), '${help}: ' + (os.read_file(calls_log) or { '' })
	}
}

fn test_vup_help_survives_a_vexe_that_cannot_be_started() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	calls_log := os.join_path(root, 'calls.log')
	// `VEXE` may legitimately be set, so a stale one must not turn `-h` into a
	// failure: help has to work even when the compiler a delegated lookup would
	// spawn is not there.
	result := os.exec(['env', 'PATH=${bin_dir}', 'HOME=${home}',
		'VEXE=' + os.join_path(root, 'does-not-exist'), tool, '-h'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('Usage: v up'), result.output
	assert !os.exists(calls_log), os.read_file(calls_log) or { '' }
}

fn test_vup_rejects_conflicting_process_guard_flags() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	calls_log := os.join_path(root, 'calls.log')
	result := run_vup(root, home, tool, bin_dir, 'up', '--no-mcp', '--kill-mcp')!
	assert result.exit_code == 1, result.output
	assert result.output.contains('cannot be used together'), result.output
	assert !os.exists(calls_log), os.read_file(calls_log) or { '' }
}

fn test_vup_rejects_unknown_options_before_updating() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	calls_log := os.join_path(root, 'calls.log')
	for unknown in ['--hlep', '-x', 'down'] {
		result := run_vup(root, home, tool, bin_dir, 'up', '-v', unknown)!
		assert result.exit_code == 1, '${unknown}: ${result.output}'
		assert result.output.contains('v up: unknown option: ${unknown}'), result.output
		assert result.output.contains('Usage: v up'), result.output
		// A mistyped flag must not pull and rebuild the compiler.
		assert !os.exists(calls_log), '${unknown}: ' + (os.read_file(calls_log) or { '' })
	}
	// The command name and the known options still reach the update, which also
	// shows that the stand-ins would have logged one.
	result := run_vup(root, home, tool, bin_dir, 'up', '-v')!
	assert result.exit_code == 0, result.output
	assert result.output.contains('V is already updated.'), result.output
	assert os.read_file(calls_log)!.contains('git pull'), result.output
}

fn test_vup_says_whether_tcc_changed() ! {
	$if windows {
		return
	}
	root, home, tool, bin_dir := vup_report_fixture()!
	defer {
		os.rmdir_all(root) or {}
	}
	// The git stand-in reports the TCC checkout at the revision in `tcc_head`, and
	// the TCC refresh moves it to the one in `tcc_next`, when there is one. Only
	// the stand-ins are on PATH, so they use shell builtins. The BSDs and Solaris
	// refresh TCC with `gmake`, so both names get the refresh.
	os.mkdir_all(os.join_path(root, 'thirdparty', 'tcc', '.git'))!
	tcc_head := os.join_path(root, 'tcc_head')
	tcc_next := os.join_path(root, 'tcc_next')
	os.write_file(tcc_head, '1111111111111111111111111111111111111111\n')!
	write_executable(os.join_path(bin_dir, 'git'), '#!/bin/sh\n' +
		'if [ "\$1" = "-C" ] && [ "\$3" = "rev-parse" ]; then\n' +
		'  read -r rev < ${os.quoted_path(tcc_head)}\n  echo "\$rev"\nfi\nexit 0\n')!
	for make_name in ['make', 'gmake'] {
		write_executable(os.join_path(bin_dir, make_name), '#!/bin/sh\n' +
			'if [ -f ${os.quoted_path(tcc_next)} ]; then\n' +
			'  read -r rev < ${os.quoted_path(tcc_next)}\n  echo "\$rev" > ${os.quoted_path(tcc_head)}\n' +
			'fi\nexit 0\n')!
	}

	unchanged := run_vup(root, home, tool, bin_dir)!
	assert unchanged.exit_code == 0, unchanged.output
	assert unchanged.output.contains('> checking for TCC updates ...'), unchanged.output
	assert unchanged.output.contains('> TCC is already up to date.'), unchanged.output
	assert !unchanged.output.contains('> updated TCC'), unchanged.output
	log := os.join_path(root, 'calls.log')
	assert !os.read_file(log)!.contains('v wipe-cache\n')

	os.write_file(tcc_next, '2222222222222222222222222222222222222222\n')!
	updated := run_vup(root, home, tool, bin_dir)!
	assert updated.exit_code == 0, updated.output
	assert updated.output.contains('> updated TCC to 2222222.'), updated.output
	assert !updated.output.contains('already up to date'), updated.output
	assert os.read_file(log)!.contains('v wipe-cache\n')
	os.write_file(log, '')!
	current := run_vup(root, home, tool, bin_dir)!
	assert current.exit_code == 0, current.output
	assert !os.read_file(log)!.contains('v wipe-cache\n')
	// An unreadable TCC revision cannot establish that the native inputs stayed
	// the same, so keep clearing caches conservatively in that case.
	write_executable(os.join_path(bin_dir, 'git'), '#!/bin/sh\n' +
		'if [ "\$1" = "-C" ]; then exit 1; fi\nexit 0\n')!
	os.write_file(log, '')!
	unknown := run_vup(root, home, tool, bin_dir)!
	assert unknown.exit_code == 0, unknown.output
	assert os.read_file(log)!.contains('v wipe-cache\n')
}

fn test_vup_git_command_uses_retry_result_after_install_git() ! {
	source := os.read_file(os.join_path(os.dir(@FILE), 'vup.v'))!.replace('\r\n', '\n')
	vprintln_start := source.index('\nfn (app App) vprintln(') or {
		return error('vup.v has no App.vprintln')
	}
	vprintln_len := source[vprintln_start + 1..].index('\n}\n') or {
		return error('App.vprintln has no end')
	}
	vprintln_fn := source[vprintln_start..vprintln_start + 1 + vprintln_len + 3]

	git_cmd_start := source.index('\nfn (app App) git_command(') or {
		return error('vup.v has no App.git_command')
	}
	git_cmd_len := source[git_cmd_start + 1..].index('\n}\n') or {
		return error('App.git_command has no end')
	}
	git_cmd_fn := source[git_cmd_start..git_cmd_start + 1 + git_cmd_len + 3]

	test_root := os.join_path(os.abs_path(os.vtmp_dir()), 'vup_git_retry_${os.getpid()}')
	os.rmdir_all(test_root) or {}
	os.mkdir_all(test_root)!
	defer {
		os.rmdir_all(test_root) or {}
	}

	fake_name := $if windows { 'fake_git.exe' } $else { 'fake_git' }
	fake_git := os.join_path(test_root, fake_name)
	calls_log := os.join_path(test_root, 'calls.log')
	install_log := os.join_path(test_root, 'install.log')
	installed_marker := os.join_path(test_root, 'installed')

	$if windows {
		stub_src := os.join_path(test_root, 'fake_git.v')
		os.write_file(stub_src, [
			'import os',
			'fn main() {',
			'\tdir := os.dir(os.executable())',
			"\tcalls_path := os.join_path(dir, 'calls.log')",
			"\tprev := os.read_file(calls_path) or { '' }",
			"\tos.write_file(calls_path, prev + 'call\\n') or { exit(2) }",
			"\tif os.exists(os.join_path(dir, 'installed')) {",
			"\t\tprintln('retry ok')",
			'\t\texit(0)',
			'\t}',
			'\texit(-1)',
			'}',
		].join('\n'))!
		stub_build := os.exec([vexe, '-o', fake_git, stub_src])
		assert stub_build.exit_code == 0, stub_build.output
	}

	install_git_fn := $if windows {
		'fn (app App) install_git() {\n' +
			"\tdir := os.getenv('VUP_TEST_DIR')\n" +
			"\tinstall_path := os.join_path(dir, 'install.log')\n" +
			"\tprev := os.read_file(install_path) or { '' }\n" +
			"\tos.write_file(install_path, prev + 'install\\n') or { panic(err) }\n" +
			"\tos.write_file(os.join_path(dir, 'installed'), '1') or { panic(err) }\n" +
			'}\n'
	} $else {
		'fn (app App) install_git() {\n' +
			"\tdir := os.getenv('VUP_TEST_DIR')\n" +
			"\tinstall_path := os.join_path(dir, 'install.log')\n" +
			"\tprev := os.read_file(install_path) or { '' }\n" +
			"\tos.write_file(install_path, prev + 'install\\n') or { panic(err) }\n" +
			"\tfake_path := os.join_path(dir, 'fake_git')\n" +
			"\tcalls_path := os.join_path(dir, 'calls.log')\n" +
			'\tscript := \'#!/bin/sh\\nprintf "call\\\\n" >> "\' + calls_path + \'"\\necho "retry ok"\\n\'\n' +
			'\tos.write_file(fake_path, script) or { panic(err) }\n' +
			'\tos.chmod(fake_path, 0o755) or { panic(err) }\n' +
			'}\n'
	}

	harness_src := os.join_path(test_root, 'harness.v')
	os.write_file(harness_src, 'import os\n' +
		'struct App {\n\tis_verbose bool\n}\n' +
		vprintln_fn +
		git_cmd_fn +
		install_git_fn +
		'fn main() {\n' +
		"\tapp := App{is_verbose: os.args[1] == '-v'}\n" +
		'\tcmd := "\'" + os.args[2] + "\'"\n' +
		'\tapp.git_command(cmd)\n' +
		'}\n')!
	harness_name := $if windows { 'harness.exe' } $else { 'harness' }
	harness := os.join_path(test_root, harness_name)
	build := os.exec([vexe, '-o', harness, harness_src])
	assert build.exit_code == 0, build.output

	prev_test_dir := os.getenv_opt('VUP_TEST_DIR')
	os.setenv('VUP_TEST_DIR', test_root, true)
	defer {
		if val := prev_test_dir {
			os.setenv('VUP_TEST_DIR', val, true)
		} else {
			os.unsetenv('VUP_TEST_DIR')
		}
	}

	// Run both non-verbose and verbose modes to verify exit status and retry output handling.
	for flag in ['-q', '-v'] {
		os.rm(calls_log) or {}
		os.rm(install_log) or {}
		$if windows {
			os.rm(installed_marker) or {}
		} $else {
			os.rm(fake_git) or {}
		}
		res := os.exec([harness, flag, fake_git])
		assert res.exit_code == 0, '${flag}: ${res.output}'
		assert !res.output.contains('Failed git command:'), '${flag}: ${res.output}'
		installs := os.read_file(install_log)!.split_into_lines()
		assert installs == ['install'], '${flag}: ${installs}'
		calls := os.read_file(calls_log)!.split_into_lines()
		$if windows {
			assert calls == ['call', 'call'], '${flag}: ${calls}'
		} $else {
			assert calls == ['call'], '${flag}: ${calls}'
		}
		if flag == '-v' {
			assert res.output.contains('retry ok'), '${flag}: ${res.output}'
		} else {
			assert !res.output.contains('retry ok'), '${flag}: ${res.output}'
		}
	}
}
