// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module main

import crypto.sha256
import os
import v.cmdexec
import v.driver
import v.help
import v.pref
import v.util

const v_version = '0.5.3'
const external_commands = [
	'agent_ir',
	'api',
	'ast',
	'attest',
	'audit',
	'bin2v',
	'browser',
	'bug',
	'bug-report',
	'bug-report-send',
	'build-examples',
	'build-tools',
	'build-vbinaries',
	'bump',
	'check-md',
	'clean',
	'complete',
	'compress',
	'cover',
	'diff',
	'doc',
	'doctor',
	'download',
	'env',
	'fmt',
	'generate',
	'git-fmt-hook',
	'gret',
	'init',
	'install',
	'link',
	'list',
	'ls',
	'mcp',
	'memory',
	'missdoc',
	'mod',
	'new',
	'orm',
	'outdated',
	'pbgen',
	'profile',
	'quest',
	'reduce',
	'remove',
	'repl',
	'repeat',
	'retry',
	'search',
	'self',
	'setup-freetype',
	'shader',
	'share',
	'skills',
	'should-compile-all',
	'show',
	'sqlite',
	'symlink',
	'scan',
	'test',
	'test-all',
	'test-cleancode',
	'test-fmt',
	'test-parser',
	'test-self',
	'time',
	'timeout',
	'tool',
	'tracev',
	'translate',
	'unlink',
	'unsafe-report',
	'up',
	'update',
	'upgrade',
	'vendor',
	'verify',
	'vet',
	'vlib-docs',
	'wasm',
	'watch',
	'where',
	'why',
	'wipe-cache',
]

fn main() {
	$if windows {
		disable_windows_loader_dialogs()
	}
	$if prealloc {
		// The compiler's arenas live until the process ends; the OS reclaims them
		// with less work than unmapping each block in the exit handler.
		unsafe { prealloc_keep_memory_at_exit() }
	}
	vexe := os.real_path(os.executable())
	// Optional helpers reset VEXE for their own tool dispatch, but module cache
	// isolation must keep identifying the primary compiler that launched them.
	primary := os.getenv('V3_PRIMARY_VEXE')
	os.setenv('V3_PRIMARY_VEXE', if ownership_checker_is_compiled() && primary != '' {
		primary
	} else {
		vexe
	}, true)
	os.setenv('VEXE', vexe, true)
	os.setenv('VCHILD', 'true', true)
	mut args := remove_obsolete_skip_unused_flag(merged_v_args())
	command_index, command := find_command(args)
	driver.maybe_delegate_to_vvmrc(vvmrc_command_target(args, command_index), compiler_option_requested(args,
		'-v'))
	if args.len == 0 {
		run_external_tool(args, -1, 'repl')
		return
	}
	if reuse_shared_test_compiler(args) {
		return
	}
	compiler_args := compiler_args_before_program(args)
	// Tool arguments belong to the tool, including a completion query for a removed flag.
	option_args := if command in external_commands || command == 'help' {
		args[..command_index]
	} else {
		compiler_args
	}
	// Reject the removed flags before tool dispatch can consume compiler options.
	if compiler_option_requested(option_args, '-usecache') {
		eprintln('unknown option `-usecache`; caching is enabled by default, use `-nocache` to disable it')
		exit(1)
	}
	for flag in ['-obf', '-obfuscate'] {
		if compiler_option_requested(option_args, flag) {
			eprintln('unknown option `${flag}`; obfuscation was removed, use `strip` on the resulting binary instead')
			exit(1)
		}
	}
	// Refuse the TinyCC and -prod combination before dispatch.
	if command !in external_commands
		&& command !in ['version', '-version', '--version', 'help', '-h', '--help', 'new', 'init',
			'install', 'link', 'list', 'outdated', 'audit', 'attest', 'remove', 'registry', 'search',
			'show', 'unlink', 'update', 'upgrade', 'vlib-docs', 'get', 'interpret']
		&& pref.tcc_with_prod_requested(compiler_args) {
		eprintln('tcc is not allowed with -prod')
		exit(1)
	}
	if command in ['version', '-version', '--version'] {
		println('V ${v_version} ${@VCURRENTHASH}')
		return
	}
	if command in ['help', '-h', '--help'] {
		print_help(args, command_index)
		return
	}
	if command == 'get' {
		eprintln('V Error: Use `v install` to install modules from vpm.vlang.io')
		exit(1)
	}
	if command == 'interpret' {
		eprintln('The eval backend has been removed.')
		exit(1)
	}
	if command == 'wipe-cache' {
		run_wipe_cache(args, command_index)
		return
	}
	if command in external_commands
		|| command in ['new', 'init', 'generate', 'install', 'link', 'list', 'outdated', 'audit',
			'attest', 'remove', 'registry', 'search', 'show', 'unlink', 'update', 'upgrade', 'vlib-docs'] {
		if command == 'test' {
			runs := project_test_runs(args, command_index)
			if runs.len > 1 {
				exit(run_project_tests(runs))
			}
			run_external_tool(runs[0], command_index + runs[0].len - args.len, command)
			return
		}
		run_external_tool(args, command_index, command)
		return
	}
	if input := wasm_input(args) {
		prefix_end := if input > 0 && args[input - 1] == 'run' { input - 1 } else { input }
		mut runner_args := args[..prefix_end].clone()
		runner_args << 'wasm'
		runner_args << args[input..]
		run_external_tool(runner_args, prefix_end, 'wasm')
		return
	}
	if inprocess_backend_compiler_is_required(compiler_args) {
		launch_inprocess_backend(args)
	}
	args = with_project_backend(args)
	if full_compiler_is_required(compiler_args_before_program(args)) {
		launch_full_compiler(args)
	}
	if ownership_compiler_is_required(compiler_args_before_program(args))
		&& !ownership_checker_is_compiled() {
		launch_ownership_compiler(args)
	}
	$if macos || linux {
		if standalone_pgo_requested(args, os.dir(vexe)) && build_profiled_standalone(vexe, args) {
			return
		}
	}
	driver.run(args)
}

// Only train the standalone compiler from the launcher's own tree. An ordinary
// compilation must never execute a program merely because it is named v.v.
fn standalone_pgo_requested(args []string, vroot string) bool {
	if args.len < 4 || !args.last().ends_with('v.v') || '-prod' !in args {
		return false
	}
	mut output := ''
	mut i := 0
	for i < args.len - 1 {
		match args[i] {
			'-prod', '-prealloc', '-nocache', '-silent' {}
			'-gc', '-cc', '-o' {
				if i + 1 >= args.len - 1 {
					return false
				}
				value := args[i + 1]
				if value == '' || value.starts_with('-') {
					return false
				}
				if args[i] == '-gc' && value != 'none' {
					return false
				}
				if args[i] == '-o' {
					if output != '' || os.file_ext(value) != '' {
						return false
					}
					output = value
				}
				i++
			}
			// This also excludes the helper's own -cflags builds and cross targets.
			else { return false }
		}
		i++
	}
	return output != '' && os.real_path(args.last()) == os.join_path(vroot, 'vlib', 'v', 'v.v')
}

// Keep the caller's working directory and let the regular driver handle the
// original request if the toolchain lacks PGO support or training fails.
fn build_profiled_standalone(vexe string, args []string) bool {
	mut helper := os.new_process(vexe)
	defer { helper.close() }
	helper.set_args(['self', '-v3-internal-standalone-pgo', ...args[..args.len - 1]])
	mut environment := os.environ()
	environment['VFLAGS'] = ''
	helper.set_environment(environment)
	code := driver.wait_for_run(mut helper) or { return false }
	if code >= 128 {
		exit(code)
	}
	return code == 0
}

// compiler_option_requested reports whether `option` is one of the compiler options, and not
// an argument of the program that `v run` starts. Like the driver, it reads compiler options
// after the input too, except when the input is run: then they belong to the program. The
// driver runs the input of `run` and `crun`, a `.vsh` script, and the input that follows
// `-raw-vsh-tmp-prefix`; `-` is the input that reads the program from stdin.
fn compiler_option_requested(args []string, option string) bool {
	return compiler_option_index(args, option) >= 0
}

fn compiler_option_index(args []string, option string) int {
	mut option_value_follows := false
	mut runs_input := false
	mut input_seen := false
	for i, arg in args {
		if option_value_follows {
			option_value_follows = false
			continue
		}
		if is_inline_source_option(arg) {
			return -1
		}
		if arg == option {
			return i
		}
		if arg in ['-prof', '-profile'] {
			option_value_follows = profile_option_consumes_value(args, i)
			continue
		}
		if arg == '-raw-vsh-tmp-prefix' && !input_seen {
			runs_input = true
		}
		if arg == '-cf' || pref.option_may_consume_value(arg) {
			option_value_follows = true
			continue
		}
		if arg.starts_with('-') && arg != '-' {
			continue
		}
		if !input_seen && !runs_input && arg in ['run', 'crun'] {
			runs_input = true
			continue
		}
		if !input_seen && !runs_input && arg in ['build', 'test'] {
			continue
		}
		if runs_input || arg.ends_with('.vsh') || arg.ends_with('.wasm') {
			return -1
		}
		input_seen = true
	}
	return -1
}

// remove_obsolete_skip_unused_flag keeps the old spelling as a notice-only no-op.
// Option values, tool arguments and arguments of the executed program are preserved.
fn remove_obsolete_skip_unused_flag(args []string) []string {
	mut result := args.clone()
	mut noticed := false
	for {
		command_index, command := find_command(result)
		options := if command in external_commands || command == 'help' {
			result[..command_index]
		} else {
			result
		}
		index := compiler_option_index(options, '-skip-unused')
		if index < 0 {
			return result
		}
		if !noticed {
			eprintln('notice: `-skip-unused` is no longer needed; unused code is skipped by default. Use `-no-skip-unused` to retain it.')
			noticed = true
		}
		result.delete(index)
	}
}

fn ownership_checker_is_compiled() bool {
	$if ownership ? {
		return true
	}
	return false
}

fn ownership_compiler_is_required(args []string) bool {
	mut define_follows := false
	for arg in args {
		if define_follows {
			if arg.all_before('=').trim_space() == 'ownership' {
				return true
			}
			define_follows = false
			continue
		}
		if arg in ['-ownership', '--ownership', '-autofree', '-downership'] {
			return true
		}
		define_follows = arg in ['-d', '-define']
	}
	return false
}

fn compiler_bootstrap_requested(args []string, vroot string) bool {
	entries := ['cmd/v', 'vlib/v'].map(os.real_path(os.join_path(vroot, it)))
	mut option_value_follows := false
	for arg in args {
		if option_value_follows {
			option_value_follows = false
			continue
		}
		if arg == '-cf' || pref.option_may_consume_value(arg) {
			option_value_follows = true
			continue
		}
		if arg.starts_with('-') || arg in ['run', 'crun'] {
			continue
		}
		if !os.exists(arg) {
			return false
		}
		input := os.real_path(arg)
		if os.is_dir(input) {
			return input in entries
		}
		return os.file_name(input) == 'v.v' && os.dir(input) in entries
	}
	return false
}

fn ownership_compiler_bootstrap_input(args []string, vroot string) bool {
	return compiler_bootstrap_requested(args, vroot)
}

// ownership_bootstrap_can_use_current_compiler distinguishes compiling in support from
// actually checking the compiler source with an ownership mode.
fn ownership_bootstrap_can_use_current_compiler(args []string, vroot string) bool {
	if args.any(it in ['-ownership', '--ownership', '-autofree']) {
		return false
	}
	return ownership_compiler_bootstrap_input(args, vroot)
}

// ownership_compiler_build_args turn `cmd/v` into the V3 executable that contains the optional
// ownership checker.
const ownership_compiler_build_args = ['-d', 'ownership', '-gc', 'none', '-prealloc']

// launch_ownership_compiler builds and starts a V3 executable that contains the optional
// ownership checker. The regular compiler stays small and preserves normal value semantics;
// only explicit ownership/autofree compilations pay for the additional checker.
@[noreturn]
fn launch_ownership_compiler(args []string) {
	vexe := os.real_path(os.executable())
	vroot := find_vroot(vexe) or {
		find_vroot(@VEXEROOT) or {
			eprintln('the V source tree could not be found')
			exit(1)
		}
	}
	// A regular V3 compiler is deliberately allowed to create the ownership-enabled
	// executable. Do not recursively dispatch that bootstrap compilation to itself.
	if ownership_bootstrap_can_use_current_compiler(args, vroot) {
		driver.run(args)
		exit(0)
	}
	launch_optional_compiler(vexe, vroot, 'v3_ownership', 'V3 ownership', ownership_compiler_build_args,
		args)
}

// optional_compiler_build_args carries the launcher's own build mode into a delegated compiler.
// A CI job (`github_job` is set) starts with an empty tool cache, and a test there may run
// for only 300 s. A single-unit -prod build of the compiler takes longer than that, and a
// killed build is not cached, so every later test would start it again. CI jobs therefore
// build the helper without -prod, also for `-b fastc`, whose base arguments ask for it. The
// exception is the MemorySanitizer job, which keeps its recipe.
fn optional_compiler_build_args(base_args []string, github_job string) []string {
	if github_job != '' && github_job != 'sanitize-memory-clang' {
		return base_args.filter(it != '-prod')
	}
	$if prod {
		mut args := base_args.clone()
		args << '-prod'
		if github_job == 'sanitize-memory-clang' {
			// Match the main MemorySanitizer compiler's C optimization recipe.
			args << ['-cc', 'clang', '-parallel-cc', '-no-prod-options', '-cflags', '-O2']
		}
		return args
	} $else {
		return base_args
	}
}

// launch_optional_compiler shares source validation, locking, and cache publication with tools.
@[noreturn]
fn launch_optional_compiler(vexe string, vroot string, name string, description string, base_build_args []string, args []string) {
	compiler_source := os.join_path(vroot, 'cmd', 'v')
	build_args := optional_compiler_build_args(base_build_args, os.getenv('GITHUB_JOB'))
	if tool_cache_is_disabled() {
		run_uncached_optional_compiler(vexe, compiler_source, name, description, build_args, args)
	}
	entry := tool_cache_entry(vexe, vroot, name, compiler_source, build_args,
		optional_compiler: true
	) or {
		eprintln('cannot find a writable cache for the ${description} compiler')
		eprintln(err.msg())
		exit(1)
	}
	reason := tool_cache_stale_reason(entry)
	if reason != '' {
		if tool_cache_is_verbose() {
			eprintln('> recompiling `${name}`, because ${reason}')
		}
		build_tool_binary(vexe, entry) or {
			eprintln('cannot build the ${description} compiler:\n${err.msg().trim_space()}')
			exit(1)
		}
	}
	exec_cached_tool(entry.binary, args)
}

// run_uncached_optional_compiler honours `VTOOLS_NO_CACHE` for optional compilers, the way
// `launch_external_tool` does for the other tools: nothing is read from or written to the tool
// cache. The compiler is built into a new private folder in `VTMP`, where every compilation
// already keeps its generated C, run once with `args`, and removed again.
@[noreturn]
fn run_uncached_optional_compiler(vexe string, compiler_source string, name string, description string, compiler_build_args []string, args []string) {
	stage_dir := create_tool_cache_stage_dir(os.vtmp_dir()) or {
		eprintln('cannot build the ${description} compiler: ${err.msg()}')
		exit(1)
	}
	binary := os.join_path(stage_dir, '${name}${tool_exe_suffix()}')
	if tool_cache_is_verbose() {
		eprintln('> ${tool_cache_disable_env} is set, building `${name}` in `${stage_dir}`')
	}
	mut build_args := compiler_build_args.clone()
	build_args << ['-d', 'v_cached_tool', '-o', binary, compiler_source]
	mut build := os.new_process(vexe)
	build.set_args(build_args)
	build.set_environment(tool_build_environment(name, optional_compiler: true))
	build.wait()
	build_code := build.code
	build.close()
	if build_code != 0 || !os.is_file(binary) {
		remove_tool_stage_dir(stage_dir)
		eprintln('cannot build the ${description} compiler')
		exit(1)
	}
	mut compiler := os.new_process(binary)
	compiler.set_args(args)
	compiler.wait()
	code := compiler.code
	compiler.close()
	remove_tool_stage_dir(stage_dir)
	exit(code)
}

fn find_command(args []string) (int, string) {
	mut option_value_follows := false
	for i, arg in args {
		if option_value_follows {
			option_value_follows = false
			continue
		}
		if is_inline_source_option(arg) {
			break
		}
		if arg in ['-prof', '-profile'] {
			option_value_follows = profile_option_consumes_value(args, i)
			continue
		}
		if arg == '-cf' || pref.option_may_consume_value(arg) {
			option_value_follows = true
			continue
		}
		if arg in external_commands
			|| arg in ['version', '-version', '--version', 'help', '-h', '--help', 'get', 'interpret',
				'new', 'init', 'generate', 'install', 'link', 'list', 'outdated', 'audit', 'attest',
				'remove', 'registry', 'search', 'show', 'unlink', 'update', 'upgrade', 'vlib-docs'] {
			return i, arg
		}
		if !arg.starts_with('-') {
			break
		}
	}
	return -1, ''
}

// vvmrc_unpinned_commands maintain or report on the running compiler and its module
// store. They always run with the running compiler, even when a project pin is missing.
const vvmrc_unpinned_commands = ['version', '-version', '--version', 'doctor', 'up', 'self', 'symlink',
	'wipe-cache', 'install', 'link', 'list', 'outdated', 'audit', 'attest', 'remove', 'registry',
	'search', 'show', 'unlink', 'update', 'upgrade']

// vvmrc_command_target finds a command's existing target, or the working directory.
// Option values and program arguments must never become paths for project lookup.
// An empty result means the command ignores project pins.
fn vvmrc_command_target(args []string, command_index int) string {
	command := if command_index >= 0 { args[command_index] } else { '' }
	if command in vvmrc_unpinned_commands {
		return ''
	}
	workdir := os.getwd()
	if command in ['help', '-h', '--help', 'complete', 'env', 'mod'] {
		return workdir
	}
	mut command_prefix_follows := command_index < 0 || command == 'watch'
	mut option_value_follows := false
	for i, arg in args {
		if option_value_follows {
			option_value_follows = false
			continue
		}
		if i == command_index {
			continue
		}
		// Inline and stdin sources are written to the working directory and compiled by a
		// nested command, which applies the pin with the generated source as its target.
		if is_inline_source_option(arg) || arg == '-' {
			return ''
		}
		if arg in ['-prof', '-profile'] {
			option_value_follows = profile_option_consumes_value(args, i)
			continue
		}
		if vvmrc_option_consumes_value(command, arg, i > command_index && command_index >= 0) {
			option_value_follows = true
			continue
		}
		if arg.starts_with('-') {
			continue
		}
		if command_prefix_follows {
			if arg in ['run', 'crun'] {
				command_prefix_follows = false
				continue
			}
			if arg == 'build' {
				continue
			}
		}
		if os.exists(arg) {
			return arg
		}
		// Stop at the first positional argument: later arguments may belong to a program.
		return workdir
	}
	return workdir
}

fn vvmrc_option_consumes_value(command string, arg string, tool_option bool) bool {
	if tool_option {
		match command {
			'doc' { return arg in ['-f', '-o', '-os', '-theme-dir'] }
			'fmt' { return arg in ['-b', '-backend', '-path', '-worker'] }
			'vet' { return false }
			'watch' {
				if arg in ['-a', '-add', '--add', '-i', '-ignore', '--ignore', '-o', '-only-watch',
					'--only-watch', '-before', '--before', '-after', '--after'] {
					return true
				}
			}
			else {}
		}
	}
	return arg == '-cf' || pref.option_may_consume_value(arg)
}

fn run_external_tool(args []string, command_index int, command string) {
	vroot := find_vroot(os.executable()) or {
		find_vroot(@VEXEROOT) or {
			eprintln('the V source tree could not be found')
			exit(1)
		}
	}
	tool_name := match command {
		'translate' {
			'translate'
		}
		'new', 'init' {
			'vcreate'
		}
		'install', 'link', 'list', 'memory', 'outdated', 'audit', 'attest', 'remove', 'registry',
		'search', 'show', 'unlink', 'update', 'upgrade', 'why', 'vendor' {
			'vpm'
		}
		'vlib-docs' {
			'vdoc'
		}
		else {
			'v' + command
		}
	}

	base := os.join_path(vroot, 'cmd', 'tools', tool_name)
	tool_source := find_external_tool_source(base) or {
		eprintln('cannot find the `${command}` tool source in `${vroot}`')
		exit(1)
	}
	mut prefix_args := []string{}
	if command_index > 0 {
		prefix_args << args[..command_index]
	}
	mut tool_args := []string{}
	if command_index >= 0 {
		tool_args = external_tool_runtime_args(command, prefix_args, args[command_index..])
	}
	if command in test_session_commands {
		export_vtest_build_environment(vroot, prefix_args)
	}
	launch_external_tool(vroot, tool_name, tool_source, prefix_args, tool_args)
}

// test_session_commands start a `cmd/tools/` program that evaluates the
// `// vtest build:` constraints of the files it compiles, through
// `cmd/tools/testing`, against the `VBUILD_FACTS`/`VBUILD_DEFINES` environment.
const test_session_commands = ['test', 'test-self', 'test-cleancode', 'test-fmt', 'build-examples',
	'build-tools', 'build-vbinaries']

// export_vtest_build_environment records the facts and defines of the
// compilation that the prefix compiler options describe, as the compiler itself
// resolves them, so that the test runner skips and builds the same files that
// `v file_test.v` would.
fn export_vtest_build_environment(vroot string, prefix_args []string) {
	environment := driver.vtest_build_environment(vroot, prefix_args)
	pref.set_build_flags_and_defines(environment.facts, environment.defines)
}

fn external_tool_runtime_args(command string, prefix_args []string, command_args []string) []string {
	// These tools consume the same argv as their standalone executable. The launcher owns
	// the subcommand name, so remove it here without guessing from user arguments.
	if command in ['cover', 'diff', 'download', 'gret', 'profile', 'repeat', 'retry', 'time', 'timeout',
		'verify', 'wasm'] {
		return command_args[1..].clone()
	}
	mut tool_args := []string{}
	// `v build-tools` consumes compiler options itself and applies them to every
	// tool in its inventory. `v self` likewise treats prefix compiler options as
	// options for the replacement compiler, not just for the launcher helper.
	// `v test` needs them for each test compilation and its failure reproduction command.
	// Keep those options visible after the launcher has built the cached executable.
	if command in ['build-examples', 'build-tools', 'self', 'test', 'test-all', 'test-self'] {
		tool_args << prefix_args
	}
	if command == 'watch' {
		// `v watch` reconstructs the compiler command from its own argv (see
		// `all_args_before_watch_cmd` in cmd/tools/vwatch.v), so prefix compiler options like
		// `-d veb_livereload` have to reach the tool again instead of only affecting
		// the compilation of the watcher binary.
		tool_args << prefix_args
	}
	if command == 'fmt' {
		backend_args, _ := split_tool_backend_args(prefix_args)
		tool_args << backend_args
	}
	tool_args << command_args
	return tool_args
}

fn find_external_tool_source(base string) ?string {
	if os.is_file(base + '.v') {
		return base + '.v'
	}
	if os.is_dir(base) {
		return base
	}
	return none
}

// bundled_tool_binary accepts only a release formatter whose recorded source
// files and module directory listings still match after extraction.
fn bundled_tool_binary(vroot string, tool_name string, tool_source string, compiler string, build_args []string) ?string {
	if tool_name != 'vfmt' || build_args.len != 0 || tool_cache_is_disabled()
		|| ambient_build_variables.any(os.getenv(it) != '') {
		return none
	}
	binary := os.join_path(vroot, 'cmd', 'tools', tool_name + tool_exe_suffix())
	if !os.is_file(binary) || !os.is_executable(binary) {
		return none
	}
	binary_time := os.file_last_mod_unix(binary)
	if binary_time < last_modified(compiler) || binary_time < last_modified(tool_source) {
		return none
	}
	lines := os.read_lines(os.join_path(vroot, 'cmd', 'tools', 'vfmt.sources')) or { return none }
	if lines.len < 3 {
		return none
	}
	// Reject legacy V-only lists and incomplete copies of the release manifest.
	rows := lines[..lines.len - 1]
	if lines.last() != 'end ${sha256.hexhash(rows.join('\n'))}' {
		return none
	}
	mut found_source := false
	mut found_gc := false
	for line in rows {
		parts := line.split_nth(' ', 3)
		if parts.len != 3 || parts[2] == '' || os.is_abs_path(parts[2]) || '..' in parts[2].split('/') {
			return none
		}
		path := os.join_path(vroot, parts[2])
		match parts[0] {
			'f' {
				if tool_application_manifest_identity(path) != 'sha256:${parts[1]}' {
					return none
				}
				if parts[2] == 'cmd/tools/vfmt.v' {
					found_source = true
				} else if parts[2] == 'thirdparty/libgc/gc.c' {
					found_gc = true
				}
			}
			'n' {
				// A new native input can change the compiler's include search.
				mut names := os.ls(path) or { return none }
				names.sort()
				if sha256.hexhash(names.join('\n')) != parts[1] {
					return none
				}
			}
			'd' {
				if dir_stamp(path) != parts[1] {
					return none
				}
			}
			else { return none }
		}
	}
	if !found_source || !found_gc {
		return none
	}
	return binary
}

// launch_external_tool starts a `cmd/tools/` program, reusing the binary that was compiled
// for a previous invocation whenever all of its sources are unchanged. Compiling a tool takes
// seconds, while running one usually takes milliseconds, so tools that are invoked once per
// file (`v fmt -verify`, `v vet`) are unusable without this. A tool bundled with a release
// is used directly, since it was built for the very compiler that is launching it.
fn launch_external_tool(vroot string, tool_name string, tool_source string, prefix_args []string, tool_args []string) {
	build_args := external_tool_build_args(tool_name, prefix_args)
	if bundled := bundled_tool_binary(vroot, tool_name, tool_source, os.real_path(os.executable()), build_args) {
		if tool_cache_is_verbose() {
			eprintln('> using the bundled `${tool_name}` at `${bundled}`')
		}
		exec_cached_tool(bundled, tool_args)
	}
	compile_args := external_tool_compile_args(tool_name, prefix_args)
	fallback_args := test_session_fallback_build_args(tool_name, prefix_args)
	if !tool_cache_is_disabled() {
		vexe := os.real_path(os.executable())
		// A working plain build is reused before the production build is tried.
		// A C-stage failure is deliberately not recorded as a source failure, so
		// without this check a toolchain that consistently fails `-prod` would
		// repeat that whole failing build on every invocation before reaching
		// the plain binary it already has.
		if plain := fresh_cached_tool_binary(vexe, vroot, tool_name, tool_source, build_args) {
			if tool_cache_is_verbose() {
				eprintln('> reusing the cached `${tool_name}` at `${plain}`')
			}
			exec_cached_tool(plain, tool_args)
		}
		prod_args := prod_tool_build_args(tool_name, build_args) or { []string{} }
		if args := fallback_args {
			// This binary exists only because the builds without the caller's flags
			// failed, so look for it before repeating them, but after their binaries.
			mut runner := ?string(none)
			if prod_args.len > 0 {
				runner = fresh_cached_tool_binary(vexe, vroot, tool_name, tool_source, prod_args)
			}
			if runner == none {
				runner = fresh_cached_tool_binary(vexe, vroot, tool_name, tool_source, args,
					caller_flags: true
				)
			}
			if binary := runner {
				if tool_cache_is_verbose() {
					eprintln('> reusing the cached `${tool_name}` at `${binary}`')
				}
				exec_cached_tool(binary, tool_args)
			}
		}
		// A production binary runs every invocation faster for the cost of one
		// slower build, so the cached build tries `-prod` first. Each variant
		// has its own cache key, and a failed production build falls back to
		// the plain one instead of failing the invocation.
		if prod_args.len > 0 {
			if run_cached_tool_entry(vexe, vroot, tool_name, tool_source, compile_args, prod_args, tool_args, 'production build') {
				return
			}
		}
		attempt := if fallback_args == none { '' } else { 'build without the target flags' }
		if run_cached_tool_entry(vexe, vroot, tool_name, tool_source, compile_args, build_args, tool_args, attempt) {
			return
		}
		if args := fallback_args {
			if run_cached_tool_entry(vexe, vroot, tool_name, tool_source, compile_args, args,
				tool_args, '',
				caller_flags: true
			) {
				return
			}
		}
	}
	install_external_tool_modules(tool_name, tool_source, compile_args)
	exit(run_uncached_external_tool(os.executable(), tool_name, tool_source, build_args, tool_args, fallback_args))
}

// test_session_fallback_build_args returns the build arguments of a test session runner with the
// caller's own `-gc`, `-cflags`, ... left in, or none when the runner is not built without any of
// the caller's flags. Some toolchains link nothing without them: `-gc none` where no libgc is
// installed, or a sysroot in `-cflags` or `LDFLAGS`. The runner is built with these arguments
// only after the build without them failed.
fn test_session_fallback_build_args(tool_name string, prefix_args []string) ?[]string {
	if tool_name !in test_session_tools {
		return none
	}
	args := external_tool_host_args(tool_name, prefix_args)
	if args == external_tool_args_without_test_target_flags(args)
		&& optional_compiler_target_flags.all(os.getenv(it) == '') {
		return none
	}
	return external_tool_args_with_output(args)
}

// prod_tool_build_args returns the build arguments with `-prod` appended, or
// none when the launcher should use the requested build arguments directly.
fn prod_tool_build_args(tool_name string, build_args []string) ?[]string {
	// Replacing the compiler invalidates its tool cache key. The next self
	// build would pay for optimizing the helper again before it can run.
	if tool_name == 'vself' || '-prod' in build_args {
		return none
	}
	mut prod_args := build_args.clone()
	prod_args << '-prod'
	if pref.tcc_with_prod_requested(prod_args) {
		return none
	}
	return prod_args
}

// fresh_cached_tool_binary returns a plain cache binary whose recorded inputs
// still match, or none when that entry has to be built or rebuilt. Keeping the
// lookup separate from run_cached_tool_entry lets the launcher reuse a working
// fallback before attempting a production build that may fail again.
fn fresh_cached_tool_binary(vexe string, vroot string, tool_name string, tool_source string, build_args []string, options ToolCacheBuildOptions) ?string {
	entry := tool_cache_entry(vexe, vroot, tool_name, tool_source, build_args, options) or {
		return none
	}
	if tool_cache_stale_reason(entry) != '' {
		return none
	}
	return entry.binary
}

// run_cached_tool_entry serves one cache entry: it reuses the binary when
// fresh, else installs the tool's external modules, refuses a recorded
// failure, builds, and execs. It never returns on success, since exec replaces
// the process. False means the caller should try another entry: no usable
// cache slot, a recorded failure, or a failed build. `attempt` describes a
// build that the caller has a fallback for, such as a production build. It is
// empty for the last build, whose failure is reported and ends the launcher.
fn run_cached_tool_entry(vexe string, vroot string, tool_name string, tool_source string, compile_args []string, build_args []string, tool_args []string, attempt string, options ToolCacheBuildOptions) bool {
	entry := tool_cache_entry(vexe, vroot, tool_name, tool_source, build_args, options) or {
		if tool_cache_is_verbose() {
			eprintln('> running `${tool_name}` from source, because ${err.msg()}')
		}
		return false
	}
	reason := tool_cache_stale_reason(entry)
	if reason == '' {
		if tool_cache_is_verbose() {
			eprintln('> reusing the cached `${tool_name}` at `${entry.binary}`')
		}
		exec_cached_tool(entry.binary, tool_args)
	}
	// Install what the tool needs from outside vlib first: this can make a recorded
	// `cannot import module` failure below stale, since it stamps the missing module.
	install_external_tool_modules(tool_name, tool_source, compile_args)
	if recorded := unbuildable_tool_failure(entry) {
		if attempt != '' {
			// A build already known to fail for these sources is not an
			// error: the next one may still succeed.
			return false
		}
		// Rebuilding a tool that is already known to not compile would cost seconds on
		// every single invocation, so report the recorded failure straight away instead.
		eprintln(recorded.trim_space())
		exit(1)
	}
	if tool_cache_is_verbose() {
		eprintln('> recompiling `${tool_name}`, because ${reason}')
	}
	build_tool_binary(vexe, entry) or {
		if attempt != '' {
			if tool_cache_is_verbose() {
				eprintln('> ${attempt} of `${tool_name}` failed, falling back: ${err.msg().trim_space()}')
			}
			return false
		}
		eprintln(err.msg().trim_space())
		exit(1)
	}
	exec_cached_tool(entry.binary, tool_args)
	return true
}

// run_uncached_external_tool keeps directory inputs from publishing a shared executable
// beside their sources. Wait for both children so Windows has released their image locks
// before removing the private build, including when compilation or the tool fails.
// `fallback_args` build the tool with the caller's own flags when the first build fails.
fn run_uncached_external_tool(vexe string, tool_name string, tool_source string, compiler_build_args []string, tool_args []string, fallback_args ?[]string) int {
	stage_dir := create_tool_cache_stage_dir(os.vtmp_dir()) or {
		eprintln('cannot build `${tool_name}`: ${err.msg()}')
		return 1
	}
	defer { remove_tool_stage_dir(stage_dir) }
	binary := os.join_path(stage_dir, '${tool_name}${tool_exe_suffix()}')
	mut build_code := 0
	if args := fallback_args {
		build_code = build_uncached_tool(vexe, tool_name, tool_source, compiler_build_args, binary, true)
		if build_code != 0 {
			build_code = build_uncached_tool(vexe, tool_name, tool_source, args, binary, false,
				caller_flags: true
			)
		}
	} else {
		build_code = build_uncached_tool(vexe, tool_name, tool_source, compiler_build_args, binary, false)
	}
	if build_code != 0 {
		return build_code
	}
	if !os.is_file(binary) {
		eprintln('compiler exited successfully but did not produce `${binary}`')
		return 1
	}
	$if windows {
		// `v up` must defer wiping VTMP until its executable has been closed too.
		return run_windows_cached_tool(binary, tool_args)
	}
	mut tool := os.new_process(binary)
	tool.set_args(tool_args)
	defer { tool.close() }
	// The launcher must stay alive to delete the staged tool, including after cancellation.
	return driver.wait_for_run(mut tool) or {
		eprintln('cannot run `${tool_name}`: ${err.msg()}')
		return 1
	}
}

// build_uncached_tool compiles a tool to `binary` and returns the exit code of the compiler. When
// `has_fallback` is set, a failure is explained only in verbose mode: the next build reports its own.
fn build_uncached_tool(vexe string, tool_name string, tool_source string, compiler_build_args []string, binary string, has_fallback bool, options ToolCacheBuildOptions) int {
	mut build_args := compiler_build_args.clone()
	build_args << ['-d', 'v_cached_tool', '-o', binary, tool_source]
	// The prefix already includes VFLAGS. Build with tool_build_environment, which clears
	// it (and VCOVDIR for the test runners), so the flags are not prepended twice, and do
	// not retry the build with another compiler.
	mut build := os.new_process(vexe)
	build.set_args(build_args)
	build.set_environment(tool_build_environment(tool_name, options))
	mut output := ''
	if has_fallback {
		build.set_redirect_stdio_merged()
		build.run()
		// Drain the pipe before waiting, as build_tool_binary does.
		output = build.stdout_slurp().trim_space()
	}
	build.wait()
	code := build.code
	build.close()
	if output != '' {
		if code == 0 {
			eprintln(output)
		} else if tool_cache_is_verbose() {
			eprintln('> build without the target flags of `${tool_name}` failed, falling back: ${output}')
		}
	}
	return code
}

// install_external_tool_modules installs modules outside vlib, listed in a tool's `v.mod`
// `dev_dependencies`, right before the tool is compiled. No bundled tool currently needs one;
// when one does, compiling without it fails with a confusing `cannot import module` error.
// Sandboxed packaging has no network access, and must provide such modules itself, just like
// it does for `v build-tools`.
fn install_external_tool_modules(tool_name string, tool_source string, compile_args []string) {
	if os.getenv('VTEST_SANDBOXED_PACKAGING') != '' {
		return
	}
	// A `-path` replaces the default module roots, including VMODULES, where modules are
	// installed. So a build with a `-path` is left to the compiler, which reports a module
	// that is really missing.
	if '-path' in compile_args {
		return
	}
	util.ensure_modules_for_tool_are_installed(tool_name, tool_source, tool_cache_is_verbose()) or {
		eprintln(err.msg())
		exit(1)
	}
}

// external_tool_compile_args applies launcher-only build policy to a `cmd/tools/` helper.
// Diagnostic tools used to be built this way by `util.launch_tool`: keep them GC-free so
// they can start even when libgc cannot allocate executable pages or cannot be loaded.
fn external_tool_compile_args(tool_name string, prefix_args []string) []string {
	mut compile_args := external_tool_host_args(tool_name, prefix_args)
	if tool_name in test_session_tools {
		compile_args = external_tool_args_without_test_target_flags(compile_args)
		if test_session_tool_c_compiler_needs_gc_none(compile_args) {
			compile_args << ['-gc', 'none']
		}
	}
	return compile_args
}

// external_tool_host_args removes the options that never apply to the build of a helper, and
// keeps the target flags that only the test session runners are built without.
fn external_tool_host_args(tool_name string, prefix_args []string) []string {
	mut compile_args := external_tool_args_without_ownership(prefix_args)
	// `-run-only` selects test functions. A tool has none: with the names in its build, `v test`
	// compiled its runner again for every selection.
	compile_args = external_tool_args_without_options(compile_args, ['-run-only'])
	if tool_name in ['vfmt', 'vself'] || tool_name in test_session_tools {
		// Backend/target options describe formatting rules, the replacement
		// compiler, or test programs. Build the helper for the host C backend.
		_, native_args := split_tool_backend_args(compile_args)
		compile_args = external_tool_args_without_target(native_args)
	}
	if tool_name == 'vfmt' {
		// vfmt reads `-path` from VFLAGS itself, to find the modules a file imports.
		// Building it with them only made a new build of the tool for every `-path`.
		compile_args = external_tool_args_without_path(compile_args)
	}
	if tool_name in tools_built_without_coverage {
		compile_args = external_tool_args_without_coverage(compile_args)
	}
	if tool_name in ['vself', 'vup', 'vdoctor', 'vsymlink'] {
		compile_args = external_tool_args_without_gc(compile_args)
		if '-g' !in compile_args {
			compile_args << '-g'
		}
		compile_args << ['-gc', 'none']
	}
	if pref.tcc_with_prod_requested(compile_args) {
		compile_args = external_tool_args_without_prod(compile_args)
	}
	return compile_args
}

// external_tool_args_without_prod removes only the private helper's production option.
// Tool runtime arguments retain the caller's requested compiler configuration.
fn external_tool_args_without_prod(args []string) []string {
	mut result := []string{cap: args.len}
	mut value_follows := false
	for i, arg in args {
		if value_follows {
			result << arg
			value_follows = false
			continue
		}
		if arg == '-prod' { continue }
		result << arg
		value_follows = if arg in ['-prof', '-profile'] {
			profile_option_consumes_value(args, i)
		} else {
			arg == '-cf' || pref.option_may_consume_value(arg)
		}
	}
	return result
}

fn external_tool_args_without_target(args []string) []string {
	mut result := []string{cap: args.len}
	mut skip_target_value := false
	mut value_follows := false
	for i, arg in args {
		if skip_target_value {
			skip_target_value = false
			continue
		}
		if value_follows {
			result << arg
			value_follows = false
			continue
		}
		if arg in ['-os', '-arch', '-wit'] {
			skip_target_value = true
			continue
		}
		if arg in ['-cross', '-component'] || arg.starts_with('-os=') || arg.starts_with('-arch=') {
			continue
		}
		result << arg
		value_follows = if arg in ['-prof', '-profile'] {
			profile_option_consumes_value(args, i)
		} else {
			arg == '-cf' || pref.option_may_consume_value(arg)
		}
	}
	return result
}

// external_tool_args_without_path removes `-path` and its value.
fn external_tool_args_without_path(args []string) []string {
	return external_tool_args_without_options(args, ['-path'])
}

// external_tool_args_without_coverage removes `-coverage` or `-cov` and its folder.
fn external_tool_args_without_coverage(args []string) []string {
	return external_tool_args_without_options(args, ['-coverage', '-cov'])
}

// external_tool_args_without_options removes each of `options` and the value after it.
fn external_tool_args_without_options(args []string, options []string) []string {
	mut result := []string{cap: args.len}
	mut skip_option_value := false
	mut value_follows := false
	for i, arg in args {
		if skip_option_value {
			skip_option_value = false
			continue
		}
		if value_follows {
			result << arg
			value_follows = false
			continue
		}
		if arg in options {
			skip_option_value = true
			continue
		}
		result << arg
		value_follows = if arg in ['-prof', '-profile'] {
			profile_option_consumes_value(args, i)
		} else {
			arg == '-cf' || pref.option_may_consume_value(arg)
		}
	}
	return result
}

fn split_tool_backend_args(args []string) ([]string, []string) {
	mut backend_args := []string{}
	mut other_args := []string{}
	mut backend_value_follows := false
	mut value_follows := false
	for i, arg in args {
		if value_follows {
			other_args << arg
			value_follows = false
		} else if backend_value_follows {
			backend_args << arg
			backend_value_follows = false
		} else if arg in ['-b', '-backend'] {
			backend_args << arg
			backend_value_follows = true
		} else if arg.starts_with('-b=') || arg.starts_with('-backend=') {
			backend_args << arg
		} else if arg == '-native' {
			backend_args << ['-b', 'native']
		} else {
			other_args << arg
			value_follows = if arg in ['-prof', '-profile'] {
				profile_option_consumes_value(args, i)
			} else {
				arg == '-cf' || pref.option_may_consume_value(arg)
			}
		}
	}
	return backend_args, other_args
}

fn external_tool_args_without_gc(args []string) []string {
	mut result := []string{cap: args.len}
	mut skip_gc_value := false
	for arg in args {
		if skip_gc_value {
			skip_gc_value = false
			continue
		}
		if arg == '-gc' {
			skip_gc_value = true
			continue
		}
		if arg.starts_with('-gc=') {
			continue
		}
		result << arg
	}
	return result
}

// external_tool_args_without_test_target_flags removes the compiler options that describe the
// programs a test session compiles and runs, so they must not describe the runner itself:
// `-gc none` and sanitizer `-cflags` make a sanitizer report the runner's own allocations, while
// `-race`, `-prealloc` and the allocator-tracking defines do not build it at all. Whether the
// session also receives them as runtime arguments is up to `external_tool_runtime_args`.
fn external_tool_args_without_test_target_flags(args []string) []string {
	mut result := []string{cap: args.len}
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg in ['-gc', '-cflags', '-ldflags'] {
			i += 2
			continue
		}
		if arg.starts_with('-gc=') || arg.starts_with('-cflags=') || arg.starts_with('-ldflags=') {
			i++
			continue
		}
		if arg in ['-race', '-prealloc', '-musl', '-glibc'] {
			i++
			continue
		}
		if arg in ['-d', '-define'] && i + 1 < args.len
			&& arg_uses_test_target_flag(args[i + 1]) {
			i += 2
			continue
		}
		if arg.starts_with('-d') && arg.len > 2 && arg_uses_test_target_flag(arg[2..]) {
			i++
			continue
		}
		result << arg
		i++
		// Keep the operand of any other option as it is, even when it spells a flag here.
		if arg in ['-prof', '-profile'] {
			if i < args.len && profile_option_consumes_value(args, i - 1) {
				result << args[i]
				i++
			}
		} else if arg == '-cf' || pref.option_may_consume_value(arg) {
			if i < args.len {
				result << args[i]
				i++
			}
		}
	}
	return result
}

// arg_uses_test_target_flag reports whether the compiler define selects the allocator or heap
// tracking of the programs under test.
fn arg_uses_test_target_flag(define string) bool {
	name := define.all_before('=').trim_space()
	return name in ['prealloc', 'track_heap', 'track_heap_test_stub', 'vrace']
		|| name.starts_with('prealloc_')
}

// test_session_tool_c_compiler_needs_gc_none reports whether the test session runner has to
// keep the C allocator because its C compiler cannot link the default Boehm collector.
// `musl-gcc` links `-lgc`, and the musl images that use it as a target toolchain do not install
// a musl-built libgc. The runner starts on the host, so it can run without a collector.
fn test_session_tool_c_compiler_needs_gc_none(args []string) bool {
	mut ccompiler := ''
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg == '-cc' && i + 1 < args.len {
			ccompiler = args[i + 1]
			i += 2
			continue
		}
		if arg.starts_with('-cc=') {
			ccompiler = arg['-cc='.len..]
			i++
			continue
		}
		if arg in ['-prof', '-profile'] {
			i += if profile_option_consumes_value(args, i) { 2 } else { 1 }
			continue
		}
		i += if arg == '-cf' || pref.option_may_consume_value(arg) { 2 } else { 1 }
	}
	return os.file_name(ccompiler).ends_with('musl-gcc')
}

// external_tool_args_without_ownership removes the ownership modes from the build of a
// `cmd/tools/` helper. They describe the programs the tool compiles (and are passed to it
// again at run time), not the tool itself, whose sources are not ownership-clean.
fn external_tool_args_without_ownership(args []string) []string {
	mut result := []string{cap: args.len}
	mut value_follows := false
	for i, arg in args {
		if value_follows {
			result << arg
			value_follows = false
			continue
		}
		if arg in ['-ownership', '--ownership', '-autofree'] {
			continue
		}
		result << arg
		value_follows = if arg in ['-prof', '-profile'] {
			profile_option_consumes_value(args, i)
		} else {
			arg == '-cf' || pref.option_may_consume_value(arg)
		}
	}
	return result
}

// external_tool_build_args keeps compiler options that affect a tool binary while dropping
// modes that deliberately do not produce one. Those modes still apply to the requested tool
// command, but passing `-check` to the private tool build makes the compiler exit successfully
// without creating the executable that the launcher must run.
fn external_tool_build_args(tool_name string, prefix_args []string) []string {
	return external_tool_args_with_output(external_tool_compile_args(tool_name, prefix_args))
}

// external_tool_args_with_output drops the modes that do not produce an executable.
fn external_tool_args_with_output(args []string) []string {
	return args.filter(it !in ['-check', '-check-syntax', '-c'])
}

fn print_help(args []string, command_index int) {
	if command_index >= 0 && command_index + 1 < args.len && args[command_index + 1] == 'self' {
		println('Usage: v self [options]')
		println('Rebuild V with the passed options.')
		return
	}
	topic := if command_index >= 0 && command_index + 1 < args.len {
		args[command_index + 1]
	} else {
		'default'
	}
	help.print_and_exit(topic, exit_code: 0)
}

fn merged_v_args() []string {
	mut args := []string{}
	if vflags := os.getenv_opt('VFLAGS') {
		args << cmdexec.split_args(vflags) or {
			eprintln('invalid VFLAGS: ${err.msg()}')
			exit(1)
		}
	}
	args << os.args[1..]
	return args
}

fn is_inline_source_option(arg string) bool {
	return arg == '-e' || arg.starts_with('-e=') || arg == '-http'
}

// compiler_args_before_program excludes inline source and program arguments
// from launcher-only compiler selection and option cleanup. Inline execution
// starts a nested `run` invocation, so both boundaries must be preserved.
fn compiler_args_before_program(args []string) []string {
	mut option_value_follows := false
	mut runs_input := false
	for i, arg in args {
		if option_value_follows {
			option_value_follows = false
			continue
		}
		if is_inline_source_option(arg) {
			return args[..i]
		}
		if arg in ['-prof', '-profile'] {
			option_value_follows = profile_option_consumes_value(args, i)
			continue
		}
		if arg == '-raw-vsh-tmp-prefix' {
			runs_input = true
		}
		if arg == '-cf' || pref.option_may_consume_value(arg) {
			option_value_follows = true
			continue
		}
		if !runs_input && arg in ['run', 'crun'] {
			runs_input = true
			continue
		}
		if !arg.starts_with('-') || arg == '-' {
			if runs_input || arg.ends_with('.vsh') || arg.ends_with('.wasm') {
				return args[..i + 1]
			}
			break
		}
	}
	return args
}

fn selected_backend(args []string) string {
	mut backend := 'c'
	mut target_arch := pref.host_arch()
	mut backend_value_follows := false
	mut arch_value_follows := false
	mut option_value_follows := false
	for i, arg in args {
		if backend_value_follows {
			backend = arg
			backend_value_follows = false
			continue
		}
		if arch_value_follows {
			target_arch = arg
			arch_value_follows = false
			continue
		}
		if option_value_follows {
			option_value_follows = false
			continue
		}
		if arg == '-arch' {
			arch_value_follows = true
			continue
		}
		if arg == '-native' {
			backend = 'native'
			continue
		}
		if arg in ['-b', '-backend'] {
			backend_value_follows = true
			continue
		}
		for option in ['-b=', '-backend='] {
			if arg.starts_with(option) {
				backend = arg.all_after(option)
				break
			}
		}
		if arg in ['-prof', '-profile'] {
			option_value_follows = profile_option_consumes_value(args, i)
			continue
		}
		if arg == '-cf' || pref.option_may_consume_value(arg) {
			option_value_follows = true
		}
	}
	return match backend {
		'js_browser', 'js_node' { 'js' }
		'typescript' { 'ts' }
		'native' { pref.native_backend_for_arch(target_arch) }
		else { backend }
	}
}

// profile_option_consumes_value mirrors the driver's optional profile output argument.
fn profile_option_consumes_value(args []string, idx int) bool {
	next := args[idx + 1] or { return false }
	if next == '-' {
		return true
	}
	if next.starts_with('-') {
		return false
	}
	if next in ['run', 'build', 'test', 'doc'] || next.ends_with('.v')
		|| next.ends_with('.vv') || next.ends_with('.vsh') || os.is_dir(next) {
		return false
	}
	for later in args[idx + 2..] {
		if !later.starts_with('-') {
			return true
		}
	}
	return false
}

fn find_vroot(executable string) ?string {
	$if v_cached_tool ? {
		// Optional compiler binaries live in the tool cache too. Dispatch their
		// children from the same source tree instead of walking the cache path.
		baked_root := @VMODROOT
		if os.is_file(os.join_path(baked_root, 'GNUmakefile'))
			&& os.is_dir(os.join_path(baked_root, 'vlib', 'v')) {
			return baked_root
		}
		return none
	}
	mut current := if os.is_dir(executable) {
		os.real_path(executable)
	} else {
		os.real_path(os.dir(executable))
	}
	for _ in 0 .. 32 {
		if os.is_file(os.join_path(current, 'GNUmakefile'))
			&& os.is_dir(os.join_path(current, 'vlib', 'v')) {
			return current
		}
		parent := os.dir(current)
		if parent == current {
			break
		}
		current = parent
	}
	return none
}
