// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
// vtest build: !windows
module main

import os
import time
import v.cmdexec

// The runner of a test session is built without `-gc`, `-cflags`, `CFLAGS`, ... because they
// describe the tests. Some toolchains link nothing without them, so a runner that cannot be built
// that way has to be built with the caller's flags. These tests simulate such toolchains with a
// wrapper around the C compiler, and launch a small `vtest` tool from a source tree of their own.

const root = os.join_path(os.vtmp_dir(), 'v_test_session_toolchain_${os.getpid()}')
const launcher = os.join_path(root, 'v')
const tool_source = os.join_path(root, 'cmd', 'tools', 'vtest.v')
const runner_output = 'the session runner started'
const rejection = 'this toolchain cannot build that'

// without_libgc rejects a build that uses the Boehm collector, like an installation without libgc.
const without_libgc = '
for arg in "$@"; do
	case "\$arg" in
		*libgc.*|-lgc|-DGC_THREADS=1) echo "${rejection}" >&2; exit 1;;
	esac
done
'

// needs_sysroot rejects every build without one of the user's own toolchain flags.
const needs_sysroot = '
found=0
for arg in "$@"; do
	case "\$arg" in
		-DUSER_SYSROOT|-L/opt/user) found=1;;
	esac
done
if [ \$found = 0 ]; then echo "${rejection}" >&2; exit 1; fi
'

const rejects_everything = '
echo "${rejection}" >&2
exit 1
'

struct Toolchain {
	folder string
	cc     string
	log    string // one line for each compilation or link that the wrapper was asked for
}

fn testsuite_begin() {
	os.mkdir_all(os.dir(tool_source))!
	os.chmod(root, 0o700)!
	// Only the dispatcher uses this small source tree; the compiler keeps its baked vlib.
	os.mkdir_all(os.join_path(root, 'vlib', 'v'))!
	os.write_file(os.join_path(root, 'GNUmakefile'), '')!
	os.cp(@VEXE, launcher)!
	os.chmod(launcher, 0o755)!
	write_tool("fn main() { println('${runner_output}') }\n")!
}

fn testsuite_end() {
	os.rmdir_all(root) or {}
}

// write_tool replaces the session runner. A source as new as its build counts as changed.
fn write_tool(source string) ! {
	os.write_file(tool_source, source)!
	old := int(time.now().unix()) - 3600
	os.utime(tool_source, old, old)!
}

fn new_toolchain(name string, body string) !Toolchain {
	folder := os.join_path(root, name)
	for child in ['cache', 'tmp'] {
		os.mkdir_all(os.join_path(folder, child), mode: 0o700)!
	}
	toolchain := Toolchain{
		folder: folder
		cc:     os.join_path(folder, 'wrapped-cc')
		log:    os.join_path(folder, 'cc.log')
	}
	os.write_file(toolchain.cc, '#!/bin/sh\ncase "$*" in\n\t--version|-v|-dump*) exec cc "$@";;\nesac\necho "$*" >> ${os.quoted_path(toolchain.log)}\n${body}\nexec cc "$@"\n')!
	os.chmod(toolchain.cc, 0o755)!
	return toolchain
}

fn (toolchain Toolchain) test(flags []string, settings map[string]string) os.Result {
	mut environment := {
		'CFLAGS':                        ''
		'LDFLAGS':                       ''
		'VFLAGS':                        ''
		'VTMP':                          os.join_path(toolchain.folder, 'tmp')
		'VTOOLS_CACHE_DIR':              os.join_path(toolchain.folder, 'cache')
		'VTOOLS_NO_CACHE':               ''
		'VTOOLS_CACHE_VERBOSE':          ''
		'V_C_ERROR_BUG_REPORT_DISABLED': '1'
	}
	for name, value in settings {
		environment[name] = value
	}
	mut args := ['-cc', toolchain.cc]
	args << flags
	args << ['test', 'some_test.v']
	return cmdexec.run_in_merged_with_env(launcher, args, root, environment)
}

fn (toolchain Toolchain) calls() []string {
	return os.read_lines(toolchain.log) or { [] }
}

// default_runner_builds reports whether `cc` links a runner with the default collector here, as
// the builds without `-gc none` need. Its own tool cache makes it cheap to ask again.
fn default_runner_builds() !bool {
	return new_toolchain('probe', '')!.test([]string{}, {}).exit_code == 0
}

// check_fallback requires that the runner starts, without any trace of the build that failed,
// that the next run compiles nothing, and that `VTOOLS_NO_CACHE` works the same way.
fn check_fallback(toolchain Toolchain, flags []string, settings map[string]string) {
	first := toolchain.test(flags, settings)
	assert first.exit_code == 0, '${flags} ${settings}: ${first.output}'
	assert first.output.trim_space() == runner_output
	calls := toolchain.calls()
	assert calls.len > 0
	second := toolchain.test(flags, settings)
	assert second.exit_code == 0, '${flags} ${settings}: ${second.output}'
	assert second.output.trim_space() == runner_output
	assert toolchain.calls() == calls, 'the second run compiled the runner again'
	mut uncached_settings := settings.clone()
	uncached_settings['VTOOLS_NO_CACHE'] = '1'
	uncached := toolchain.test(flags, uncached_settings)
	assert uncached.exit_code == 0, '${flags} ${settings}: ${uncached.output}'
	assert uncached.output.trim_space() == runner_output
	assert toolchain.calls().len > calls.len
}

fn test_gc_none_session_without_libgc() {
	toolchain := new_toolchain('libgc', without_libgc)!
	check_fallback(toolchain, ['-g', '-gc', 'none'], {})
	// With `-prod` in the options there is no separate production build.
	check_fallback(toolchain, ['-prod', '-gc', 'none'], {})
}

fn test_sessions_that_need_the_toolchain_flags_of_the_user() {
	toolchain := new_toolchain('sysroot', needs_sysroot)!
	check_fallback(toolchain, ['-gc', 'none', '-cflags', '-DUSER_SYSROOT'], {})
	if default_runner_builds()! {
		// Only the environment differs between the two builds of the runner.
		check_fallback(toolchain, []string{}, {
			'CFLAGS': '-DUSER_SYSROOT'
		})
	}
	// The fallback binary belongs to the flags that it was built with.
	before := toolchain.calls().len
	check_fallback(toolchain, ['-gc', 'none'], {
		'CFLAGS': '-DUSER_SYSROOT -DUSER_OTHER'
	})
	assert toolchain.calls()[before..].any(it.contains('-DUSER_OTHER'))
}

fn test_sessions_that_need_the_linker_flags_of_the_user() {
	toolchain := new_toolchain('library', '
case "$*" in
	*"-o out "*) ;;
	*) exec cc "$@";;
esac
${needs_sysroot}')!
	check_fallback(toolchain, ['-gc', 'none', '-ldflags', '-L/opt/user'], {})
	check_fallback(toolchain, ['-gc', 'none'], {
		'LDFLAGS': '-L/opt/user'
	})
}

fn test_a_working_toolchain_builds_the_runner_without_the_flags_of_the_tests() {
	if !default_runner_builds()! {
		eprintln('> skipping, `cc` cannot build a runner with the default collector')
		return
	}
	toolchain := new_toolchain('working', '')!
	for settings in [map[string]string{}, {
		'VTOOLS_NO_CACHE': '1'
	}] {
		mut target := settings.clone()
		target['CFLAGS'] = '-DUSER_TARGET'
		result := toolchain.test(['-gc', 'none', '-cflags', '-DUSER_TARGET -fsanitize=address,leak'],
			target)
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == runner_output
	}
	calls := toolchain.calls()
	assert calls.len > 0
	assert calls.all(!it.contains('-DUSER_TARGET') && !it.contains('-fsanitize')), calls.str()
	// Other flags for the tests reuse that runner.
	plain := toolchain.test([]string{}, {})
	assert plain.exit_code == 0, plain.output
	assert toolchain.calls() == calls
}

fn test_a_toolchain_that_fails_with_both_sets_of_flags_reports_one_error() {
	toolchain := new_toolchain('broken', rejects_everything)!
	for disabled in ['', '1'] {
		result := toolchain.test(['-gc', 'none', '-cflags', '-DUSER_SYSROOT'], {
			'VTOOLS_NO_CACHE': disabled
		})
		assert result.exit_code != 0
		assert result.output.count(rejection) == 1, result.output
		assert !result.output.contains(runner_output), result.output
	}
}

fn test_a_source_error_of_the_runner_is_reported_once_and_recorded() {
	toolchain := new_toolchain('source_error', '')!
	write_tool('fn main() { missing_function() }\n')!
	defer {
		write_tool("fn main() { println('${runner_output}') }\n") or { panic(err) }
	}
	for disabled in ['', '', '1'] {
		result := toolchain.test(['-gc', 'none', '-cflags', '-O0'], {
			'VTOOLS_NO_CACHE': disabled
		})
		assert result.exit_code != 0
		assert result.output.count('error: ') == 1, result.output
		assert result.output.contains('missing_function'), result.output
	}
	// Every build was recorded as failed, so a cached launch has nothing left to try.
	recorded := toolchain.test(['-gc', 'none', '-cflags', '-O0'], {
		'VTOOLS_CACHE_VERBOSE': '1'
	})
	assert recorded.exit_code == 1
	assert recorded.output.contains('missing_function'), recorded.output
	assert !recorded.output.contains('recompiling'), recorded.output
}
