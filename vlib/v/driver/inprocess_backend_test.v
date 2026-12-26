// End-to-end coverage of the in-process backend registry: the launcher builds
// a cached compiler from `-backend-source`, the driver runs the registered
// backend, and the artifact it produces is compiled and runs.
//
// The rebuild-on-source-change check lives in inprocess_backend_cache_test.v:
// one on-demand compiler build already takes most of the default test limit.
module driver

import os
import v.backend
import v.cmdexec
import v.pref

fn inprocess_backend_args(backend_dir string, output string, source string, extra []string) []string {
	mut args := ['-backend-source', backend_dir, '-b', 'demo', '-o', output]
	args << extra
	args << source
	return args
}

fn test_inprocess_backend_registry() {
	$if inprocess_backend ? {
		// A compiler built for one backend cannot switch sources at runtime.
		return
	}
	if !os.is_dir(os.join_path(@VEXEROOT, 'cmd', 'v')) {
		eprintln('skipping: the V source tree is not available')
		return
	}
	root := inprocess_backend_test_root('inprocess_backend_test')!
	defer {
		os.rmdir_all(root) or {}
	}
	hello := inprocess_backend_hello_file(root)!
	backend_dir := inprocess_backend_demo_dir()

	// The backend is compiled on demand and the program it generates runs.
	first_output := os.join_path(root, 'first${inprocess_backend_exe_suffix()}')
	first_build := cmdexec.run(@VEXE, inprocess_backend_args(backend_dir, first_output, hello,
		[]))
	assert first_build.exit_code == 0, first_build.output
	assert os.is_file(first_output), first_build.output
	first := os.exec([first_output])
	assert first.exit_code == 0, first.output
	assert first.output.trim_space() == 'hello from the in-process demo backend', first.output

	// `v run` executes the artifact instead of only building it.
	run := cmdexec.run(@VEXE, ['-backend-source', backend_dir, '-b', 'demo', 'run', hello])
	assert run.exit_code == 0, run.output
	assert run.output.contains('hello from the in-process demo backend'), run.output

	// A target the backend does not support is refused before generation.
	other_os := if pref.host_target().os == 'windows' { 'linux' } else { 'windows' }
	unsupported := cmdexec.run(@VEXE, inprocess_backend_args(backend_dir, os.join_path(root,
		'unsupported'), hello, ['-os', other_os]))
	assert unsupported.exit_code == 1, unsupported.output
	assert unsupported.output.contains('does not support target'), unsupported.output

	// An error returned by generate names the backend and keeps its message.
	failed := cmdexec.run_in_merged_with_env(@VEXE, inprocess_backend_args(backend_dir,
		os.join_path(root, 'failed'), hello, []), '', {
		'V_DEMO_BACKEND_FAIL': '1'
	})
	assert failed.exit_code == 1, failed.output
	assert failed.output.contains('backend `demo` failed'), failed.output
	assert failed.output.contains('V_DEMO_BACKEND_FAIL is set'), failed.output

	// Compiler diagnostics must reach the caller even on a failed build.
	cc_failed := cmdexec.run_in_merged_with_env(@VEXE, inprocess_backend_args(backend_dir,
		os.join_path(root, 'cc_failed'), hello, []), '', {
		'V_DEMO_BACKEND_FAIL': 'cc'
	})
	assert cc_failed.exit_code != 0, cc_failed.output
	assert cc_failed.output.contains('demo_compiler_diagnostic'), cc_failed.output
}

fn test_inprocess_backend_version() {
	check_backend_version('demo', backend.api_version)!
	check_backend_version('demo', backend.api_version + 1) or {
		assert err.msg().contains('backend `demo` implements API version')
		return
	}
	assert false, 'accepted an incompatible backend'
}

fn test_inprocess_backend_tool_args() {
	host := pref.host_target()
	assert backend_tool_args(host, 'demo.s', 'demo.o')! == ['-c', 'demo.s', '-o', 'demo.o']
	assert backend_tool_args(host, 'demo.c', 'demo.obj')! == ['-c', 'demo.c', '-o', 'demo.obj']
	assert backend_tool_args(host, 'demo.o', 'demo')! == ['demo.o', '-o', 'demo']
	arch := if host.arch == 'arm64' { 'amd64' } else { 'arm64' }
	other := pref.target_from(host.os, arch)!
	backend_tool_args(other, 'demo.c', 'demo') or {
		assert err.msg().contains('cannot build for')
		return
	}
	assert false, 'accepted a different target architecture'
}
