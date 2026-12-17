module main

import os
import time

fn test_vls_env_passes_workspace_compiler() {
	ws := Workspace{
		compiler: '/tmp/fake-v'
		root:     os.real_path(os.vtmp_dir())
	}
	// No explicit override: the workspace compiler is passed through so a
	// checkout launch without a global `v` still analyzes correctly.
	old := os.getenv('VLS_V_COMMAND')
	os.unsetenv('VLS_V_COMMAND')
	env := vls_env(ws)
	assert env['VLS_V_COMMAND'] == '/tmp/fake-v', env['VLS_V_COMMAND']
	if old != '' {
		os.setenv('VLS_V_COMMAND', old, true)
	} else {
		os.unsetenv('VLS_V_COMMAND')
	}
}

fn test_vls_env_respects_an_explicit_override() {
	ws := Workspace{
		compiler: '/tmp/fake-v'
		root:     os.real_path(os.vtmp_dir())
	}
	old := os.getenv('VLS_V_COMMAND')
	os.setenv('VLS_V_COMMAND', '/tmp/custom-v', true)
	env := vls_env(ws)
	assert env['VLS_V_COMMAND'] == '/tmp/custom-v', env['VLS_V_COMMAND']
	if old != '' {
		os.setenv('VLS_V_COMMAND', old, true)
	} else {
		os.unsetenv('VLS_V_COMMAND')
	}
}

fn test_vls_tool_is_one_read_only_tool() {
	spec := spec_vls()
	assert spec.read_only(), 'v_vls must be read-only: rename returns a plan without modifying files'
	assert spec.tool.name == 'v_vls'
	desc := spec.tool.description.to_lower()
	assert desc.contains('plan'), spec.tool.description
	assert desc.contains('no file'), spec.tool.description
	with_vls := tool_specs_for(true).map(it.tool.name)
	without_vls := tool_specs_for(false).map(it.tool.name)
	assert with_vls.len == without_vls.len + 1
	assert with_vls.filter(it.contains('vls')) == ['v_vls']
	assert 'v_vls' !in without_vls
}

fn test_vls_command_args_maps_every_action() {
	for action in vls_file_actions {
		assert vls_command_args([action, 'a.v'], '/w/a.v')! == [action, '/w/a.v']
	}
	for action in ['hover', 'definition', 'references', 'completion'] {
		assert vls_command_args([action, 'a.v', '3', '4'], '/w/a.v')! == [action, '/w/a.v', '3',
			'4']
	}
	assert vls_command_args(['rename', 'a.v', '3', '4', 'b'], '/w/a.v')! == ['rename', '/w/a.v',
		'3', '4', 'b']
}

fn expect_vls_args_error(args []string, fragment string) {
	if command := vls_command_args(args, '/w/a.v') {
		assert false, '${args} must be rejected, got ${command}'
	} else {
		assert err.msg().contains(fragment), err.msg()
	}
}

fn test_vls_command_args_rejects_bad_input() {
	expect_vls_args_error(['format', 'a.v'], 'unknown action `format`')
	expect_vls_args_error([], 'unknown action ``')
	expect_vls_args_error(['check', 'a.v', '1'], '`check` takes FILE')
	expect_vls_args_error(['hover', 'a.v', '1'], '`hover` takes FILE LINE COL')
	expect_vls_args_error(['rename', 'a.v', '1', '2'], '`rename` takes FILE LINE COL NEW_NAME')
	expect_vls_args_error(['rename', 'a.v', '1', '2', ''], '`rename` takes FILE LINE COL NEW_NAME')
	expect_vls_args_error(['hover', 'a.v', '-1', '0'], 'zero-based integers, not `-1`')
	expect_vls_args_error(['hover', 'a.v', '1', '--mcp'], 'zero-based integers, not `--mcp`')
}

fn test_vls_tool_reports_bad_arguments_without_running_vls() {
	ws := Workspace{
		root: os.real_path(os.vtmp_dir())
	}
	assert tool_vls(ws, '{}').contains('args must start with an action and a file')
	assert tool_vls(ws, '{"args":["hover","/outside/a.v",1,2]}').contains('outside the workspace')
	// Numbers in the array are accepted as well as strings.
	missing := tool_vls(ws, '{"args":["hover","vmcp_no_such_file.v",1,2]}')
	assert missing.contains('is not a file'), missing
}

// with_vls_lookup runs `f` with VLS_PATH and PATH replaced, restoring both.
fn with_vls_lookup(vls_path string, path string, f fn ()) {
	old_vls_path := os.getenv('VLS_PATH')
	old_path := os.getenv('PATH')
	os.setenv('VLS_PATH', vls_path, true)
	os.setenv('PATH', path, true)
	f()
	os.setenv('VLS_PATH', old_vls_path, true)
	os.setenv('PATH', old_path, true)
}

fn test_find_vls_binary_skips_directories_and_plain_files() {
	root := os.join_path(os.vtmp_dir(), 'vmcp_find_vls_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	name := $if windows { 'vls.exe' } $else { 'vls' }
	// A VLS source checkout on PATH is a directory named `vls`.
	checkout := os.join_path(root, 'src')
	os.mkdir_all(os.join_path(checkout, name)) or { panic(err) }
	plain := os.join_path(root, 'plain')
	os.mkdir_all(plain) or { panic(err) }
	os.write_file(os.join_path(plain, name), 'not a program') or { panic(err) }
	os.chmod(os.join_path(plain, name), 0o644) or { panic(err) }
	bin := os.join_path(root, 'bin')
	os.mkdir_all(bin) or { panic(err) }
	real_vls := os.join_path(bin, name)
	os.write_file(real_vls, '#!/bin/sh\n') or { panic(err) }
	os.chmod(real_vls, 0o755) or { panic(err) }

	with_vls_lookup(os.join_path(checkout, name), checkout, fn () {
		found := find_vls_binary()
		assert found == none, 'a directory named vls was taken for the binary: ${found}'
	})
	$if !windows {
		with_vls_lookup('', plain, fn () {
			assert find_vls_binary() == none, 'a non-executable vls file was taken for the binary'
		})
	}
	// Windows has no executable bit, so a plain file named vls.exe counts as a program there.
	search_dirs := $if windows { [checkout, bin] } $else { [checkout, plain, bin] }
	with_vls_lookup(os.join_path(checkout, name), search_dirs.join(os.path_delimiter),
		fn [real_vls] () {
			assert find_vls_binary() or { '' } == real_vls
		})
	with_vls_lookup(real_vls, checkout, fn [real_vls] () {
		assert find_vls_binary() or { '' } == real_vls
	})
}

// The mock process is this test binary, run again with a probe argument. Its
// output is bounded, and the streams probe has a watchdog, so a reader that
// deadlocks fails on the lengths below instead of hanging the suite.
const vls_probe_flag = '--vmcp-test-vls-probe'
const vls_probe_chunk = 4096
const vls_probe_stream_bytes = 512 * 1024

fn testsuite_begin() {
	if os.args.len > 2 && os.args[1] == vls_probe_flag {
		run_vls_probe(os.args[2])
		exit(0)
	}
}

fn run_vls_probe(mode string) {
	match mode {
		'streams' {
			spawn fn () {
				time.sleep(30 * time.second)
				exit(2)
			}()
			chunk := 'x'.repeat(vls_probe_chunk)
			mut written := 0
			// Interleave the streams: a reader that drains stdout first stops
			// making progress as soon as the stderr pipe fills.
			for written < vls_probe_stream_bytes {
				eprint(chunk)
				print(chunk)
				written += vls_probe_chunk
			}
		}
		'json' {
			println('{"ok":true}')
			eprintln('vls: diagnostic noise')
		}
		else {}
	}
}

fn test_collect_process_output_drains_both_streams() {
	mut process := os.new_process(os.executable())
	process.set_args([vls_probe_flag, 'streams'])
	process.set_redirect_stdio()
	process.run()
	output, errors := collect_process_output(mut process)
	process.wait()
	code := process.code
	process.close()
	assert code == 0
	assert output.len == vls_probe_stream_bytes, 'stdout was truncated: ${output.len}'
	assert errors.len == vls_probe_stream_bytes, 'stderr was truncated: ${errors.len}'
}

fn test_run_vls_command_keeps_successful_stdout_machine_readable() {
	ws := Workspace{
		root: os.real_path(os.vtmp_dir())
	}
	run := run_vls_command(ws, os.executable(), [vls_probe_flag, 'json'])
	assert run.exit_code == 0
	assert run.output == '{"ok":true}\n', run.output
	assert !run.output.contains('diagnostic noise'), run.output
}
