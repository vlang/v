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

fn test_vls_rename_is_a_read_only_plan() {
	spec := spec_vls_rename()
	assert spec.read_only(), 'v_vls_rename must be read-only: it returns a plan without modifying files'
	assert spec.tool.name == 'v_vls_rename'
	desc := spec.tool.description.to_lower()
	assert desc.contains('plan'), spec.tool.description
	assert desc.contains('read-only') || desc.contains('no file'), spec.tool.description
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
