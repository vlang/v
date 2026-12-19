// Optional delegation to VLS, the V Language Server.
//
// The `v_vls` tool is only registered when a `vls` binary is found on PATH (or
// pointed at by VLS_PATH). It gives an agent access to VLS's project-aware
// answers without leaving the V MCP session. All VLS subcommands share one tool
// with an `action` argument, so an installed VLS adds little to the catalogue.
module main

import os
import time

// vls_file_actions take only a file; vls_position_actions also take a
// zero-based line and column. Each action is the `vls` CLI subcommand.
const vls_file_actions = ['check', 'symbols']
const vls_position_actions = ['hover', 'definition', 'references', 'completion', 'rename']

// spec_vls declares one tool for every VLS subcommand. Its single `args` array
// mirrors the `vls` command line, which keeps the optional tool small in the
// catalogue every agent session reads.
fn spec_vls() ToolSpec {
	return read_only_spec('v_vls',
		'Ask VLS, the V language server. rename returns a plan; no file is modified.',
		input_schema(['args'], {
			'args': SchemaProperty{
				kind:        'array'
				description: 'check|symbols FILE, or hover|definition|references|completion FILE LINE COL, or rename FILE LINE COL NEW_NAME; 0-based'
			}
		}), tool_vls)
}

// vls_command_args validates the tool's `args` and returns the `vls` command
// line, with the file replaced by `path`, its workspace-resolved form.
fn vls_command_args(args []string, path string) ![]string {
	action := if args.len > 0 { args[0] } else { '' }
	if action in vls_file_actions {
		if args.len != 2 {
			return error('`${action}` takes FILE')
		}
		return [action, path]
	}
	if action !in vls_position_actions {
		expected := '${vls_file_actions.join(', ')}, ${vls_position_actions.join(', ')}'
		return error('unknown action `${action}`; expected one of ${expected}')
	}
	if action == 'rename' {
		if args.len != 5 || args[4] == '' {
			return error('`rename` takes FILE LINE COL NEW_NAME')
		}
	} else if args.len != 4 {
		return error('`${action}` takes FILE LINE COL')
	}
	for value in args[2..4] {
		if value.len == 0 || !value.bytes().all(it.is_digit()) {
			return error('LINE and COL must be zero-based integers, not `${value}`')
		}
	}
	mut command := [action, path, args[2], args[3]]
	if action == 'rename' {
		// The `vls rename` CLI prints a WorkspaceEdit; it does not modify files.
		command << args[4]
	}
	return command
}

fn tool_vls(ws &Workspace, arguments string) string {
	args := decode_args(arguments).list('args')
	if args.len < 2 {
		return error_json('args must start with an action and a file')
	}
	path := ws.resolve(args[1]) or { return error_json(err.msg()) }
	command := vls_command_args(args, path) or { return error_json(err.msg()) }
	if !os.is_file(path) {
		return error_json('`${path}` is not a file')
	}
	vls := find_vls_binary() or { return error_json('vls not found on PATH') }
	run := run_vls_command(ws, vls, command)
	if run.exit_code != 0 {
		return error_json('vls ${command[0]} failed: ${run.output}')
	}
	return run.output
}

// run_vls_command runs one `vls` CLI subcommand inside the workspace.
//
// VLS resolves its compiler from `VLS_V_COMMAND` or a `v` found on PATH; it
// does not read the `VEXE` that V MCP itself was launched with. A common
// source-checkout launch (`./v mcp serve`) has `vls` on PATH but no global
// `v`, so without this the compiler-backed tools would analyze with the
// wrong compiler or fail to start. Pass the workspace compiler through the
// child environment unless the user already overrode it explicitly.
fn run_vls_command(ws &Workspace, vls string, args []string) os.Result {
	mut process := os.new_process(vls)
	process.set_args(args)
	process.set_work_folder(ws.root)
	process.set_environment(vls_env(ws))
	process.set_redirect_stdio()
	process.run()
	output, errors := collect_process_output(mut process)
	process.wait()
	code := process.code
	process.close()
	if code != 0 {
		// A failing command has no machine-readable stdout to protect; report
		// both streams so the diagnostic is not lost.
		message := if output.len == 0 {
			errors
		} else if errors.len == 0 {
			output
		} else {
			output + '\n' + errors
		}
		return os.Result{
			exit_code: code
			output:    message
		}
	}
	// Successful stdout stays machine-readable: stderr is diagnostic only.
	return os.Result{
		exit_code: code
		output:    output
	}
}

// collect_process_output drains stdout and stderr together.
//
// stdout_slurp and stderr_slurp block until their own pipe reaches EOF, so
// reading one to completion first deadlocks when the child fills the other
// pipe and stops writing. Both pipes are read without blocking instead, while
// the child is running and until their buffered data is exhausted.
fn collect_process_output(mut process os.Process) (string, string) {
	mut output := ''
	mut errors := ''
	for process.is_alive() || process.is_pending(.stdout) || process.is_pending(.stderr) {
		mut progressed := false
		if process.is_pending(.stdout) {
			chunk := process.stdout_read()
			if chunk.len > 0 {
				output += chunk
				progressed = true
			}
		}
		if process.is_pending(.stderr) {
			chunk := process.stderr_read()
			if chunk.len > 0 {
				errors += chunk
				progressed = true
			}
		}
		if !progressed {
			time.sleep(1 * time.millisecond)
		}
	}
	return output, errors
}

// vls_env returns the child environment for `vls` subprocesses: the current
// environment plus the workspace compiler, unless `VLS_V_COMMAND` is already
// set explicitly.
fn vls_env(ws &Workspace) map[string]string {
	mut env := os.environ()
	if env['VLS_V_COMMAND'] == '' && ws.compiler != '' {
		env['VLS_V_COMMAND'] = ws.compiler
	}
	return env
}

// is_vls_binary reports whether `path` can be run as `vls`: a directory named
// `vls` (for example a VLS source checkout on PATH) or a non-executable file
// does not count.
fn is_vls_binary(path string) bool {
	return os.is_file(path) && os.is_executable(path)
}

// find_vls_binary returns the `vls` executable from VLS_PATH, or else the first
// one on PATH.
fn find_vls_binary() ?string {
	p := os.getenv('VLS_PATH')
	if p != '' && is_vls_binary(p) {
		return p
	}
	for dir in os.getenv('PATH').split(os.path_delimiter) {
		if dir == '' {
			continue
		}
		for name in ['vls', 'vls.exe'] {
			candidate := os.join_path(dir, name)
			if is_vls_binary(candidate) {
				return candidate
			}
		}
	}
	return none
}
