// Optional delegation to VLS, the V Language Server.
//
// These tools are only registered when a `vls` binary is found on PATH (or
// pointed at by VLS_PATH). They give an agent access to VLS's project-aware
// diagnostics without leaving the V MCP session.
module main

import os
import time

fn spec_vls_check() ToolSpec {
	return read_only_spec('v_vls_check',
		'Compile-check a V source file using VLS and return its diagnostics as JSON. Only available when `vls` is installed.',
		input_schema(['path'], {
			'path': SchemaProperty{
				kind:        'string'
				description: 'The .v file to check.'
			}
		}), tool_vls_check)
}

fn spec_vls_hover() ToolSpec {
	return read_only_spec('v_vls_hover',
		'Hover information at a position in a V source file using VLS. Only available when `vls` is installed.',
		input_schema(['path', 'line', 'character'], {
			'path':      SchemaProperty{
				kind:        'string'
				description: 'The .v file.'
			}
			'line':      SchemaProperty{
				kind:        'integer'
				description: 'Zero-based line number.'
			}
			'character': SchemaProperty{
				kind:        'integer'
				description: 'Zero-based character offset.'
			}
		}), tool_vls_hover)
}

fn tool_vls_check(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	vls := find_vls_binary() or { return error_json('vls not found on PATH') }
	run := run_vls_command(ws, vls, ['check', path])
	if run.exit_code != 0 {
		return error_json('vls check failed: ${run.output}')
	}
	return run.output
}

fn tool_vls_hover(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	line := args.int('line', 0)
	col := args.int('character', 0)
	vls := find_vls_binary() or { return error_json('vls not found on PATH') }
	run := run_vls_command(ws, vls, ['hover', path, line.str(), col.str()])
	if run.exit_code != 0 {
		return error_json('vls hover failed: ${run.output}')
	}
	return run.output
}

fn spec_vls_definition() ToolSpec {
	return read_only_spec('v_vls_definition',
		'Go to definition at a position using VLS.',
		input_schema(['path', 'line', 'character'], {
			'path':      SchemaProperty{
				kind:        'string'
				description: 'The .v file.'
			}
			'line':      SchemaProperty{
				kind:        'integer'
				description: 'Zero-based line number.'
			}
			'character': SchemaProperty{
				kind:        'integer'
				description: 'Zero-based character offset.'
			}
		}), tool_vls_definition)
}

fn tool_vls_definition(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	line := args.int('line', 0)
	col := args.int('character', 0)
	vls := find_vls_binary() or { return error_json('vls not found on PATH') }
	run := run_vls_command(ws, vls, ['definition', path, line.str(), col.str()])
	if run.exit_code != 0 {
		return error_json('vls definition failed: ${run.output}')
	}
	return run.output
}

fn spec_vls_references() ToolSpec {
	return read_only_spec('v_vls_references',
		'Find references at a position using VLS.',
		input_schema(['path', 'line', 'character'], {
			'path':      SchemaProperty{
				kind:        'string'
				description: 'The .v file.'
			}
			'line':      SchemaProperty{
				kind:        'integer'
				description: 'Zero-based line number.'
			}
			'character': SchemaProperty{
				kind:        'integer'
				description: 'Zero-based character offset.'
			}
		}), tool_vls_references)
}

fn tool_vls_references(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	line := args.int('line', 0)
	col := args.int('character', 0)
	vls := find_vls_binary() or { return error_json('vls not found on PATH') }
	run := run_vls_command(ws, vls, ['references', path, line.str(), col.str()])
	if run.exit_code != 0 {
		return error_json('vls references failed: ${run.output}')
	}
	return run.output
}

fn spec_vls_rename() ToolSpec {
	return read_only_spec('v_vls_rename',
		'Return a rename plan (WorkspaceEdit JSON) for a symbol using VLS. Read-only: no file is modified. Apply the returned edits with v_edit_replace, or review them first.',
		input_schema(['path', 'line', 'character', 'newName'], {
			'path':      SchemaProperty{
				kind:        'string'
				description: 'The .v file.'
			}
			'line':      SchemaProperty{
				kind:        'integer'
				description: 'Zero-based line number.'
			}
			'character': SchemaProperty{
				kind:        'integer'
				description: 'Zero-based character offset.'
			}
			'newName':   SchemaProperty{
				kind:        'string'
				description: 'The new name.'
			}
		}), tool_vls_rename)
}

fn tool_vls_rename(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	line := args.int('line', 0)
	col := args.int('character', 0)
	new_name := args.text('newName', '')
	if new_name == '' {
		return error_json('missing newName')
	}
	vls := find_vls_binary() or { return error_json('vls not found on PATH') }
	// The `vls rename` CLI prints a WorkspaceEdit; it does not modify files.
	// This tool returns that plan unchanged so the caller can review it and
	// apply it with the editing tools.
	run := run_vls_command(ws, vls, ['rename', path, line.str(), col.str(), new_name])
	if run.exit_code != 0 {
		return error_json('vls rename failed: ${run.output}')
	}
	return run.output
}

fn spec_vls_symbols() ToolSpec {
	return read_only_spec('v_vls_symbols',
		'List document symbols in a V source file using VLS.',
		input_schema(['path'], {
			'path': SchemaProperty{
				kind:        'string'
				description: 'The .v file.'
			}
		}), tool_vls_symbols)
}

fn tool_vls_symbols(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	vls := find_vls_binary() or { return error_json('vls not found on PATH') }
	run := run_vls_command(ws, vls, ['symbols', path])
	if run.exit_code != 0 {
		return error_json('vls symbols failed: ${run.output}')
	}
	return run.output
}

fn spec_vls_completion() ToolSpec {
	return read_only_spec('v_vls_completion',
		'Completion candidates at a position using VLS.',
		input_schema(['path', 'line', 'character'], {
			'path':      SchemaProperty{
				kind:        'string'
				description: 'The .v file.'
			}
			'line':      SchemaProperty{
				kind:        'integer'
				description: 'Zero-based line number.'
			}
			'character': SchemaProperty{
				kind:        'integer'
				description: 'Zero-based character offset.'
			}
		}), tool_vls_completion)
}

fn tool_vls_completion(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	line := args.int('line', 0)
	col := args.int('character', 0)
	vls := find_vls_binary() or { return error_json('vls not found on PATH') }
	run := run_vls_command(ws, vls, ['completion', path, line.str(), col.str()])
	if run.exit_code != 0 {
		return error_json('vls completion failed: ${run.output}')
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

fn find_vls_binary() ?string {
	p := os.getenv('VLS_PATH')
	if p != '' && os.exists(p) {
		return p
	}
	// Search PATH.
	for dir in os.getenv('PATH').split(os.path_delimiter) {
		candidate := os.join_path(dir, 'vls')
		if os.exists(candidate) {
			return candidate
		}
		candidate_exe := os.join_path(dir, 'vls.exe')
		if os.exists(candidate_exe) {
			return candidate_exe
		}
	}
	return none
}
