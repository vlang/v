// Tools that ask the verifier: can these contracts and arithmetic be proved.
//
// `v verify` runs the compiler and an external SMT solver, so this is a slow
// tool like `v_check`, and it is read-only: it proves obligations about the
// project without editing it.
module main

import v.astjson
import json2
import os

// spec_verify declares `v_verify`.
fn spec_verify() ToolSpec {
	return read_only_spec('v_verify',
		'Prove V contracts (`requires`/`ensures`), assertions and scalar arithmetic
safety with an SMT solver, and report the verifier result. Needs Z3 or cvc5.',
		input_schema(['path'], {
			'path':            SchemaProperty{
				kind:        'string'
				description: 'The .v file or directory to verify.'
			}
			'only':            SchemaProperty{
				kind:        'string'
				description: 'Select one function by exact name, including its proof dependencies.'
			}
			'equivalent':      SchemaProperty{
				kind:        'string'
				description: 'Compare the selected function with a named scalar reference.'
			}
			'against':         SchemaProperty{
				kind:        'string'
				description: 'Compare the selected scalar function with the same name in a previous workspace file.'
			}
			'infer_contracts': SchemaProperty{
				kind:        'boolean'
				description: 'Preview contract edits for the selected scalar function in a structured report.'
			}
			'require':         SchemaProperty{
				kind:        'string'
				description: 'Comma-separated verification guarantees, such as no_io,no_alloc.'
			}
			'agent':           SchemaProperty{
				kind:        'boolean'
				description: 'Return the structured verification report with unresolved goals.'
			}
			'solver_kind':     SchemaProperty{
				kind:        'string'
				description: '`z3` (default) or `cvc5`.'
			}
			'resource_limit':  SchemaProperty{
				kind:        'integer'
				description: 'Deterministic solver work budget per query.'
			}
			'timeout_ms':      SchemaProperty{
				kind:        'integer'
				description: 'Emergency wall-clock watchdog per solver call.'
			}
			'allow_skips':     SchemaProperty{
				kind:        'boolean'
				description: 'Succeed on a checked subset; skips stay visible.'
			}
		}), tool_verify)
}

// tool_verify answers `v_verify`.
fn tool_verify(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	mut compiler_args := ['verify']
	for name in ['only', 'equivalent'] {
		if !args.has(name) { continue }
		only := args.required_str(name) or { return error_json(err.msg()) }
		if only.starts_with('-') || only.contains('\x00') {
			return error_json('invalid function name')
		}
		compiler_args << ['--${name}', only]
	}
	if args.has('against') {
		old := ws.resolve_arg(args, 'against') or { return error_json(err.msg()) }
		if !os.is_file(old) { return error_json('against must name a workspace file') }
		compiler_args << ['--against', old]
	}
	if args.has('require') {
		policies := args.required_str('require') or { return error_json(err.msg()) }
		if !policies.bytes().all(it.is_letter() || it in [`_`, `,`]) {
			return error_json('invalid verification requirements')
		}
		compiler_args << ['--require', policies]
	}
	infer := args.boolean('infer_contracts', false)
	if infer { compiler_args << '--infer-contracts' }
	agent := args.boolean('agent', false) || infer
	if agent { compiler_args << '--agent' }
	solver_kind := args.text('solver_kind', '')
	if args.has('solver') {
		return error_json('solver executables must be configured on the server')
	}
	if solver_kind != '' {
		if solver_kind !in ['z3', 'cvc5'] {
			return error_json('solver_kind must be z3 or cvc5')
		}
		compiler_args << ['--solver-kind', solver_kind]
	}
	if args.has('resource_limit') {
		compiler_args << ['--resource-limit', args.int('resource_limit', 0).str()]
	}
	if args.has('timeout_ms') {
		compiler_args << ['--timeout-ms', args.int('timeout_ms', 0).str()]
	}
	if args.boolean('allow_skips', false) {
		compiler_args << '--allow-skips'
	}
	compiler_args << path
	run := run_compiler(ws, compiler_args)
	if agent && run.started() {
		return verify_agent_json(ws, path, run)
	}
	return verify_json(ws, path, run)
}

fn verify_agent_json(ws &Workspace, path string, run CompilerRun) string {
	// The tool launcher merges stderr, including first-build warnings, into stdout.
	payload := run.output.trim_space().all_after_last('\n')
	report := json2.decode[map[string]json2.Any](payload) or { return verify_json(ws, path, run) }
	agent := report['agent'] or { return verify_json(ws, path, run) }
	code := report['exit_code'] or { return verify_json(ws, path, run) }
	skipped := report['skipped'] or { return verify_json(ws, path, run) }
	if !agent.bool() || code.int() != run.exit_code {
		return verify_json(ws, path, run)
	}
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('path')
	w.string(ws.relative(path))
	w.key('command')
	w.string(run.command)
	w.key('started')
	w.boolean(true)
	w.key('exit_code')
	w.number(run.exit_code)
	w.key('result')
	w.string(if run.exit_code == 0 && skipped.int() > 0 {
		'partial'
	} else {
		verify_result(run.exit_code)
	})
	w.key_raw('report', payload)
	w.end_object()
	return w.str()
}

// verify_result names the meaning of a `v verify` exit code.
//
// The code is the authoritative answer: 0 is a completed proof, 1 an unproved obligation,
// 2 invalid input or a solver error, and 3 incomplete coverage.
fn verify_result(exit_code int) string {
	return match exit_code {
		0 { 'proved' }
		1 { 'unproved' }
		2 { 'invalid' }
		3 { 'incomplete' }
		else { 'error' }
	}
}

// VerifySummary is the verifier's final count line.
struct VerifySummary {
	proved    int
	disproved int
	unknown   int
	checked   int
	skipped   int
	cached    int
}

// parse_verify_summary reads the last summary line, if the verifier printed one.
//
// The line looks like:
// `4 proved, 0 disproved, 0 unknown; 1 functions checked; 0 skipped; 0 cached`.
// A run that failed before checking anything prints no summary, so absence is
// reported as none rather than as zeroes.
fn parse_verify_summary(output string) ?VerifySummary {
	lines := output.split_into_lines()
	for i := lines.len - 1; i >= 0; i-- {
		line := lines[i].trim_space()
		if line.starts_with('0 functions checked from the selection; ')
			&& line.ends_with('; verification is incomplete') {
			return VerifySummary{
				skipped: summary_count(line, 'skipped') or { return none }
			}
		}
		if !line.contains(' proved, ') || !line.contains(' functions checked; ') {
			continue
		}
		proved := summary_count(line, 'proved') or { return none }
		disproved := summary_count(line, 'disproved') or { return none }
		unknown := summary_count(line, 'unknown') or { return none }
		checked := summary_count(line, 'functions checked') or { return none }
		skipped := summary_count(line, 'skipped') or { return none }
		cached := summary_count(line, 'cached') or { return none }
		return VerifySummary{
			proved:    proved
			disproved: disproved
			unknown:   unknown
			checked:   checked
			skipped:   skipped
			cached:    cached
		}
	}
	return none
}

// summary_count reads the number in front of `label` in one summary line.
fn summary_count(line string, label string) ?int {
	for part in line.replace(';', ',').split(',') {
		item := part.trim_space()
		suffix := ' ${label}'
		if item.ends_with(suffix) {
			count := item.all_before_last(suffix).trim_space()
			if count == '' || !count.bytes().all(it.is_digit()) {
				return none
			}
			return count.int()
		}
	}
	return none
}

// verify_json renders the outcome of one verification run.
fn verify_json(ws &Workspace, path string, run CompilerRun) string {
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('path')
	w.string(ws.relative(path))
	w.key('command')
	w.string(run.command)
	if !run.started() {
		// The compiler never ran, so there is no exit code to interpret. Say so
		// instead of reporting a result that no verifier produced.
		w.key('started')
		w.boolean(false)
		w.key('error')
		w.string('the compiler could not be started: ${run.launch_error}')
		w.end_object()
		return w.str()
	}
	w.key('started')
	w.boolean(true)
	w.key('exit_code')
	w.number(run.exit_code)
	w.key('result')
	w.string(verify_result(run.exit_code))
	if summary := parse_verify_summary(run.output) {
		w.key('proved')
		w.number(summary.proved)
		w.key('disproved')
		w.number(summary.disproved)
		w.key('unknown')
		w.number(summary.unknown)
		w.key('functions_checked')
		w.number(summary.checked)
		w.key('skipped')
		w.number(summary.skipped)
		w.key('cached')
		w.number(summary.cached)
	}
	w.key('output')
	w.string(trim_output(run.output, run_output_limit))
	w.end_object()
	return w.str()
}
