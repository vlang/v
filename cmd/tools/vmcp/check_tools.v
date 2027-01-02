// Tools that ask the compiler itself: does this compile, and do these tests pass.
//
// These are the only tools that must start a compiler. Everything else works on
// the AST alone, so a session that only inspects code never pays for a build.
module main

import os
import v.astjson

// spec_check declares `v_check`.
fn spec_check() ToolSpec {
	return read_only_spec('v_check',
		'Type-check V code and return diagnostics as records with file, span,
kind, message and details. Compiles nothing and writes nothing.',
		input_schema(['path'], {
			'path':            SchemaProperty{
				kind:        'string'
				description: 'The .v file or directory to check.'
			}
			'flags':           SchemaProperty{
				kind:        'array'
				description: 'Extra\ncompiler flags, for example `["-stats"]`.'
			}
			'max_diagnostics': SchemaProperty{
				kind:        'integer'
				description: 'Limit (100); counts stay totals.'
			}
		}), tool_check)
}

// tool_check answers `v_check`.
fn tool_check(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	// Flags go before the subcommand, as `v` documents, and are handed over raw
	// because `run_compiler` owns the quoting.
	mut compiler_args := args.list('flags')
	compiler_args << ['-json-errors', '-check', path]
	run := run_compiler_agent(ws, compiler_args)
	items, unclaimed := read_check_output(run.output)
	return check_json(ws, path, run, items, unclaimed, args.int('max_diagnostics', max_diagnostics_default))
}

// CheckExtras holds what only some of the tools that share `check_json` report.
@[params]
struct CheckExtras {
	// passed_from_cache counts the test files that were not run again. It is
	// none when the call did not ask for the verdict cache.
	passed_from_cache ?int
}

// check_json renders the outcome of a check. `unclaimed` is compiler output that
// no diagnostic accounts for; the response carries it as `output` when it is not
// empty.
fn check_json(ws &Workspace, path string, run CompilerRun, items []Diagnostic, unclaimed string, max_diagnostics int, extras CheckExtras) string {
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('path')
	w.string(ws.relative(path))
	w.key('command')
	w.string(run.command)
	if !run.started() {
		// The compiler never ran, so there is no result to report and no exit code
		// to read. Saying so is the whole answer; an `error_count` of zero here
		// would look like a clean check.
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
	if count := extras.passed_from_cache {
		w.key('passed_from_cache')
		w.number(count)
	}
	w.key('error_count')
	w.number(count_errors(items))
	w.key('warning_count')
	w.number(count_by_kind(items, 'warning'))
	kept, omitted := page_diagnostics(items, max_diagnostics)
	w.key_raw('diagnostics', diagnostics_json(kept))
	w.key('diagnostics_omitted')
	w.number(omitted)
	if omitted > 0 {
		w.key('hint')
		w.string('Only the first ${kept.len} diagnostics are shown; narrow the path or raise `max_diagnostics`.')
	}
	if unclaimed.trim_space() != '' {
		// Output that is not a diagnostic, like a crash or a message about the
		// project as a whole, is worth showing raw.
		w.key('output')
		w.string(trim_output(unclaimed, 60))
	}
	w.end_object()
	return w.str()
}

// count_by_kind returns how many diagnostics carry `kind`.
fn count_by_kind(items []Diagnostic, kind string) int {
	mut n := 0
	for item in items {
		if item.kind == kind {
			n++
		}
	}
	return n
}

// spec_test_run declares `v_test_run`.
fn spec_test_run() ToolSpec {
	return read_only_spec('v_test_run',
		'Run V tests of a file or directory and report passes and failures. Supports
`--changed`, `--cache`, `--cache-refresh` and `-seed`.',
		input_schema([], {
			'path':            SchemaProperty{
				kind:        'string'
				description: 'Test file or directory; defaults to the project root.'
			}
			'only':            SchemaProperty{
				kind:        'string'
				description: 'Comma-separated path fragments, as VTEST_ONLY does.'
			}
			'changed':         SchemaProperty{
				kind:        'string'
				description: 'Git ref for `--changed`; empty uses HEAD.'
			}
			'cache':           SchemaProperty{
				kind:        'boolean'
				description: 'Reuse passing verdicts (`--cache`). Only changed V sources rerun a test.'
			}
			'cache_refresh':   SchemaProperty{
				kind:        'boolean'
				description: 'Clear matching verdicts first. Use after rebuilding the compiler.'
			}
			'cache_dir':       SchemaProperty{
				kind:        'string'
				description: 'Workspace directory for verdicts; not with `--read-only`.'
			}
			'salt':            SchemaProperty{
				kind:        'string'
				description: 'VTEST_CACHE_SALT; change it with data files and other inputs.'
			}
			'seed':            SchemaProperty{
				kind:        'string'
				description: 'Test seed (`-seed`): a u64 fixes it; `random` or `0` draws one.'
			}
			'silent':          SchemaProperty{
				kind:        'boolean'
				description: 'Hide passing tests. Defaults to\ntrue.'
			}
			'flags':           SchemaProperty{
				kind:        'array'
				description: 'Extra\ncompiler flags.'
			}
			'max_diagnostics': SchemaProperty{
				kind:        'integer'
				description: 'Limit (100); counts stay totals.'
			}
		}), tool_test_run)
}

// test_run_arguments builds the `v` argument list for `v_test_run`. Compiler
// flags go before `test`; `-seed` and the other runner flags follow it.
fn test_run_arguments(flags []string, path string, has_changed bool,
	changed string, cache bool, cache_refresh bool, cache_dir string, seed string) []string {
	mut argv := flags.clone()
	argv << ['-silent', 'test']
	if seed != '' {
		argv << ['-seed', seed]
	}
	if has_changed {
		argv << if changed == '' { '--changed' } else { '--changed=${changed}' }
	}
	if cache_dir != '' {
		argv << '--cache=${cache_dir}'
	} else if cache || cache_refresh {
		argv << '--cache'
	}
	if cache_refresh {
		argv << '--cache-refresh'
	}
	argv << path
	return argv
}

// resolve_cache_dir returns the absolute verdict directory for `cache_dir`, or
// an empty string when it is not given.
//
// The directory is confined to the workspace like every other path. That puts
// it inside the project, where a read-only server must not write, so there only
// the user cache directory remains.
fn resolve_cache_dir(ws &Workspace, cache_dir string) !string {
	if cache_dir == '' {
		return ''
	}
	if ws.read_only {
		return error('`cache_dir` writes into the workspace, which is read-only; pass `cache: true` to use the user cache directory')
	}
	return ws.resolve(cache_dir)
}

// cached_test_files reads how many test files the runner passed from its cache.
// It reports that before it starts a session; whatever follows the session
// header can be the output of a test.
fn cached_test_files(output string) int {
	for line in output.split_into_lines() {
		if line.starts_with('---- Testing...') {
			break
		}
		if line.starts_with('cache: ') && line.ends_with(' test file(s) passed from cache') {
			return line.all_after('cache: ').int()
		}
	}
	return 0
}

// tool_test_run answers `v_test_run`.
fn tool_test_run(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_or_root(args.text('path', '')) or { return error_json(err.msg()) }
	cache := args.boolean('cache', false)
	cache_refresh := args.boolean('cache_refresh', false)
	cache_dir := resolve_cache_dir(ws, args.text('cache_dir', '')) or {
		return error_json(err.msg())
	}
	compiler_args := test_run_arguments(args.list('flags'), path, args.has('changed'),
		args.text('changed', ''), cache, cache_refresh, cache_dir, args.text('seed', ''))
	// `VTEST_ONLY` and `VTEST_CACHE_SALT` are read by the test runner itself, so
	// they have to reach the child through the environment.
	//
	// Previous values are put back rather than merely cleared: this server is a
	// long-lived process, and a filter or salt left behind by one `v_test_run`
	// would silently affect every later one.
	only := args.text('only', '')
	saved_only := os.getenv_opt('VTEST_ONLY') or { '' }
	os.setenv('VTEST_ONLY', only, true)
	has_salt := args.has('salt')
	saved_salt := os.getenv_opt('VTEST_CACHE_SALT') or { '' }
	if has_salt {
		os.setenv('VTEST_CACHE_SALT', args.text('salt', ''), true)
	}
	run := run_compiler_agent(ws, compiler_args)
	if saved_only == '' {
		os.unsetenv('VTEST_ONLY')
	} else {
		os.setenv('VTEST_ONLY', saved_only, true)
	}
	if has_salt {
		if saved_salt == '' {
			os.unsetenv('VTEST_CACHE_SALT')
		} else {
			os.setenv('VTEST_CACHE_SALT', saved_salt, true)
		}
	}
	items := parse_diagnostics(run.output)
	// The test runner prints a report of its own, so its output is only shown
	// when no diagnostic explains a failure.
	unclaimed := if items.len == 0 && run.exit_code != 0 { run.output } else { '' }
	passed_from_cache := if cache || cache_refresh || cache_dir != '' {
		?int(cached_test_files(run.output))
	} else {
		?int(none)
	}
	return check_json(ws, path, run, items, unclaimed, args.int('max_diagnostics',
		max_diagnostics_default),
		passed_from_cache: passed_from_cache
	)
}
