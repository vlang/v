module eval

import v.parser

fn comptime_errdefer_eval(source string) !Value {
	mut runner := create()
	mut p := parser.Parser.new(&runner.prefs)
	a := p.parse_text('errdefer_eval_test.v', source)
	defer { a.free_parents() }
	assert p.diagnostics.len == 0, p.diagnostics.str()
	runner.prepare_comptime(a)!
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			return runner.evaluate_comptime(a.child(&node, 0), 'main', 'errdefer_eval_test.v', 0)
		}
	}
	return error('test has no answer constant')
}

fn test_comptime_errdefer_skipped_on_success() {
	value := comptime_errdefer_eval('
fn ok() !int {
	defer {}
	errdefer { panic("errdefer ran") }
	return 7
}
const answer = ok() or { 0 }
')!
	assert value == Value(i64(7))
}

fn test_comptime_errdefer_runs_on_error_in_lifo_order() {
	comptime_errdefer_eval('
fn fail() !int {
	defer { panic("defer ran") }
	errdefer { panic("errdefer ran") }
	return error("boom")
}
const answer = fail() or { 0 }
') or {
		assert err.msg().starts_with('errdefer ran'), err.msg()
		return
	}
	assert false, 'errdefer must run on an error return'
}

fn test_comptime_errdefer_skipped_on_option_propagation() {
	// `?` propagation of `none` is absence, not failure: errdefers must not
	// run, and the `none` exit reaches the `or` fallback normally.
	value := comptime_errdefer_eval('
fn inner() ?int { return none }
fn outer() ?int {
	errdefer { panic("errdefer ran") }
	return inner()?
}
const answer = outer() or { 0 }
')!
	assert value == Value(i64(0))
}
