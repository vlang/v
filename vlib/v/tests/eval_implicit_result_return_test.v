module main

import v.eval

fn test_eval_implicit_void_result_returns_success() {
	mut e := eval.create()
	e.run_text('
fn success() ! {}
fn nested() ! { success()! }
fn explicit() ! { return }
fn failure() ! { return error("expected") }
fn main() {
	success() or { panic(err) }
	nested() or { panic(err) }
	explicit() or { panic(err) }
	callback := fn () ! { success()! }
	callback() or { panic(err) }
	mut failed := false
	failure() or { failed = true; assert err.msg() == "expected" }
	assert failed
}
') or { panic(err) }
}
