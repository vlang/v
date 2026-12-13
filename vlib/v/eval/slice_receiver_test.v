module eval

fn test_eval_array_slice_method_receivers_evaluate_bounds_once() ! {
	mut e := create()
	e.run_text('
__global calls int
fn source() []string {
	calls += 100
	return ["a", "b", "c", "d"]
}
fn start() int { calls++; return 1 }
fn end() int { calls += 10; return 3 }
fn main() {
	println(source()[start()..end()].join("|"))
	println(calls)
	values := ["a", "b", "c", "d"]
	println(values[1..].join("|"))
	println(values[..2].join("|"))
	println(values[2..2].join("|"))
	println(values[1].starts_with("b"))
}
')!
	assert e.stdout() == 'b|c\n111\nb|c|d\na|b\n\ntrue\n'
}

fn test_eval_string_slice_method_receivers_evaluate_bounds_once() ! {
	mut e := create()
	e.run_text('
__global calls int
fn source() string { calls += 100; return "abcdef" }
fn start() int { calls++; return 1 }
fn end() int { calls += 10; return 4 }
fn main() {
	println(source()[start()..end()].starts_with("bc"))
	println(calls)
	value := "abcdef"
	println(value[2..].ends_with("ef"))
	println(value[..2].contains("ab"))
	println(value[3..3].str())
}
')!
	assert e.stdout() == 'true\n111\ntrue\ntrue\n\n'
}

fn test_eval_slice_receiver_bound_preserves_return_flow() ! {
	mut e := create()
	e.run_text('
fn missing() ?int { return none }
fn select_value() string {
	values := ["a", "b"]
	return values[missing() or { return "fallback" }..].join("|")
}
fn main() { println(select_value()) }
')!
	assert e.stdout() == 'fallback\n'
}
