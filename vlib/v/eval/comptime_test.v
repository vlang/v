module eval

import v.flat
import v.parser
import v.pref

fn comptime_value(source string, budget u64) !Value {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('comptime_test.v', source)
	e.prepare_comptime(a)!
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			return e.evaluate_comptime(a.child(&node, 0), 'main', 'comptime_test.v', budget)
		}
	}
	return error('test has no answer constant')
}

fn test_comptime_runs_functions_recursion_loops_and_mutation_without_main() {
	value := comptime_value('
fn fib(n int) int {
	if n < 2 { return n }
	return fib(n - 1) + fib(n - 2)
}
fn calculate() int {
	mut numbers := []int{}
	for i in 0 .. 8 { numbers << fib(i) }
	mut total := 0
	for n in numbers { total += n }
	return total
}
const answer = calculate()
', 0)!
	assert value is i64
	assert value == 33
}

fn test_comptime_skips_runtime_initializers_and_main() {
	value := comptime_value('
__global runtime_value = fail()
fn fail() int { panic("runtime code ran") }
fn init() { panic("init ran") }
fn main() { panic("main ran") }
const answer = 42
', 0)!
	assert value == Value(i64(42))
}

fn test_comptime_rejects_runtime_globals_and_caller_locals() {
	for source in [
		'__global runtime_value int\nconst answer = runtime_value',
		'__global runtime_value int\nfn change() int { runtime_value = 1; return 2 }\nconst answer = change()',
		'fn inner() int { return caller_value }\nfn outer() int { caller_value := 4; return inner() }\nconst answer = outer()',
	] {
		comptime_value(source, 0) or {
			assert err.msg().contains('runtime global') || err.msg().contains('unknown variable `caller_value`'), err.msg()
			continue
		}
		assert false, 'runtime storage was accepted'
	}
}

fn test_comptime_rejects_host_effects_without_executing_them() {
	comptime_value('import os\nconst answer = os.execute("never execute this")', 0) or {
		assert err.msg().contains('host operation `os.execute`'), err.msg()
		return
	}
	assert false
}

fn test_comptime_budget_stops_empty_infinite_loop() {
	comptime_value('fn loop() int { for {} return 1 }\nconst answer = loop()', 40) or {
		assert err.msg().contains('exceeded 40 steps'), err.msg()
		return
	}
	assert false
}

fn test_comptime_depth_stops_unbounded_recursion() {
	comptime_value('fn recurse() int { return recurse() }\nconst answer = recurse()', 100_000) or {
		assert err.msg().contains('call depth exceeded 64'), err.msg()
		return
	}
	assert false
}

fn test_comptime_reports_constant_dependency_error_and_cycle() {
	for source in [
		'fn fail() int { panic("dependency failed") }\nconst dependency = fail()\nconst answer = dependency',
		'const first = second\nconst second = first\nconst answer = first',
	] {
		comptime_value(source, 0) or {
			assert err.msg().contains('dependency failed') || err.msg().contains('cyclic compile-time constant dependency'), err.msg()
			continue
		}
		assert false
	}
}

fn test_comptime_integer_width_casts_and_unsigned_literals() {
	for source, expected in {
		'const answer = u8(257)':                                          i64(1)
		'const answer = i8(255)':                                          i64(-1)
		'const answer = u16(65537)':                                       i64(1)
		'const answer = u32(4294967297)':                                  i64(1)
		'const answer = u64(18446744073709551615)':                        i64(-1)
		'fn narrow(x u8) u8 { return x }\nconst answer = narrow(u8(257))': i64(1)
	} {
		value := comptime_value(source, 0)!
		assert value == Value(expected), source
	}
}

fn test_comptime_division_by_zero_is_a_diagnostic() {
	comptime_value('fn divide(x int) int { return 10 / x }\nconst answer = divide(0)', 0) or {
		assert err.msg().contains('division by zero'), err.msg()
		return
	}
	assert false
}

fn test_comptime_call_attribute_lookup_does_not_execute_arguments() {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('marked.v', '@[comptime]\nfn marked(x int) int { return x }\nconst answer = marked(panic("not called"))')
	e.prepare_comptime(a)!
	mut target := flat.empty_node
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			target = a.child(&node, 0)
		}
	}
	assert e.is_comptime_call(target, 'main', 'marked.v')
}

fn test_comptime_call_attribute_lookup_resolves_receivers_without_execution() {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('marked.v', '
struct Thing {}
@[comptime]
fn (value Thing) marked(n int) u64 { return u64(n) }
fn (value Thing) ordinary() int { return 3 }
fn make() Thing { panic("receiver must not execute during lookup") }
const receiver = Thing{}
const literal_call = Thing{}.marked(panic("argument must not execute"))
const function_call = make().marked(1)
const constant_call = receiver.marked(2)
const ordinary_call = Thing{}.ordinary()
')
	e.prepare_comptime(a)!
	mut found := 0
	for node in a.nodes {
		if node.kind != .const_field || !node.value.ends_with('_call') { continue }
		marked := e.is_comptime_call(a.child(&node, 0), 'main', 'marked.v')
		assert marked == (node.value != 'ordinary_call'), node.value
		if node.value == 'constant_call' {
			assert e.evaluate_comptime(a.child(&node, 0), 'main', 'marked.v', 0)! == Value(i64(2))
			assert e.comptime_result_type == flat.source_type_u64
		}
		found++
	}
	assert found == 4
}

fn test_comptime_generic_calls_bind_parameters_return_types_and_sizeof() {
	for source, expected in {
		'fn identity[T](x T) T { return x }\nconst answer = identity[int](41)':                                                  i64(41)
		'fn last[T](a []T) T { return a[a.len - 1] }\nconst answer = last[int]([2, 3, 5])':                                      i64(5)
		'fn width[T]() int { return sizeof(T) }\nconst answer = width[u16]()':                                                   i64(2)
		'fn nested[T](x T) T { return identity[T](x) }\nfn identity[U](x U) U { return x }\nconst answer = nested[u8](u8(257))': i64(1)
		'fn choose[T](x T) int { $if T is int { return int(x) } $else { return 9 } }\nconst answer = choose[int](41)':           i64(41)
		'fn choose[T](x T) int { $if T is int { return int(x) } $else { return 9 } }\nconst answer = choose[string]("hello")':   i64(9)
		'fn choose[T](x T) int { $if T is u8 { return 8 } $else { return 64 } }\nconst answer = choose(u8(1))':                  i64(8)
	} {
		value := comptime_value(source, 0)!
		assert value == Value(expected), source
	}
}

fn test_comptime_target_layout_uses_target_pointer_width() {
	for arch, expected in {
		'x86':   i64(4)
		'arm64': i64(8)
	} {
		mut e := create()
		e.prefs.target = pref.target_from('linux', arch)!
		mut p := parser.Parser.new(&e.prefs)
		a := p.parse_text('comptime_test.v', 'fn width() int { return sizeof(voidptr) }\nconst answer = width()')
		e.prepare_comptime(a)!
		for node in a.nodes {
			if node.kind == .const_field && node.value == 'answer' {
				value := e.evaluate_comptime(a.child(&node, 0), 'main', 'comptime_test.v', 0)!
				assert value == Value(expected), arch
			}
		}
	}
}

fn test_comptime_single_precision_intermediate_arithmetic_rounds() {
	value := comptime_value('fn rounded(a f32) f32 { return (a + 1.0) - a }\nconst answer = rounded(16777216.0)', 0)!
	assert value == Value(f64(0))
}

fn test_comptime_fixed_array_literals_and_result_errors() {
	value := comptime_value('fn fixed() [2]u64 { return [u64(0xffffffffffffffff), 7]! }\nconst answer = fixed()', 0)!
	assert value is ArrayValue
	assert value.values == [Value(i64(-1)), Value(i64(7))]
	for source, expected in {
		'fn fallible() !int { return error("expected") }\nconst answer = fallible() or { 9 }':                        i64(9)
		'fn fallible() !int { return error_with_code("expected", 17) }\nconst answer = fallible() or { err.code() }': i64(17)
	} {
		result := comptime_value(source, 0)!
		assert result == Value(expected), source
	}
}

fn test_comptime_runtime_bindings_shadow_same_named_constants() {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('comptime_test.v', 'const value = 100\nconst answer = value + 1')
	e.prepare_comptime(a)!
	e.comptime_runtime_bindings = ['value']
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			e.evaluate_comptime(a.child(&node, 0), 'main', 'comptime_test.v', 0) or {
				assert err.msg().contains('runtime binding `value`'), err.msg()
				return
			}
		}
	}
	assert false
}

fn test_comptime_preserves_integer_precision_and_prefix_width() {
	for source in [
		'const answer = i64(9007199254740993) > i64(9007199254740992)',
		'const answer = i64(9007199254740992) < i64(9007199254740993)',
		'const answer = i64(-9007199254740993) < i64(-9007199254740992)',
		'const answer = (~u8(1)) == u8(254)',
		'const answer = (~u32(0)) == u32(0xffffffff)',
		'const answer = {"a": 1, "b": 2} == {"b": 2, "a": 1}',
	] {
		assert comptime_value(source, 0)! == Value(true), source
	}
	assert comptime_value('const answer = f64(u64(0xffffffffffffffff))', 0)! == Value(f64(u64(0xffffffffffffffff)))
	assert comptime_value('const answer = u64(f64(9223372036854775808.0))', 0)! == Value(i64(u64(1) << 63))
}

fn test_comptime_scalar_string_conversion_and_runes_match_runtime() {
	for source, expected in {
		'const answer = u64(0xffffffffffffffff).str()':                                             u64(0xffffffffffffffff).str()
		'fn show() string { n := u64(0xffffffffffffffff); return "\${n}" }\nconst answer = show()': u64(0xffffffffffffffff).str()
		'fn show() string { c := `é`; return "\${c}" }\nconst answer = show()':                     'é'
		'const answer = `界`.str()':                                                                '界'
		'const answer = f32(1.25).str()':                                                           f32(1.25).str()
	} {
		assert comptime_value(source, 0)! == Value(expected), source
	}
	assert comptime_value('const answer = `界`', 0)! == Value(i64(`界`))
	assert comptime_value('const answer = `\\x41`', 0)! == Value(i64(`A`))
}

fn test_comptime_slice_bounds_and_unsupported_formatting_are_diagnostics() {
	for source in [
		'fn read() []int { values := [1, 2]; return values[0..3] }\nconst answer = read()',
		'fn read() string { value := "abc"; return value[2..1] }\nconst answer = read()',
		'fn read() string { value := "abc"; return value[-1..2] }\nconst answer = read()',
	] {
		comptime_value(source, 0) or {
			assert err.msg().contains('slice out of bounds'), err.msg()
			continue
		}
		assert false, source
	}
	comptime_value('fn show() string { n := 10; return "\${n:04x}" }\nconst answer = show()', 0) or {
		assert err.msg().contains('formatted string interpolation is not supported'), err.msg()
		return
	}
	assert false
}

fn test_comptime_runtime_type_queries_do_not_read_runtime_values() {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('comptime_test.v', 'struct Record { field u64 }\nconst value = 100\nconst size = sizeof(value)\nconst name = typeof(value).name\nconst field_size = sizeof(record.field)')
	e.prepare_comptime(a)!
	e.comptime_runtime_bindings = ['value', 'record']
	e.comptime_runtime_types = {
		'value':  flat.source_type_string
		'record': flat.source_type_id('Record')
	}
	mut checked := 0
	for node in a.nodes {
		if node.kind != .const_field || node.value == 'value' { continue }
		value := e.evaluate_comptime(a.child(&node, 0), 'main', 'comptime_test.v', 0)!
		if node.value == 'size' {
			assert value == Value(i64(sizeof(string)))
		}
		if node.value == 'name' {
			assert value == Value('string')
		}
		if node.value == 'field_size' {
			assert value == Value(i64(8))
		}
		checked++
	}
	assert checked == 3
}
