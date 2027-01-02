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
		'const first = second + 1\nconst second = first + 1\nconst answer = first',
		'fn identity[T](value T) T { return value }\nconst first = identity(second)\nconst second = identity(first)\nconst answer = first',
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
		'const answer = u8(~u8(1)) == u8(254)',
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

fn test_comptime_slice_bounds_are_diagnostics() {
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
	assert comptime_value('fn show() string { n := 10; return "\${n:04x}" }\nconst answer = show()', 0)! == Value('000a')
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

fn test_comptime_unsigned_constant_and_unary_types_survive_early_inference() {
	for source in [
		'const high = u64(0x8000000000000000)\nconst answer = high > 1',
		'const high = u64(0x8000000000000000)\nconst copied = high\nconst answer = copied > 1',
		'fn identity[T](value T) T { return value }\nconst high = identity(u64(0x8000000000000000))\nconst answer = high > 1',
		'const answer = (~u64(0)) > 1',
	] {
		assert comptime_value(source, 0)! == Value(true), source
	}
	for source, expected in {
		'const high = u64(0x8000000000000000)\nconst answer = high / 2': i64(4611686018427387904)
		'const answer = (~u64(0)) / 3':                                  i64(6148914691236517205)
		'const high = ~u64(0)\nconst answer = high / 3':                 i64(6148914691236517205)
	} {
		assert comptime_value(source, 0)! == Value(expected), source
	}
}

fn test_comptime_enum_type_groups_preserve_enum_identity() {
	for source, expected in {
		'enum Kind { first second }\nfn classify[T](value T) int { $if T is $enum { return 1 } $else { return 0 } }\nconst answer = classify[Kind](Kind.first)':                            i64(1)
		'enum Kind { first second }\ntype Alias = Kind\nfn classify[T](value T) int { $if T is $enum { return 1 } $else { return 0 } }\nconst answer = classify[Alias](Alias(Kind.first))': i64(1)
		'enum Kind { first second }\nfn classify[T](value T) int { $if T is $int { return 1 } $else { return 0 } }\nconst answer = classify[Kind](Kind.first)':                             i64(0)
		'fn classify[T](value T) int { $if T is $enum { return 1 } $else { return 0 } }\nconst answer = classify[u8](u8(1))':                                                               i64(0)
	} {
		assert comptime_value(source, 0)! == Value(expected), source
	}
}

fn test_comptime_narrow_integer_arithmetic_wraps_in_its_own_type() {
	for source, expected in {
		'fn sum(a u8, b u8) int { return int(a + b) }\nconst answer = sum(250, 10)':                                                       i64(4)
		'fn sum(a u8, b u8) int { return int((a + b) / u8(2)) }\nconst answer = sum(250, 10)':                                             i64(2)
		'fn product(a u16, b u16) int { return int(a * b) }\nconst answer = product(300, 300)':                                            i64(24464)
		'fn sum(a i8, b i8) int { return int(a + b) }\nconst answer = sum(120, 10)':                                                       i64(-126)
		'fn sum(a u8, b u8) int { narrowed := a + b; return int(narrowed) }\nconst answer = sum(250, 10)':                                 i64(4)
		'fn sum(a u8, b u8) u8 { return a + b }\nconst answer = sum(250, 10)':                                                             i64(4)
		'fn identity(value u8) int { return int(value) }\nfn sum(a u8, b u8) int { return identity(a + b) }\nconst answer = sum(250, 10)': i64(4)
		'fn sum(a u8, b u8) int { mut narrowed := a; narrowed += b; return int(narrowed) }\nconst answer = sum(250, 10)':                  i64(4)
		'const narrowed = u8(250) + u8(10)\nconst answer = int(narrowed)':                                                                 i64(4)
		'fn invert(value u8) int { return int(~value) }\nconst answer = invert(1)':                                                        i64(254)
		'fn negate(value u8) int { return int(-value) }\nconst answer = negate(1)':                                                        i64(255)
		'fn invert(value u8) u8 { return ~value }\nconst answer = invert(1)':                                                              i64(254)
	} {
		assert comptime_value(source, 0)! == Value(expected), source
	}
	assert comptime_value('fn equal(a u8, b u8) bool { return (a + b) == u8(4) }\nconst answer = equal(250, 10)', 0)! == Value(true)
	assert comptime_value('fn equal(value u8) bool { return (~value) == u8(254) }\nconst answer = equal(1)', 0)! == Value(true)
	assert comptime_value('const answer = (u8(250) + u8(10)).str()', 0)! == Value('4')
}

fn test_comptime_rejects_compiler_dependent_empty_aggregate_layout() {
	for source in [
		'struct Empty {}\nconst answer = sizeof(Empty)',
		'struct Empty {}\nstruct Container { empty Empty; number u8 }\nconst answer = sizeof(Container)',
		'struct Empty {}\nconst answer = sizeof([2]Empty)',
	] {
		comptime_value(source, 0) or {
			assert err.msg().contains('empty aggregate layout depends on the target C compiler'), err.msg()
			continue
		}
		assert false, 'compiler-dependent layout was accepted: ${source}'
	}
}

fn test_comptime_mixed_width_integer_arithmetic_uses_checker_promotion() {
	for source in [
		'fn add(a u32, b u64) u64 { return a + b }\nconst answer = add(1, 0x100000000)',
		'fn add(a u64, b u32) u64 { return a + b }\nconst answer = add(0x100000000, 1)',
	] {
		assert comptime_value(source, 0)! == Value(i64(4294967297)), source
	}
}

fn test_comptime_mixed_sign_comparisons_preserve_each_operands_range() {
	for source, expected in {
		'fn compare(a i64, b u64) bool { return a < b }\nconst answer = compare(0, 0xffffffffffffffff)':   true
		'fn compare(a u64, b i64) bool { return a > b }\nconst answer = compare(0, -1)':                   true
		'fn compare(a i64, b u64) bool { return a == b }\nconst answer = compare(-1, 0xffffffffffffffff)': false
	} {
		assert comptime_value(source, 0)! == Value(expected), source
	}
}

fn test_comptime_shifts_convert_the_left_operand_and_guard_the_count() {
	for source, expected in {
		'fn shift(a i8, b i8) int { return int((a + b) >> 1) }\nconst answer = shift(120, 10)': i64(-63)
		'fn shift(a i8) int { return int((-a) >> 1) }\nconst answer = shift(-128)':             i64(-64)
		'fn shift(a i8) int { return int(a >>> 0) }\nconst answer = shift(-1)':                 i64(255)
		'fn shift(a u8, count int) u8 { return a << count }\nconst answer = shift(1, 8)':       i64(0)
		'fn shift(a u8, count int) u8 { return a << count }\nconst answer = shift(1, -1)':      i64(0)
	} {
		assert comptime_value(source, 0)! == Value(expected), source
	}
}

fn test_comptime_rejects_target_layout_in_portable_c_output() {
	mut e := create()
	e.prefs.output_cross_c = true
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('comptime_test.v', 'const answer = sizeof(voidptr)')
	e.prepare_comptime(a)!
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			e.evaluate_comptime(a.child(&node, 0), 'main', 'comptime_test.v', 0) or {
				assert err.msg().contains('target layout is not fixed for portable C output'), err.msg()
				return
			}
			assert false, 'portable output cannot assume a fixed target layout'
		}
	}
	assert false, 'missing answer constant'
}

fn test_comptime_index_or_and_if_guard_handle_bounds_and_element_types() {
	for source, expected in {
		'fn at(list []int, i int) int { return list[i] or { 7 } }\nconst answer = at([1, 2], 1)':                                                Value(i64(2))
		'fn at(list []int, i int) int { return list[i] or { 7 } }\nconst answer = at([1, 2], 5)':                                                Value(i64(7))
		'fn at(list []int, i int) int { return list[i] or { 7 } }\nconst answer = at([1, 2], -1)':                                               Value(i64(7))
		'fn at(list []int, i i64) int { return list[i] or { 7 } }\nconst answer = at([1, 2], i64(1) << 32)':                                     Value(i64(7))
		'fn at(list []int, i int) int { return list[i] or { 7 } }\nconst answer = at([]int{}, 0)':                                               Value(i64(7))
		'fn at(list []bool, i int) bool { return list[i] or { true } }\nconst answer = at([false, true], 0)':                                    Value(false)
		'fn at(list []bool, i int) bool { return list[i] or { true } }\nconst answer = at([false, true], 5)':                                    Value(true)
		'fn at(list []?int, i int) int { return list[i] or { 7 } }\nconst answer = at([?int(3), none], 0)':                                      Value(i64(3))
		'fn at(list []?int, i int) int { return list[i] or { 7 } }\nconst answer = at([?int(3), none], 1)':                                      Value(i64(7))
		'fn at(list []?int, i int) int { return list[i] or { 7 } }\nconst answer = at([?int(3), none], 5)':                                      Value(i64(7))
		'fn at(s string, i int) u8 { return s[i] or { `x` } }\nconst answer = at("abc", 1)':                                                     Value(i64(`b`))
		'fn at(s string, i int) u8 { return s[i] or { `x` } }\nconst answer = at("abc", 5)':                                                     Value(i64(`x`))
		'fn at(s string, i int) u8 { return s[i] or { `x` } }\nconst answer = at("abc", -1)':                                                    Value(i64(`x`))
		'fn at(s string, i int) u8 { return s[i] or { `x` } }\nconst answer = at("", 0)':                                                        Value(i64(`x`))
		'fn at(a [2]int, i int) int { return a[i] or { 9 } }\nconst answer = at([10, 20]!, 1)':                                                  Value(i64(20))
		'fn at(a [2]int, i int) int { return a[i] or { 9 } }\nconst answer = at([10, 20]!, 5)':                                                  Value(i64(9))
		'fn at(a [2]int, i int) int { return a[i] or { 9 } }\nconst answer = at([10, 20]!, -1)':                                                 Value(i64(9))
		'fn at(list []int, i int) int { x := list[i] or { return 99 }; return x + 1 }\nconst answer = at([10, 20], 0)':                          Value(i64(11))
		'fn at(list []int, i int) int { x := list[i] or { return 99 }; return x + 1 }\nconst answer = at([10, 20], 5)':                          Value(i64(99))
		'fn at(list []int, i int) int { err := 42; return list[i] or { err } }\nconst answer = at([1, 2], 5)':                                   Value(i64(42))
		'fn at(list []int, i int) int { if x := list[i] { return x } else { return 7 } }\nconst answer = at([1, 2], 1)':                         Value(i64(2))
		'fn at(list []int, i int) int { if x := list[i] { return x } else { return 7 } }\nconst answer = at([1, 2], 5)':                         Value(i64(7))
		'fn at(list []int, i int) int { if x := list[i] { return x } else { return 7 } }\nconst answer = at([1, 2], -1)':                        Value(i64(7))
		'fn at(list []int, i int) int { return if x := list[i] { x * 10 } else { 77 } }\nconst answer = at([1, 2], 5)':                          Value(i64(77))
		'fn at(list []bool, i int) int { if x := list[i] { return if x { 1 } else { 2 } } return 3 }\nconst answer = at([false, true], 0)':      Value(i64(2))
		'fn at(list []bool, i int) int { if x := list[i] { return if x { 1 } else { 2 } } return 3 }\nconst answer = at([false, true], 5)':      Value(i64(3))
		'fn at(s string, i int) int { if c := s[i] { return int(c) } else { return -1 } }\nconst answer = at("abc", 1)':                         Value(i64(`b`))
		'fn at(s string, i int) int { if c := s[i] { return int(c) } else { return -1 } }\nconst answer = at("abc", 5)':                         Value(i64(-1))
		'fn at(s string, i int) int { if c := s[i] { return int(c) } else { return -1 } }\nconst answer = at("abc", -1)':                        Value(i64(-1))
		'fn at(a [2]int, i int) int { if x := a[i] { return x } else { return 9 } }\nconst answer = at([10, 20]!, 0)':                           Value(i64(10))
		'fn at(a [2]int, i int) int { if x := a[i] { return x } else { return 9 } }\nconst answer = at([10, 20]!, 5)':                           Value(i64(9))
		'fn at(m map[string]?int, k string) int { return m[k] or { 7 } }\nconst answer = at({"a": ?int(3), "b": none}, "a")':                    Value(i64(3))
		'fn at(m map[string]?int, k string) int { return m[k] or { 7 } }\nconst answer = at({"a": ?int(3), "b": none}, "b")':                    Value(i64(7))
		'fn at(m map[string]?int, k string) int { return m[k] or { 7 } }\nconst answer = at({"a": ?int(3), "b": none}, "c")':                    Value(i64(7))
		'fn at(m map[string]?int, k string) int { if x := m[k] { return x } return 7 }\nconst answer = at({"a": ?int(3), "b": none}, "a")':      Value(i64(3))
		'fn at(m map[string]?int, k string) int { if x := m[k] { return x } return 7 }\nconst answer = at({"a": ?int(3), "b": none}, "b")':      Value(i64(7))
		'fn at(m map[string]?int, k string) int { if x := m[k] { return x } return 7 }\nconst answer = at({"a": ?int(3), "b": none}, "c")':      Value(i64(7))
		'fn at(list []int, i int) int { return list#[i] or { 7 } }\nconst answer = at([10, 20], -1)':                                            Value(i64(20))
		'fn at(list []int, i int) int { return list#[i] or { 7 } }\nconst answer = at([10, 20], -5)':                                            Value(i64(7))
		'fn at(s string, lo int, hi int) string { return s[lo..hi] or { "fallback" } }\nconst answer = at("abc", 1, 3)':                         Value('bc')
		'fn at(s string, lo int, hi int) string { return s[lo..hi] or { "fallback" } }\nconst answer = at("abc", 1, 5)':                         Value('fallback')
		'fn at(s string, lo int, hi int) string { return s[lo..hi] or { "fallback" } }\nconst answer = at("abc", 2, 1)':                         Value('fallback')
		'fn prop(list []int, i int) !int { x := list[i]!; return x + 1 }\nfn run(list []int, i int) int { return prop(list, i) or { -1 } }\nconst answer = run([10, 20], 5)': Value(i64(-1))
		'fn prop(m map[string]int, k string) !int { x := m[k]!; return x + 1 }\nfn run(m map[string]int, k string) string { prop(m, k) or { return err.msg() }; return "ok" }\nconst answer = run({"a": 1}, "z")': Value('map key does not exist')
	} {
		assert comptime_value(source, 0)! == expected, source
	}
}

fn test_comptime_unguarded_out_of_bounds_index_still_errors() {
	for source, expected in {
		'fn at(list []int, i int) int { return list[i] }\nconst answer = at([1, 2], 5)':                         'array index out of bounds'
		'fn at(list []int, i int) int { return list[i] }\nconst answer = at([1, 2], -1)':                        'array index out of bounds'
		'fn at(list []int, i i64) int { return list[i] }\nconst answer = at([1, 2], i64(1) << 32)':              'array index out of bounds'
		'fn at(a [2]int, i int) int { return a[i] }\nconst answer = at([1, 2]!, 5)':                             'array index out of bounds'
		'fn at(s string, i int) u8 { return s[i] }\nconst answer = at("abc", 5)':                                'string index out of bounds'
		'fn at(s string, i int) u8 { return s[i] }\nconst answer = at("abc", -1)':                               'string index out of bounds'
		'fn at(m [][]int, i int, j int) int { return m[i][j] or { 7 } }\nconst answer = at([[1, 2]], 5, 0)':     'array index out of bounds'
	} {
		comptime_value(source, 0) or {
			assert err.msg().contains(expected), '${source}: ${err.msg()}'
			continue
		}
		assert false, 'out-of-bounds index unexpectedly succeeded: ${source}'
	}
}
