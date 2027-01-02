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

fn test_comptime_sumtype_and_interface_as_cast_checks_active_type() {
	for source, expected in {
		'type Su = int | string\nfn text(x Su) string { return x as string }\nconst answer = text("a")':                                                                                     Value('a')
		'type Su = int | string\nfn num(x Su) int { return x as int }\nconst answer = num(7)':                                                                                             Value(i64(7))
		'type Su = int | string\nfn safe(x Su) string { if x is string { return x as string }\nreturn "fallback" }\nconst answer = safe(1)':                                               Value('fallback')
		'type MyStr = string\ntype Su = int | MyStr\ntype SuAlias = Su\nfn text(x SuAlias) MyStr { return x as MyStr }\nconst answer = text(MyStr("hi"))':                                Value('hi')
		'type MyStr = string\ntype Su = int | MyStr\nfn check(x Su) bool { return x is MyStr }\nconst answer = check(MyStr("hi"))':                                                       Value(true)
		'type Inner = int | bool\ntype Outer = Inner | string\nfn get_int(x Outer) int { return x as int }\nconst answer = get_int(Inner(42))':                                            Value(i64(42))
		'type Inner = int | bool\ntype Outer = Inner | string\nfn smart(x Outer) int { if x is int { return x + 1 }\nreturn 0 }\nconst answer = smart(Inner(41))':                         Value(i64(42))
		'struct Foo { x int }\nstruct Bar { y string }\ntype Su = Foo | Bar\nfn get_x(x Su) int { return (x as Foo).x }\nconst answer = get_x(Foo{x: 9})':                                Value(i64(9))
		'type Su = []int | []string\nfn first(x Su) string { return (x as []string)[0] }\nconst answer = first(["ok"])':                                                                   Value('ok')
		'type Su = [2]int | [2]string\nfn first(x Su) string { return (x as [2]string)[0] }\nconst answer = first([2]string{init: "z"})':                                                 Value('z')
		'type Su = map[string]int | map[string]string\nfn get(x Su) string { return (x as map[string]string)["k"] }\nconst answer = get({"k": "v"})':                                     Value('v')
		'enum Color { red blue }\nenum Size { small large }\ntype Su = Color | Size\nfn is_blue(x Su) bool { return (x as Color) == .blue }\nconst answer = is_blue(Color.blue)':         Value(true)
		'type Su = int | string\nfn unwrap[T](x Su) T { return x as T }\nconst answer = unwrap[string]("ok")':                                                                            Value('ok')
		'interface Speak { speak() string }\nstruct Dog { name string }\nfn (d Dog) speak() string { return d.name }\nstruct Cat { name string }\nfn (c Cat) speak() string { return c.name }\nfn get_dog(s Speak) string { return (s as Dog).name }\nconst answer = get_dog(Dog{name: "rex"})': Value('rex')
		'interface AnyIface {}\ninterface Speak { speak() string }\nstruct Dog { name string }\nfn (d Dog) speak() string { return d.name }\nfn as_speak(a AnyIface) string { b := a as Speak\nreturn b.speak() }\nconst answer = as_speak(Dog{name: "rex"})':                                     Value('rex')
		'interface AnyIface {}\ninterface Speak { speak() string }\nstruct Dog { name string }\nfn (d Dog) speak() string { return d.name }\nfn check(a AnyIface) bool { return a is Speak }\nconst answer = check(Dog{name: "rex"})':                                                            Value(true)
		'interface IError { msg() string\ncode() int }\nstruct MyError { code int }\nfn (e MyError) msg() string { return "" }\nfn (e MyError) code() int { return e.code }\nfn fail() !int { return MyError{code: 7} }\nfn get_code() int { fail() or { return (err as MyError).code }\nreturn 0 }\nconst answer = get_code()':                                            Value(i64(7))
		'fn fail() !int { return error("boom") }\nfn get_msg() string { fail() or { return (err as MessageError).msg }\nreturn "" }\nconst answer = get_msg()':                                                                                                                                  Value('boom')
		'type Num = int | u8\nfn pick(x Num) string { if x is u8 { return "u8" }\nreturn "int" }\nconst answer = pick(int(1))':                                                                                                                                                                   Value('int')
		'type Num = int | u8\nfn pick(x Num) string { return match x { u8 { "u8" } int { "int" } } }\nconst answer = pick(int(1))':                                                                                                                                                              Value('int')
		'type Num = int | u8\nfn get_u8(x Num) u8 { return x as u8 }\nconst answer = get_u8(u8(1))':                                                                                                                                                                                             Value(i64(1))
		'type Flt = f32 | f64\nfn is_f64(x Flt) bool { return x is f64 }\nconst answer = is_f64(f32(1.5))':                                                                                                                                                                                       Value(false)
		'type Flt = f32 | f64\nfn is_f32(x Flt) bool { return x is f32 }\nconst answer = is_f32(f32(1.5))':                                                                                                                                                                                       Value(true)
		'type Wide = u64 | int\nfn get_u64(x Wide) u64 { return x as u64 }\nconst answer = get_u64(u64(5))':                                                                                                                                                                                     Value(i64(5))
		'type FnSu = fn (int) int | fn (string) string\nfn f1(x int) int { return x }\nfn is_s(x FnSu) bool { return x is fn (string) string }\nconst answer = is_s(f1)':                                                                                                                        Value(false)
		'type FnSu = fn (int) int | fn (string) string\nfn f1(x int) int { return x }\nfn call_i(x FnSu) int { f := x as fn (int) int\nreturn f(7) }\nconst answer = call_i(f1)':                                                                                                                Value(i64(7))
		'interface Speak { speak() string }\nstruct Dog { name string }\nfn (d Dog) speak() string { return d.name }\ntype Su = Speak | Dog\nfn run_is() bool { s := Speak(Dog{name: "rex"})\nx := Su(s)\nreturn x is Dog }\nconst answer = run_is()':                                           Value(false)
		'interface Speak { speak() string }\nstruct Dog { name string }\nfn (d Dog) speak() string { return d.name }\ntype Su = Speak | Dog\nfn unwrap() string { s := Speak(Dog{name: "rex"})\nx := Su(s)\nreturn ((x as Speak) as Dog).name }\nconst answer = unwrap()':                       Value('rex')
		'interface AnyIface {}\ntype Su = AnyIface | int\nfn run_is() bool { a := AnyIface(42)\nx := Su(a)\nreturn x is int }\nconst answer = run_is()':                                                                                                                                         Value(false)
		'interface AnyIface {}\ntype Su = AnyIface | int\nfn unwrap() int { a := AnyIface(42)\nx := Su(a)\nreturn (x as AnyIface) as int }\nconst answer = unwrap()':                                                                                                                            Value(i64(42))
		'type AliasA = string\ntype AliasB = string\ntype Su = AliasA | AliasB\nfn is_b(x Su) bool { return x is AliasB }\nconst answer = is_b(AliasA("hi"))':                                                                                                                                   Value(false)
		'type AliasA = string\ntype AliasB = string\ntype Su = AliasA | AliasB\nfn get_a(x Su) AliasA { return x as AliasA }\nconst answer = get_a(AliasA("hi"))':                                                                                                                               Value('hi')
		'type MyInt = int\ntype Su = int | MyInt\nfn is_int(x Su) bool { return x is int }\nconst answer = is_int(MyInt(5))':                                                                                                                                                                    Value(false)
		'type MyStr = string\ntype Su = int | string\nfn get_my(x Su) MyStr { return x as MyStr }\nconst answer = get_my("hi")':                                                                                                                                                                 Value('hi')
		'type OptSu = ?int | ?string\nfn make_none() ?int { return none }\nfn check() bool { x := OptSu(make_none())\nreturn x is ?int }\nconst answer = check()':                                                                                                                               Value(true)
		'type OptSu = ?int | ?string\nfn make_none() ?int { return none }\nfn check() bool { x := OptSu(make_none())\nreturn x is ?string }\nconst answer = check()':                                                                                                                            Value(false)
		'type OptSu = ?int | ?string\nfn make_none() ?int { return none }\nfn unwrap() int { x := OptSu(make_none())\nv := x as ?int\nreturn v or { 99 } }\nconst answer = unwrap()':                                                                                                            Value(i64(99))
		'type OptSu = ?int | ?string\nfn make_some() ?int { return 42 }\nfn unwrap() int { x := OptSu(make_some())\nv := x as ?int\nreturn v or { 0 } }\nconst answer = unwrap()':                                                                                                               Value(i64(42))
		'interface AnyIface {}\nfn is_int(a AnyIface) bool { return a is int }\nconst answer = is_int(u8(5))':                                                                                                                                                                                   Value(false)
		'interface AnyIface {}\nfn get_u8(a AnyIface) u8 { return a as u8 }\nconst answer = get_u8(u8(5))':                                                                                                                                                                                      Value(i64(5))
		'interface AnyIface {}\nfn is_f64(a AnyIface) bool { return a is f64 }\nconst answer = is_f64(f32(1.5))':                                                                                                                                                                                Value(false)
		'type Num = int | u8\nfn check() bool { mut m := map[string]Num{}\nm["a"] = int(1)\nm["b"] = u8(2)\nva := m["a"] or { Num(u8(0)) }\nvb := m["b"] or { Num(int(0)) }\na0 := va is int\nb0 := va is u8\na1 := vb is u8\nb1 := vb is int\nreturn a0 && !b0 && a1 && !b1 }\nconst answer = check()': Value(true)
		'type AliasA = int\ntype AliasB = int\ntype Inner = AliasA | string\ntype Outer = Inner | AliasB\nfn is_b(x Outer) bool { return x is AliasB }\nconst answer = is_b(Inner(AliasA(1)))':     Value(false)
		'type AliasA = int\ntype AliasB = int\ntype Inner = AliasA | string\ntype Outer = Inner | AliasB\nfn is_a(x Outer) bool { return x is AliasA }\nconst answer = is_a(Outer(AliasB(1)))':     Value(false)
		'type AliasA = int\ntype AliasB = int\ntype Inner = AliasA | string\ntype Outer = Inner | AliasB\nfn pick(x Outer) string { if x is AliasB { return "B" }\nif x is AliasA { return "A" }\nreturn "other" }\nconst answer = pick(Inner(AliasA(1)))': Value('A')
		'type MyInt = int\ntype Inner = MyInt | string\ntype Outer = Inner | int\nfn is_int(x Outer) bool { return x is int }\nconst answer = is_int(Inner(MyInt(1)))':                             Value(false)
		'type MyInt = int\ntype Inner = MyInt | string\ntype Outer = Inner | int\nfn is_my(x Outer) bool { return x is MyInt }\nconst answer = is_my(Outer(int(1)))':                               Value(false)
		'type Num = int | u8\nfn check(x Num) bool { return (x is int) && !(x is u8) }\nconst answer = check(int(1))':                                                                              Value(true)
		'type AliasA = int\ntype AliasB = int\ntype Su = AliasA | AliasB\nfn check(x Su) bool { return (x is AliasA) && !(x is AliasB) }\nconst answer = check(AliasA(1))':                         Value(true)
		'type AliasA = int\ntype AliasB = int\ntype Inner1 = AliasA | string\ntype Inner2 = AliasB | bool\ntype Outer = Inner1 | Inner2\nfn is_b(x Outer) bool { return x is AliasB }\nconst answer = is_b(Inner1(AliasA(1)))': Value(false)
		'type AliasA = int\ntype AliasB = int\ntype Inner1 = AliasA | string\ntype Inner2 = AliasB | bool\ntype Outer = Inner1 | Inner2\nfn check(x Outer) bool { return (x is AliasA) && !(x is AliasB) }\nconst answer = check(Inner1(AliasA(1)))': Value(true)
		'type MyStr = string\ntype Su = int | string\nfn test_ext(x Su) MyStr { if x is string { return x as MyStr }\nreturn MyStr("") }\nconst answer = test_ext("hi")':                           Value('hi')
	} {
		assert comptime_value(source, 0)! == expected, source
	}

	for source, expected_err in {
		'type Su = int | string\nfn text(x Su) string { return x as string }\nconst answer = text(1)':                                                                                             'as cast: cannot cast `int` to `string`'
		'type Su = int | string\nfn num(x Su) int { return x as int }\nconst answer = num("a")':                                                                                                   'as cast: cannot cast `string` to `int`'
		'type Su = int | string\nfn f(x Su) !string { return x as string }\nfn g(x Su) string { return f(x) or { "fallback" } }\nconst answer = g(1)':                                            'as cast: cannot cast `int` to `string`'
		'type MyStr = string\ntype Su = int | MyStr\ntype SuAlias = Su\nfn text(x SuAlias) MyStr { return x as MyStr }\nconst answer = text(1)':                                                  'as cast: cannot cast `int` to `MyStr`'
		'type Inner = int | bool\ntype Outer = Inner | string\nfn get_str(x Outer) string { return x as string }\nconst answer = get_str(Inner(42))':                                              'as cast: cannot cast `Inner` to `string`'
		'type Inner = int | bool\ntype Outer = Inner | string\nfn get_bool(x Outer) bool { return x as bool }\nconst answer = get_bool(Inner(42))':                                                'as cast: cannot cast `int` to `bool`'
		'type Inner = int | bool\ntype Outer = Inner | string\nfn get_inner(x Outer) Inner { return x as Inner }\nconst answer = get_inner("a")':                                                  'as cast: cannot cast `string` to `Inner`'
		'struct Foo { x int }\nstruct Bar { y string }\ntype Su = Foo | Bar\nfn get_bar(x Su) Bar { return x as Bar }\nconst answer = get_bar(Foo{x: 1})':                                         'as cast: cannot cast `Foo` to `Bar`'
		'type Su = []int | []string\nfn get_s(x Su) []string { return x as []string }\nconst answer = get_s([1, 2])':                                                                              'as cast: cannot cast `[]int` to `[]string`'
		'type Su = [2]int | [2]string\nfn get_s(x Su) [2]string { return x as [2]string }\nconst answer = get_s([2]int{init: 1})':                                                                 'as cast: cannot cast `[2]int` to `[2]string`'
		'type Su = [2]int | []int\nfn get_dyn(x Su) []int { return x as []int }\nconst answer = get_dyn([2]int{init: 1})':                                                                         'as cast: cannot cast `[2]int` to `[]int`'
		'type Su = map[string]int | map[string]string\nfn get_s(x Su) map[string]string { return x as map[string]string }\nconst answer = get_s({"a": 1})':                                        'as cast: cannot cast `map[string]int` to `map[string]string`'
		'enum Color { red blue }\nenum Size { small large }\ntype Su = Color | Size\nfn get_size(x Su) Size { return x as Size }\nconst answer = get_size(Color.red)':                             'as cast: cannot cast `Color` to `Size`'
		'type Su = int | string\nfn unwrap[T](x Su) T { return x as T }\nconst answer = unwrap[string](1)':                                                                                        'as cast: cannot cast `int` to `string`'
		'interface Speak { speak() string }\nstruct Dog { name string }\nfn (d Dog) speak() string { return d.name }\nstruct Cat { name string }\nfn (c Cat) speak() string { return c.name }\nfn get_cat(s Speak) Cat { return s as Cat }\nconst answer = get_cat(Dog{name: "rex"})': 'as cast: cannot cast `Dog` to `Cat`'
		'interface AnyIface {}\ninterface Speak { speak() string }\nstruct Fish { name string }\nfn as_speak(a AnyIface) bool { _ = a as Speak\nreturn true }\nconst answer = as_speak(Fish{name: "nemo"})':                                                                            'as cast: cannot cast `Fish` to `Speak`'
		'interface AnyIface {}\ntype Su = AnyIface | int\nfn as_any(x Su) bool { _ = x as AnyIface\nreturn true }\nconst answer = as_any(42)':                                                      'as cast: cannot cast `int` to `AnyIface`'
		'interface IError { msg() string\ncode() int }\nstruct MyError { code int }\nfn (e MyError) msg() string { return "" }\nfn (e MyError) code() int { return e.code }\nstruct OtherError { code int }\nfn (e OtherError) msg() string { return "" }\nfn (e OtherError) code() int { return e.code }\nfn fail() !int { return OtherError{code: 9} }\nfn get_code() int { fail() or { return (err as MyError).code }\nreturn 0 }\nconst answer = get_code()': 'as cast: cannot cast `OtherError` to `MyError`'
		'type Num = int | u8\nfn get_u8(x Num) u8 { return x as u8 }\nconst answer = get_u8(int(1))':                                                                                               'as cast: cannot cast `int` to `u8`'
		'type Num = int | u8\nfn get_int(x Num) int { return x as int }\nconst answer = get_int(u8(1))':                                                                                           'as cast: cannot cast `u8` to `int`'
		'type Flt = f32 | f64\nfn get_f64(x Flt) f64 { return x as f64 }\nconst answer = get_f64(f32(1.5))':                                                                                       'as cast: cannot cast `f32` to `f64`'
		'type Wide = u64 | int\nfn get_int(x Wide) int { return x as int }\nconst answer = get_int(u64(5))':                                                                                       'as cast: cannot cast `u64` to `int`'
		'type Inner = int | u8\ntype Outer = Inner | string\nfn get_u8(x Outer) u8 { return x as u8 }\nconst answer = get_u8(Inner(int(1)))':                                                      'as cast: cannot cast `int` to `u8`'
		'type FnSu = fn (int) int | fn (string) string\nfn f1(x int) int { return x }\nfn get_s(x FnSu) bool { _ := x as fn (string) string\nreturn true }\nconst answer = get_s(f1)':            'as cast: cannot cast `fn(int) int` to `fn(string) string`'
		'interface Speak { speak() string }\nstruct Dog { name string }\nfn (d Dog) speak() string { return d.name }\ntype Su = Speak | Dog\nfn run_as() string { s := Speak(Dog{name: "rex"})\nx := Su(s)\nreturn (x as Dog).name }\nconst answer = run_as()':                                  'as cast: cannot cast `Speak` to `Dog`'
		'interface AnyIface {}\ntype Su = AnyIface | int\nfn run_as() int { a := AnyIface(42)\nx := Su(a)\nreturn x as int }\nconst answer = run_as()':                                            'as cast: cannot cast `AnyIface` to `int`'
		'type AliasA = string\ntype AliasB = string\ntype Su = AliasA | AliasB\nfn get_b(x Su) AliasB { return x as AliasB }\nconst answer = get_b(AliasA("hi"))':                                 'as cast: cannot cast `AliasA` to `AliasB`'
		'type MyInt = int\ntype Su = int | MyInt\nfn get_int(x Su) int { return x as int }\nconst answer = get_int(MyInt(5))':                                                                     'as cast: cannot cast `MyInt` to `int`'
		'type MyInt = int\ntype Su = int | MyInt\nfn get_my(x Su) MyInt { return x as MyInt }\nconst answer = get_my(int(5))':                                                                     'as cast: cannot cast `int` to `MyInt`'
		'type OptSu = ?int | ?string\nfn make_none() ?int { return none }\nfn get_s() string { x := OptSu(make_none())\nv := x as ?string\nreturn v or { "x" } }\nconst answer = get_s()':         'as cast: cannot cast `?int` to `?string`'
		'interface AnyIface {}\nfn as_int(a AnyIface) int { return a as int }\nconst answer = as_int(u8(5))':                                                                                      'as cast: cannot cast `u8` to `int`'
		'interface AnyIface {}\nfn as_f64(a AnyIface) f64 { return a as f64 }\nconst answer = as_f64(f32(1.5))':                                                                                   'as cast: cannot cast `f32` to `f64`'
		'type AliasA = int\ntype AliasB = int\ntype Inner = AliasA | string\ntype Outer = Inner | AliasB\nfn get_b(x Outer) AliasB { return x as AliasB }\nconst answer = get_b(Inner(AliasA(1)))': 'as cast: cannot cast `Inner` to `AliasB`'
		'type AliasA = int\ntype AliasB = int\ntype Inner = AliasA | string\ntype Outer = Inner | AliasB\nfn get_a(x Outer) AliasA { return x as AliasA }\nconst answer = get_a(Outer(AliasB(1)))': 'as cast: cannot cast `AliasB` to `AliasA`'
		'type MyInt = int\ntype Inner = MyInt | string\ntype Outer = Inner | int\nfn get_int(x Outer) int { return x as int }\nconst answer = get_int(Inner(MyInt(1)))':                           'as cast: cannot cast `Inner` to `int`'
		'type MyInt = int\ntype Inner = MyInt | string\ntype Outer = Inner | int\nfn get_my(x Outer) MyInt { return x as MyInt }\nconst answer = get_my(Outer(int(1)))':                           'as cast: cannot cast `int` to `MyInt`'
		'type AliasA = int\ntype AliasB = int\ntype Su = AliasA | AliasB\nfn bad(x Su) AliasB { if x is AliasA { return x as AliasB }\nreturn AliasB(0) }\nconst answer = bad(AliasA(1))':         'as cast: cannot cast `AliasA` to `AliasB`'
		'type AliasA = int\ntype AliasB = int\ntype Inner1 = AliasA | string\ntype Inner2 = AliasB | bool\ntype Outer = Inner1 | Inner2\nfn get_b(x Outer) AliasB { return x as AliasB }\nconst answer = get_b(Inner1(AliasA(1)))': 'as cast: cannot cast `Inner1` to `AliasB`'
	} {
		comptime_value(source, 0) or {
			assert err.msg().all_before('\n') == expected_err, 'source=${source}\nexpected=${expected_err}\ngot=${err.msg()}'
			continue
		}
		assert false, 'mismatched as cast was accepted: ${source}'
	}
}
