module amd64

import v.ssa
import os
import v.parser
import v.pref
import v.types

fn c_extern_abi_fixture(aggregate_return bool, aggregate_argument bool, pointer_argument bool) &Gen {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	aggregate := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [i64_type, i64_type]
	})
	return_type := if aggregate_return { aggregate } else { i64_type }
	param_type := if pointer_argument {
		m.type_store.get_ptr(aggregate)
	} else if aggregate_argument {
		aggregate
	} else {
		i64_type
	}
	extern_id := m.new_function('c_fixture', return_type)
	m.func_set_c_extern(extern_id, true)
	param := m.add_value(.argument, param_type, 'arg', 0)
	m.func_add_param(extern_id, param)
	caller_id := m.new_function('caller', i64_type)
	block := m.add_block(caller_id, 'entry')
	callee := m.add_value(.func_ref, return_type, 'c_fixture', extern_id)
	m.add_instr(.call, block, return_type, [callee, param])
	return Gen.new(m)
}

fn test_c_aggregate_returns_and_arguments_are_rejected_before_codegen() {
	for aggregate_return in [false, true] {
		g := c_extern_abi_fixture(aggregate_return, !aggregate_return, false)
		g.validate_c_extern_calls() or {
			assert err.msg().contains(if aggregate_return { 'return values' } else { 'arguments' })
			assert err.msg().contains('c_fixture')
			continue
		}
		assert false, 'by-value C aggregate must produce a diagnostic'
	}
}

fn test_c_scalars_and_pointers_to_aggregates_remain_supported() {
	c_extern_abi_fixture(false, false, false).validate_c_extern_calls()!
	c_extern_abi_fixture(false, false, true).validate_c_extern_calls()!
}

fn c_source_fixture(source string) &Gen {
	path := os.join_path(os.vtmp_dir(), 'amd64_c_source_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	defer { a.free_parents() }
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	return Gen.new(ssa.build_with_used(a, map[string]bool{}, tc))
}

fn c_reference_fixture(body string) &Gen {
	return c_source_fixture('module main
struct C.Pair {
    first i64
    second i64
}
fn C.return_pair(i64) C.Pair
fn C.accept_pair(C.Pair) i64
fn C.scalar(i64) i64
fn C.pointer(&C.Pair) i64
fn C.labs(i64) i64
fn C.strlen(&u8) u64
fn C.pow(f64, f64) f64
fn C.exp(f64) f64
fn C.sqrtf(f32) f32
fn C.strcmp(&u8, &u8) int
fn C.printf(&u8, ...voidptr) int
fn C.exit(int)
fn C.apply_integer(fn (i64) i64, i64) i64
fn C.apply_pointer(fn (voidptr) voidptr, voidptr) voidptr
fn C.apply_float(fn (f64) f64, f64) f64
fn C.apply_narrow(fn (int) int, int) int
fn C.apply_narrow_callback(fn (&u8, &u8) int, &u8, &u8) int
fn C.apply_aggregate(fn (C.Pair) C.Pair) i64
fn C.apply_variadic(fn (...i64) i64) i64
fn C.apply_nested(fn (fn (f64) f64) i64) i64
fn C.apply_nested_variadic(fn (fn (...i64) i64) i64) i64
fn C.make_callback() fn (f64) f64
fn C.make_integer_callback() fn (i64) i64
fn integer_callback(x i64) i64 { return x }
fn pointer_callback(x voidptr) voidptr { return x }
fn float_callback(x f64) f64 { return x }
fn narrow_callback(x int) int { return x }
fn sign_callback(x int) int { if x < 0 { return 1 } return 2 }
fn aggregate_callback(x C.Pair) C.Pair { return x }
fn variadic_callback(x ...i64) i64 { return x.len }
fn nested_callback(x fn (f64) f64) i64 { return 0 }
fn nested_variadic_callback(x fn (...i64) i64) i64 { return 0 }
struct Callbacks {
    scalar  fn (i64) i64
    pointer fn (&u8) u64
}
fn main() {
    ${body}
}
')
}

fn test_unused_c_aggregate_prototypes_are_allowed() {
	c_reference_fixture('').validate_c_extern_calls()!
}

fn assert_typed_c_reference(g &Gen, name string) {
	for value in g.m.values {
		if value.kind == .func_ref && value.name == 'C.${name}' {
			assert g.m.funcs[value.index].is_c_extern
			assert g.m.type_store.types[value.typ].kind == .func_t
			assert g.m.type_store.types[value.typ].params.len > 0
			assert g.m.type_store.types[value.typ].ret_type == g.m.funcs[value.index].typ
			return
		}
	}
	assert false, 'source C function address must retain its signature: ${name}'
}

fn test_scalar_and_pointer_c_function_addresses_are_allowed() {
	for name in ['scalar', 'pointer'] {
		g := c_reference_fixture('callback := C.${name}\n_ = callback')
		assert_typed_c_reference(g, name)
		g.validate_c_extern_calls()!
	}
}

fn test_c_aggregate_function_addresses_are_rejected_before_indirect_calls() {
	for name in ['return_pair', 'accept_pair'] {
		g := c_reference_fixture('callback := C.${name}\n_ = callback')
		assert_typed_c_reference(g, name)
		g.validate_c_extern_calls() or {
			assert err.msg().contains('C aggregate')
			assert err.msg().contains(name)
			continue
		}
		assert false, 'taking an unsupported C function address must produce a diagnostic'
	}
}

fn test_unsupported_scalar_c_function_addresses_are_rejected() {
	for name in ['pow', 'strcmp', 'printf'] {
		g := c_reference_fixture('callback := C.${name}\n_ = callback')
		assert_typed_c_reference(g, name)
		g.validate_c_extern_calls() or {
			assert err.msg().contains('C function addresses')
			assert err.msg().contains(name)
			continue
		}
		assert false, 'unsupported indirect C convention must produce a diagnostic'
	}
}

fn test_direct_c_scalar_calls_keep_their_calling_convention() {
	c_reference_fixture("_ = C.pow(2.0, 3.0)\n_ = C.exp(2.0)\n_ = C.strcmp(c'a', c'b')\n_ = C.printf(c'%d', 1)").validate_c_extern_calls()!
}

fn test_c_callback_parameters_preserve_their_declared_signatures() {
	for body in ['_ = C.apply_integer(integer_callback, 7)',
		'_ = C.apply_pointer(pointer_callback, voidptr(0))',
		"_ = C.apply_narrow_callback(C.strcmp, c'a', c'b')"] {
		g := c_reference_fixture(body)
		mut found := false
		for instr in g.m.instrs {
			if instr.op == .call && instr.operands.len > 1 {
				callee := g.m.values[instr.operands[0]]
				if callee.name.trim_string_left('C.') in ['apply_integer', 'apply_pointer',
					'apply_narrow_callback'] {
					assert g.m.type_store.types[g.call_param_type(instr, 0)].kind == .func_t
					found = true
				}
			}
		}
		assert found, 'C callback test must exercise the actual source call'
		g.validate_c_extern_calls()!
	}
}

fn test_unsupported_c_callbacks_are_rejected_at_calls_and_addresses() {
	for name, callback in {
		'apply_float':           'float_callback, 1.0'
		'apply_narrow':          'narrow_callback, 1'
		'apply_aggregate':       'aggregate_callback'
		'apply_variadic':        'variadic_callback'
		'apply_nested':          'nested_callback'
		'apply_nested_variadic': 'nested_variadic_callback'
	} {
		for body in ['_ = C.${name}(${callback})', 'callback := C.${name}\n_ = callback'] {
			g := c_reference_fixture(body)
			g.validate_c_extern_calls() or {
				assert err.msg().contains('C callback')
					|| (body.starts_with('callback :=') && err.msg().contains('C function addresses')), '${name}: ${body}: ${err.msg()}'
				assert err.msg().contains(name)
				continue
			}
			assert false, 'unsupported C callback convention must produce a diagnostic: ${name}'
		}
	}
}

fn test_c_function_addresses_passed_back_to_c_keep_their_convention() {
	for body in ["_ = C.apply_narrow_callback(C.strcmp, c'a', c'b')", '_ = C.apply_float(C.exp, 1.0)'] {
		c_reference_fixture(body).validate_c_extern_calls()!
	}
}

fn test_c_function_addresses_called_from_v_keep_rejecting_narrow_returns() {
	for body in ["cmp := C.strcmp\n_ = cmp(c'a', c'b')",
		"callbacks := [C.strcmp]\n_ = callbacks[0](c'a', c'b')"] {
		g := c_reference_fixture(body)
		g.validate_c_extern_calls() or {
			assert err.msg().contains('strcmp'), err.msg()
			continue
		}
		assert false, 'a narrow C return called from V must produce a diagnostic: ${body}'
	}
}

fn test_narrow_v_callbacks_passed_to_c_are_rejected() {
	// V functions keep the V convention: a C caller only sets edi for an `int`,
	// and the callee would read the unextended rdi.
	g := c_reference_fixture('_ = C.apply_narrow(sign_callback, -13)')
	g.validate_c_extern_calls() or {
		assert err.msg().contains('unsupported C callback'), err.msg()
		assert err.msg().contains('apply_narrow'), err.msg()
		return
	}
	assert false, 'a narrow-integer V callback passed to C must produce a diagnostic'
}

fn test_c_function_addresses_spawned_from_v_are_validated() {
	for body in ["spawn C.strcmp(c'a', c'b')", "go C.strcmp(c'a', c'b')"] {
		g := c_reference_fixture(body)
		g.validate_c_extern_calls() or {
			assert err.msg().contains('strcmp'), err.msg()
			continue
		}
		assert false, 'a narrow C return spawned from V must produce a diagnostic: ${body}'
	}
}

fn test_unsupported_c_callback_results_are_rejected() {
	for body in ['_ = C.make_callback()', 'callback := C.make_callback\n_ = callback'] {
		g := c_reference_fixture(body)
		mut found := false
		for function in g.m.funcs {
			if function.name == 'C.make_callback' && function.is_c_extern {
				assert g.m.type_store.types[function.typ].kind == .func_t
				found = true
			}
		}
		assert found
		g.validate_c_extern_calls() or {
			assert err.msg().contains('C callback')
			assert err.msg().contains('make_callback')
			continue
		}
		assert false, 'unsupported returned C callback must produce a diagnostic'
	}
}

fn test_called_c_callback_results_are_rejected() {
	g := c_reference_fixture('cb := C.make_callback()\n_ = cb(2.0)')
	g.validate_c_extern_calls() or {
		assert err.msg().contains('unsupported C callback return convention: C.make_callback')
			|| err.msg().contains('unsupported C callback return convention: make_callback'), err.msg()
		return
	}
	assert false, 'a returned C float callback must produce a diagnostic'
}

fn c_struct_fn_ptr_fixture(body string) &Gen {
	return c_source_fixture('module main
struct C.FloatOps {
mut:
	unary  fn (f64) f64
	binary fn (i64, i64) i64
}
fn C.c_get_ops() &C.FloatOps
fn C.c_ops_slot() &C.FloatOps
fn C.c_call_vops(&C.FloatOps, f64) f64
fn C.exit(int)

fn vdouble(x f64) f64 {
	return x * 2.0
}

fn idouble(x i64) i64 {
	return x * 2
}

fn isum(x i64, y i64) i64 {
	return x + y
}

fn main() {
	${body}
}
')
}

fn c_export_fixture(body string) &Gen {
	return c_source_fixture('module main
fn C.c_harness()

@[export: \'twice\']
fn twice(x f64) f64 {
	return x * 2.0
}

@[export: \'addf32\']
fn addf32(a f32, b f32) f32 {
	return a + b
}

@[export: \'mix\']
fn mix(a i64, b f64, c i64) f64 {
	return f64(a + c) + b
}

fn main() {
	${body}
}
')
}

fn test_c_struct_function_pointer_field_calls_use_the_c_abi() {
	g := c_struct_fn_ptr_fixture('ops := C.c_get_ops()
_ = ops.unary(3.0)')
	mut found := false
	for instr in g.m.instrs {
		if instr.op != .call_indirect {
			continue
		}
		signature := g.c_function_pointer_signature(instr.operands[0])
		if signature == 0 {
			continue
		}
		typ := g.m.type_store.types[signature]
		assert typ.kind == .func_t
		assert typ.params.len == 1
		assert g.m.type_store.types[typ.params[0]].kind == .float_t
		assert g.m.type_store.types[typ.ret_type].kind == .float_t
		assert g.call_is_c_extern(instr)
		found = true
	}
	assert found, 'the fixture must call through the C field'
	g.validate_c_extern_calls()!
}

fn test_c_struct_integer_function_pointer_field_calls_are_allowed() {
	c_struct_fn_ptr_fixture('ops := C.c_get_ops()
_ = ops.binary(2, 3)').validate_c_extern_calls()!
}

fn test_v_function_stored_in_c_function_pointer_field_is_rejected() {
	g := c_struct_fn_ptr_fixture('mut slot := C.c_ops_slot()
slot.unary = vdouble')
	g.validate_c_extern_calls() or {
		assert err.msg().contains('C callback'), err.msg()
		assert err.msg().contains('vdouble'), err.msg()
		return
	}
	assert false, 'storing a V float callback in a C field must produce a diagnostic'
}

fn test_v_function_stored_in_integer_c_function_pointer_field_is_allowed() {
	c_struct_fn_ptr_fixture('mut slot := C.c_ops_slot()
slot.binary = isum').validate_c_extern_calls()!
}

fn test_export_float_functions_get_c_entries() {
	mut g := c_export_fixture('')
	g.validate_c_extern_calls()!
	g.gen()
	mut bodies := map[string]int{}
	mut entries := map[string]int{}
	for sym in g.elf.symbols {
		if sym.name.ends_with('.v_native') {
			bodies[sym.name.trim_string_right('.v_native')] = int(sym.value)
		} else if sym.name in ['twice', 'addf32', 'mix'] {
			entries[sym.name] = int(sym.value)
		}
	}
	for name in ['twice', 'addf32', 'mix'] {
		assert name in bodies, 'the body of ${name} must be renamed: ${bodies}'
		assert name in entries, 'the C entry of ${name} must exist: ${entries}'
		assert entries[name] > bodies[name], '${name}: the C entry must follow the body'
	}
	// twice(f64) f64: the argument arrives in xmm0 and is moved to rdi, and
	// the result goes back from rax to xmm0.
	twice_code := g.elf.text_data[entries['twice']..].hex()
	assert twice_code.contains('66480f7ec7'), twice_code // movq rdi, xmm0
	assert twice_code.contains('66480f6ec0'), twice_code // movq xmm0, rax
	// addf32(f32, f32) f32: xmm0/xmm1 are moved to rdi/rsi with movd, and
	// the f32 result goes back to xmm0.
	addf32_code := g.elf.text_data[entries['addf32']..].hex()
	assert addf32_code.contains('660f7ec7'), addf32_code // movd edi, xmm0
	assert addf32_code.contains('660f7ece'), addf32_code // movd esi, xmm1
	assert addf32_code.contains('660f6ec0'), addf32_code // movd xmm0, eax
	// mix(i64, f64, i64) f64: the integer registers keep their order while the
	// f64 moves from xmm0 into the V argument register rsi.
	mix_code := g.elf.text_data[entries['mix']..].hex()
	assert mix_code.contains('488b7df8'), mix_code // mov rdi, [rbp-8]
	assert mix_code.contains('66480f7ec6'), mix_code // movq rsi, xmm0
	assert mix_code.contains('488b55f0'), mix_code // mov rdx, [rbp-16]
}

fn test_c_struct_function_pointer_field_call_runs_with_the_c_abi() {
	$if linux && amd64 {
		for optimize in [false, true] {
			mut g := c_struct_fn_ptr_fixture('ops := C.c_get_ops()
if ops.unary(3.0) != 6.0 { C.exit(1) }
if ops.binary(2, 3) != 5 { C.exit(2) }')
			g.optimize_runtime = optimize
			g.validate_c_extern_calls()!
			g.gen()
			output := os.join_path(os.vtmp_dir(), 'amd64_c_struct_fn_ptr_${os.getpid()}_${optimize}')
			object := output + '.o'
			c_source := output + '.c'
			defer {
				for path in [output, object, c_source] {
					os.rm(path) or {}
				}
			}
			g.write_file(object)
			os.write_file(c_source, 'struct FloatOps {
    double (*unary)(double);
    long (*binary)(long, long);
};
static double c_double_it(double x) { return x * 2.0; }
static long c_isum(long x, long y) { return x + y; }
static struct FloatOps g_ops = { c_double_it, c_isum };
struct FloatOps *c_get_ops(void) { return &g_ops; }
')!
			link := os.exec(['cc', '-no-pie', object, c_source, '-o', output, '-lm', '-ldl', '-lpthread'])
			assert link.exit_code == 0, link.output
			result := os.exec([output])
			assert result.exit_code == 0, result.output
		}
	}
}

fn test_export_float_functions_cross_the_c_boundary() {
	$if linux && amd64 {
		for optimize in [false, true] {
			mut g := c_export_fixture('C.c_harness()')
			g.optimize_runtime = optimize
			g.validate_c_extern_calls()!
			g.gen()
			output := os.join_path(os.vtmp_dir(), 'amd64_export_abi_${os.getpid()}_${optimize}')
			object := output + '.o'
			c_source := output + '.c'
			defer {
				for path in [output, object, c_source] {
					os.rm(path) or {}
				}
			}
			g.write_file(object)
			os.write_file(c_source, '#include <stdio.h>
#include <stdlib.h>
extern double twice(double);
extern float addf32(float, float);
extern double mix(long, double, long);
void c_harness(void) {
    if (twice(3.5) != 7.0) { printf("twice: %f\\n", twice(3.5)); exit(1); }
    if (addf32(1.5f, 2.25f) != 3.75f) { printf("addf32: %f\\n", addf32(1.5f, 2.25f)); exit(2); }
    if (mix(2, 0.5, 3) != 5.5) { printf("mix: %f\\n", mix(2, 0.5, 3)); exit(3); }
}
')!
			link := os.exec(['cc', '-no-pie', object, c_source, '-o', output, '-lm', '-ldl', '-lpthread'])
			assert link.exit_code == 0, link.output
			result := os.exec([output])
			assert result.exit_code == 0, result.output
		}
	}
}

fn test_supported_c_function_addresses_can_be_stored_and_called() {
	$if linux && amd64 {
		for optimize in [false, true] {
			mut g := c_reference_fixture("callbacks := Callbacks{scalar: C.labs, pointer: C.strlen}
	if callbacks.scalar(-13) != 13 || callbacks.pointer(c'abc') != 3 { C.exit(1) }")
			g.optimize_runtime = optimize
			g.validate_c_extern_calls()!
			g.gen()
			output := os.join_path(os.vtmp_dir(), 'amd64_c_callbacks_${os.getpid()}_${optimize}')
			defer { os.rm(output) or {} }
			g.write_and_link(output)
			result := os.exec([output])
			assert result.exit_code == 0, result.output
		}
	}
}

fn test_supported_callbacks_cross_the_c_boundary_in_both_directions() {
	$if linux && amd64 {
		for optimize in [false, true] {
			mut g := c_reference_fixture('if C.apply_integer(integer_callback, 13) != 13 { C.exit(1) }
	p := voidptr(u64(23))
	if C.apply_pointer(pointer_callback, p) != p { C.exit(2) }
	callback := C.make_integer_callback()
	if callback(-13) != 13 { C.exit(3) }')
			g.optimize_runtime = optimize
			g.validate_c_extern_calls()!
			g.gen()
			output := os.join_path(os.vtmp_dir(), 'amd64_c_callback_bridge_${os.getpid()}_${optimize}')
			object := output + '.o'
			c_source := output + '.c'
			defer {
				for path in [output, object, c_source] {
					os.rm(path) or {}
				}
			}
			g.write_file(object)
			os.write_file(c_source, 'long apply_integer(long (*callback)(long), long x) { return callback(x); }
	void *apply_pointer(void *(*callback)(void *), void *x) { return callback(x); }
	static long callback_abs(long x) { return x < 0 ? -x : x; }
	long (*make_integer_callback(void))(long) { return callback_abs; }
	')!
			link := os.exec(['cc', '-no-pie', object, c_source, '-o', output, '-lm', '-ldl', '-lpthread'])
			assert link.exit_code == 0, link.output
			result := os.exec([output])
			assert result.exit_code == 0, result.output
		}
	}
}

fn test_c_variadic_float_promotion_in_registers_and_on_stack() {
	$if linux && amd64 {
		for optimize in [false, true] {
			mut g := c_reference_fixture("x := f32(1.25)
	if C.sqrtf(f32(4.0)) != f32(2.0) { C.exit(1) }
	C.printf(c'%.2f %.2f %.2f %.2f %.2f %.2f %.2f %.2f %.2f', x, f64(2.5), f32(3.75), f32(4.5), f64(5.25), f32(6.5), f32(7.75), f32(8.5), x)")
			g.optimize_runtime = optimize
			g.validate_c_extern_calls()!
			g.gen()
			output := os.join_path(os.vtmp_dir(), 'amd64_c_varargs_${os.getpid()}_${optimize}')
			defer { os.rm(output) or {} }
			g.write_and_link(output)
			result := os.exec([output])
			assert result.exit_code == 0, result.output
			assert result.output.trim_space() == '1.25 2.50 3.75 4.50 5.25 6.50 7.75 8.50 1.25'
		}
	}
}
