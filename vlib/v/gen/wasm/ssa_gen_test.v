module wasm

import os
import v.parser
import v.pref
import v.ssa
import v.ssa.optimize
import v.transform
import v.types

fn ssa_wasm_test_dir(name string) string {
	dir := os.join_path(os.vtmp_dir(), 'ssa_wasm_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

fn test_ssa_wasm_reserves_host_allocator_export() {
	m, config := ssa_wasm_emit('allocator_export', '
@[export: "__v_alloc"]
pub fn collision(size int) int { return size }
', false)
	mut g := SSAGen.new(m)
	g.configure(config.exports, config.init_fns, config.main_fn)
	g.gen() or { panic(err) }
	assert g.warnings_list() == [
		'not exporting collision: export name `__v_alloc` is already in use',
	]
	dir := ssa_wasm_test_dir('allocator_export')
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'allocator.wasm')
	g.write(path) or { panic(err) }
	assert_ssa_wasm_execution([path], '
const p = e.__v_alloc(1) >>> 0;
assert.ok(p >= 1048576);
assert.equal(p % 16, 0);
const q = e.__v_alloc(0) >>> 0;
assert.ok(q > p);
assert.equal(q % 16, 0);
const r = e.__v_alloc(16) >>> 0;
assert.ok(r >= q + 16);
assert.equal(r % 16, 0);
const s = e.__v_alloc(1) >>> 0;
assert.ok(s >= r + 16);
assert.equal(s % 16, 0);
')
}

fn assert_ssa_wasm_execution(paths []string, checks string) {
	for path in paths {
		bytes := os.read_bytes(path) or { panic(err) }
		assert bytes.len > 8, path
		assert bytes[..8] == [u8(0), 97, 115, 109, 1, 0, 0, 0], path
	}
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> node unavailable; skipping SSA WebAssembly execution')
		return
	}
	runner := os.join_path(os.dir(paths[0]), 'check.mjs')
	os.write_file(runner, "import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

async function run(path) {
  const bytes = readFileSync(path);
  assert.ok(WebAssembly.validate(bytes));
  const { instance } = await WebAssembly.instantiate(bytes, {});
  const e = instance.exports;
  assert.ok(e.memory instanceof WebAssembly.Memory);
${checks}
}

for (const path of process.argv.slice(2)) {
  try { await run(path); }
  catch (err) {
    console.error(path + ':', err);
    process.exitCode = 1;
  }
}
") or {
		panic(err)
	}
	result := os.exec([node, runner, ...paths])
	assert result.exit_code == 0, result.output
}

fn test_ssa_wasm_numeric_source_before_and_after_optimization() {
	dir := ssa_wasm_test_dir('numeric')
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'numeric.v')
	os.write_file(source, '
module main

pub fn sum(n int) int {
	mut total := 0
	for i := 0; i < n; i++ {
		if i % 2 == 0 {
			total += i
		} else {
			total -= i
		}
	}
	return total
}


pub fn fib(n int) int {
	if n < 2 {
		return n
	}
	return fib(n - 1) + fib(n - 2)
}

pub fn signed(a i64, b i64) i64 {
	return a / b + a % b
}

pub fn unsigned(a u64, b u64) u64 {
	return a / b
}

pub fn unsigned_less(a u64, b u64) bool {
	return a < b
}

pub fn f32_math(a f32, b f32) f32 {
	return a * b + b
}

pub fn f64_math(a f64, b f64) f64 {
	return a / b - b
}

pub fn signed_narrow(n int) int {
	return int(i8(n))
}

pub fn unsigned_narrow(n int) int {
	return int(u8(n))
}

pub fn write(value int) int {
	return value + 7
}

pub fn call_write(value int) int {
	return write(value)
}

pub fn narrow_logical_shift_assign() int {
	mut x := i8(-5)
	x >>>= 1
	mut y := i16(-5)
	y >>>= 1
	return int(x) + int(y)
}

pub fn labeled_loops() int {
	mut cb := 0
	outer: for i := 0; i < 3; i++ {
		for j := 0; j < 3; j++ {
			cb++
			break outer
		}
	}
	mut cc := 0
	again: for i := 0; i < 3; i++ {
		for j := 0; j < 3; j++ {
			cc++
			continue again
		}
	}
	mut cn := 0
	for i := 0; i < 3; i++ {
		for j := 0; j < 3; j++ {
			cn++
			break
		}
	}
	return cb * 100 + cc * 10 + cn
}
') or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	exports := {
		'sum':                         'sum'
		'fib':                         'fib'
		'signed':                      'signed'
		'unsigned':                    'unsigned'
		'unsigned_less':               'unsigned_less'
		'f32_math':                    'f32_math'
		'f64_math':                    'f64_math'
		'signed_narrow':               'signed_narrow'
		'unsigned_narrow':             'unsigned_narrow'
		'write':                       'write'
		'call_write':                  'call_write'
		'narrow_logical_shift_assign': 'narrow_logical_shift_assign'
		'labeled_loops':               'labeled_loops'
	}
	checks := '
assert.equal(e.sum(6), -3);
assert.equal(e.sum(7), 3);
assert.equal(e.fib(10), 55);
assert.equal(e.signed(-11n, 3n), -5n);
assert.equal(e.unsigned(-1n, 3n), 6148914691236517205n);
assert.equal(e.unsigned_less(-1n, 1n), 0);
assert.equal(e.unsigned_less(1n, -1n), 1);
assert.equal(e.f32_math(1.5, 2), 5);
assert.equal(e.f64_math(12.5, 2), 4.25);
assert.equal(e.signed_narrow(128), -128);
assert.equal(e.signed_narrow(255), -1);
assert.equal(e.unsigned_narrow(256), 0);
assert.equal(e.unsigned_narrow(-1), 255);
assert.equal(e.write(3), 10);
assert.equal(e.call_write(4), 11);
assert.equal(e.narrow_logical_shift_assign(), 32890);
assert.equal(e.labeled_loops(), 133);
'
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa.build_with_options(a, map[string]bool{}, &tc, ssa.BuildOptions{
			target: ssa.TargetData{ ptr_size: 4 }
		})
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.configure(exports, []string{}, '')
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'numeric_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, checks)
}

fn ssa_wasm_swap_loop() &ssa.Module {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ ptr_size: 4 }
	i32_type := m.type_store.get_int(32)
	bool_type := m.type_store.get_int(1)
	func := m.new_function('swap_loop', i32_type)
	n := m.add_value(.argument, i32_type, 'n', 0)
	m.func_add_param(func, n)
	entry := m.add_block(func, 'entry')
	header := m.add_block(func, 'header')
	body := m.add_block(func, 'body')
	done := m.add_block(func, 'done')
	zero := m.get_or_add_const(i32_type, '0')
	one := m.get_or_add_const(i32_type, '1')
	two := m.get_or_add_const(i32_type, '2')
	ten := m.get_or_add_const(i32_type, '10')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	a := m.add_instr(.phi, header, i32_type, [])
	b := m.add_instr(.phi, header, i32_type, [])
	i := m.add_instr(.phi, header, i32_type, [])
	condition := m.add_instr(.lt, header, bool_type, [i, n])
	m.add_instr(.br, header, 0, [condition, ssa.ValueID(body), ssa.ValueID(done)])
	next_i := m.add_instr(.add, body, i32_type, [i, one])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(header)])
	m.append_phi_operands(a, one, entry)
	m.append_phi_operands(a, b, body)
	m.append_phi_operands(b, two, entry)
	m.append_phi_operands(b, a, body)
	m.append_phi_operands(i, zero, entry)
	m.append_phi_operands(i, next_i, body)
	left := m.add_instr(.mul, done, i32_type, [a, ten])
	result := m.add_instr(.add, done, i32_type, [left, b])
	m.add_instr(.ret, done, 0, [result])
	// Block order differs from control-flow order; the backedge swaps both phis.
	mut function := m.funcs[func]
	function.blocks = [entry, done, body, header]
	m.funcs[func] = function
	return m
}

fn test_ssa_wasm_loop_phi_parallel_copies() {
	dir := ssa_wasm_test_dir('phi')
	defer { os.rmdir_all(dir) or {} }
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa_wasm_swap_loop()
		if production {
			optimize.optimize(mut m)
			mut has_assign := false
			for block in m.blocks {
				for id in block.instrs {
					if m.values[id].kind == .instruction {
						instruction := m.instrs[m.values[id].index]
						assert instruction.op != .phi
						has_assign = has_assign || instruction.op == .assign
					}
				}
			}
			assert has_assign
		}
		mut g := SSAGen.new(m)
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'phi_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
assert.equal(e.swap_loop(0), 12);
assert.equal(e.swap_loop(1), 21);
assert.equal(e.swap_loop(2), 12);
assert.equal(e.swap_loop(3), 21);
assert.equal(e.swap_loop(100), 12);
')
}

fn test_ssa_wasm_reports_unsupported_instruction() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ ptr_size: 4 }
	func := m.new_function('unsupported', 0)
	entry := m.add_block(func, 'entry')
	m.add_instr(.go_call, entry, 0, [])
	m.add_instr(.ret, entry, 0, [])
	mut g := SSAGen.new(m)
	g.gen() or {
		assert err.msg().contains('unsupported'), err.msg()
		assert err.msg().contains('go_call'), err.msg()
		return
	}
	assert false, 'unsupported SSA instructions must fail WebAssembly generation'
}

fn ssa_wasm_aggregate_swap_loop() &ssa.Module {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ ptr_size: 4 }
	i32_type := m.type_store.get_int(32)
	bool_type := m.type_store.get_int(1)
	pair_type := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [i32_type, i32_type]
		field_names: ['first', 'second']
	})
	ptr_pair := m.type_store.get_ptr(pair_type)
	ptr_i32 := m.type_store.get_ptr(i32_type)
	func := m.new_function('aggregate_swap', i32_type)
	n := m.add_value(.argument, i32_type, 'n', 0)
	m.func_add_param(func, n)
	entry := m.add_block(func, 'entry')
	header := m.add_block(func, 'header')
	body := m.add_block(func, 'body')
	done := m.add_block(func, 'done')
	zero := m.get_or_add_const(i32_type, '0')
	one := m.get_or_add_const(i32_type, '1')
	four := m.get_or_add_const(i32_type, '4')
	hundred := m.get_or_add_const(i32_type, '100')
	mut pairs := []ssa.ValueID{}
	for scalar in [1, 2] {
		slot := m.add_instr(.alloca, entry, ptr_pair, [])
		first := m.add_instr(.get_element_ptr, entry, ptr_i32, [slot, zero])
		second := m.add_instr(.get_element_ptr, entry, ptr_i32, [slot, four])
		m.add_instr(.store, entry, 0, [m.get_or_add_const(i32_type, scalar.str()), first])
		m.add_instr(.store, entry, 0, [
			m.get_or_add_const(i32_type, (scalar * 10).str()),
			second,
		])
		pairs << m.add_instr(.load, entry, pair_type, [slot])
	}
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	a := m.add_instr(.phi, header, pair_type, [])
	b := m.add_instr(.phi, header, pair_type, [])
	i := m.add_instr(.phi, header, i32_type, [])
	condition := m.add_instr(.lt, header, bool_type, [i, n])
	m.add_instr(.br, header, 0, [condition, ssa.ValueID(body), ssa.ValueID(done)])
	next_i := m.add_instr(.add, body, i32_type, [i, one])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(header)])
	m.append_phi_operands(a, pairs[0], entry)
	m.append_phi_operands(a, b, body)
	m.append_phi_operands(b, pairs[1], entry)
	m.append_phi_operands(b, a, body)
	m.append_phi_operands(i, zero, entry)
	m.append_phi_operands(i, next_i, body)
	slot := m.add_instr(.alloca, done, ptr_pair, [])
	m.add_instr(.store, done, 0, [a, slot])
	first_ptr := m.add_instr(.get_element_ptr, done, ptr_i32, [slot, zero])
	second_ptr := m.add_instr(.get_element_ptr, done, ptr_i32, [slot, four])
	first := m.add_instr(.load, done, i32_type, [first_ptr])
	second := m.add_instr(.load, done, i32_type, [second_ptr])
	left := m.add_instr(.mul, done, i32_type, [first, hundred])
	result := m.add_instr(.add, done, i32_type, [left, second])
	m.add_instr(.ret, done, 0, [result])
	return m
}

fn test_ssa_wasm_aggregate_phi_parallel_copies() {
	dir := ssa_wasm_test_dir('aggregate_phi')
	defer { os.rmdir_all(dir) or {} }
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa_wasm_aggregate_swap_loop()
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'aggregate_phi_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
assert.equal(e.aggregate_swap(0), 110);
assert.equal(e.aggregate_swap(1), 220);
assert.equal(e.aggregate_swap(2), 110);
assert.equal(e.aggregate_swap(3), 220);
assert.equal(e.aggregate_swap(100), 110);
')
}

fn ssa_wasm_float_remainder() &ssa.Module {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ ptr_size: 4 }
	f32_type := m.type_store.get_float(32)
	f64_type := m.type_store.get_float(64)
	for typ in [f32_type, f64_type] {
		name := if typ == f32_type { 'frem32' } else { 'frem64' }
		func := m.new_function(name, typ)
		lhs := m.add_value(.argument, typ, 'lhs', 0)
		rhs := m.add_value(.argument, typ, 'rhs', 1)
		m.func_add_param(func, lhs)
		m.func_add_param(func, rhs)
		entry := m.add_block(func, 'entry')
		rem := m.add_instr(.frem, entry, typ, [lhs, rhs])
		m.add_instr(.ret, entry, 0, [rem])
	}
	return m
}

fn test_ssa_wasm_float_remainder() {
	dir := ssa_wasm_test_dir('frem')
	defer { os.rmdir_all(dir) or {} }
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa_wasm_float_remainder()
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'frem_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
assert.equal(e.frem32(7.5, 2), 1.5);
assert.equal(e.frem32(-7.5, 2), -1.5);
assert.equal(e.frem64(7.75, 2), 1.75);
assert.equal(e.frem64(-10.25, 3), -1.25);
assert.ok(Number.isNaN(e.frem64(1, 0)));
')
}

fn test_ssa_wasm_const_array_element_width() {
	dir := ssa_wasm_test_dir('const_array')
	defer { os.rmdir_all(dir) or {} }
	mut modules := []string{cap: 2}
	for production in [false, true] {
		m, config := ssa_wasm_emit('const_array_${production}', '
const table = [u64(0xdc9f96fd1e7ec180), u64(0x0103e29f5c2b18be)]

pub fn first() u64 {
	return table[0]
}

pub fn second() u64 {
	return table[1]
}
', production)
		mut g := SSAGen.new(m)
		g.configure({
			'first':  'first'
			'second': 'second'
		}, config.init_fns, '')
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'const_array_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
assert.equal(BigInt.asUintN(64, e.first()), 15897591223523656064n);
assert.equal(BigInt.asUintN(64, e.second()), 73151193042065598n);
')
}

fn test_ssa_wasm_interface_dispatch() {
	dir := ssa_wasm_test_dir('interface')
	defer { os.rmdir_all(dir) or {} }
	mut modules := []string{cap: 2}
	for production in [false, true] {
		m, config := ssa_wasm_emit('interface_${production}', '
interface Adder {
	add(x int) int
}

struct Base {
	n int
}

fn (b Base) add(x int) int {
	return b.n + x
}

fn apply(a Adder, x int) int {
	return a.add(x)
}

pub fn probe() int {
	b := Base{
		n: 40
	}
	return apply(b, 2)
}
', production)
		mut g := SSAGen.new(m)
		g.configure({
			'probe': 'probe'
		}, config.init_fns, '')
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'interface_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
assert.equal(e.probe(), 42);
')
}

fn test_ssa_wasm_strlen_intrinsic() {
	dir := ssa_wasm_test_dir('strlen')
	defer { os.rmdir_all(dir) or {} }
	mut modules := []string{cap: 2}
	for production in [false, true] {
		m, config := ssa_wasm_emit('strlen_${production}', '
pub fn c_str_len(s &u8) int {
	return unsafe { tos2(s).len }
}
', production)
		mut g := SSAGen.new(m)
		g.configure({
			'c_str_len': 'c_str_len'
		}, config.init_fns, '')
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'strlen_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
const ptr = e.__v_alloc(6) >>> 0;
new Uint8Array(e.memory.buffer, ptr, 6).set([104, 101, 108, 108, 111, 0]);
assert.equal(e.c_str_len(ptr), 5);
const empty = e.__v_alloc(1) >>> 0;
new Uint8Array(e.memory.buffer, empty, 1).set([0]);
assert.equal(e.c_str_len(empty), 0);
')
}

fn test_ssa_wasm_function_references_and_indirect_calls() {
	dir := ssa_wasm_test_dir('indirect')
	defer { os.rmdir_all(dir) or {} }
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{ ptr_size: 4 }
		i32_type := m.type_store.get_int(32)
		i64_type := m.type_store.get_int(64)
		bool_type := m.type_store.get_int(1)
		add := m.new_function('add', i32_type)
		a := m.add_value(.argument, i32_type, 'a', 0)
		b := m.add_value(.argument, i32_type, 'b', 1)
		m.func_add_param(add, a)
		m.func_add_param(add, b)
		add_entry := m.add_block(add, 'entry')
		result := m.add_instr(.add, add_entry, i32_type, [a, b])
		m.add_instr(.ret, add_entry, 0, [result])
		// The shared builder represents stored function references as i64 values.
		ref := m.add_value(.func_ref, i64_type, 'add', add)
		caller := m.new_function('indirect_add', i32_type)
		x := m.add_value(.argument, i32_type, 'x', 0)
		m.func_add_param(caller, x)
		entry := m.add_block(caller, 'entry')
		ptr_ref := m.type_store.get_ptr(i64_type)
		slot := m.add_instr(.alloca, entry, ptr_ref, [])
		m.add_instr(.store, entry, 0, [ref, slot])
		loaded := m.add_instr(.load, entry, i64_type, [slot])
		three := m.get_or_add_const(i32_type, '3')
		called := m.add_instr(.call_indirect, entry, i32_type, [loaded, x, three])
		m.add_instr(.ret, entry, 0, [called])
		check_ref := m.new_function('reference_is_nonzero', bool_type)
		check_entry := m.add_block(check_ref, 'entry')
		zero := m.get_or_add_const(i64_type, '0')
		nonzero := m.add_instr(.ne, check_entry, bool_type, [ref, zero])
		m.add_instr(.ret, check_entry, 0, [nonzero])
		null_call := m.new_function('null_indirect_call', i32_type)
		null_entry := m.add_block(null_call, 'entry')
		null_result := m.add_instr(.call_indirect, null_entry, i32_type, [zero, three, three])
		m.add_instr(.ret, null_entry, 0, [null_result])
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.configure({
			'indirect_add':         'indirect_add'
			'reference_is_nonzero': 'reference_is_nonzero'
			'null_indirect_call':   'null_indirect_call'
		}, []string{}, '')
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'indirect_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
assert.equal(e.indirect_add(7), 10);
assert.equal(e.indirect_add(-4), -1);
assert.equal(e.reference_is_nonzero(), 1);
assert.throws(() => e.null_indirect_call(), WebAssembly.RuntimeError);
')
}

fn test_ssa_wasm_internal_shadowing_scope_lowering() {
	dir := ssa_wasm_test_dir('shadowing')
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'shadowing.v')
	os.write_file(source, '
fn scope() int {
	i := 10
	for i := 0; i < 1; i++ {}
	x := 1
	mut total := 0
	for j := 0; j < 2; j++ {
		x := j + 2
		total = total * 10 + x
	}
	return i * 1000 + total * 10 + x
}

fn post_scope() int {
	mut i := 0
	mut count := 0
	for ; i < 3; i++ {
		i := 10
		_ = i
		count++
		if count > 100 {
			break
		}
	}
	return i * 1000 + count
}

fn initializer_scope() int {
	x := 5
	mut total := 0
	{
		x := x + 1
		total = x
	}
	return total * 10 + x
}
') or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	// Source checking rejects shadowing; retain these internal lowering regressions
	// by passing the parsed, annotated tree directly to the shared SSA builder.
	tc.annotate_types()
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa.build_with_options(a, map[string]bool{}, &tc, ssa.BuildOptions{
			target: ssa.TargetData{ ptr_size: 4 }
		})
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.configure({
			'scope':             'scope'
			'post_scope':        'post_scope'
			'initializer_scope': 'initializer_scope'
		}, []string{}, '')
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'shadowing_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
assert.equal(e.scope(), 10231);
assert.equal(e.post_scope(), 3003);
assert.equal(e.initializer_scope(), 65);
')
}

fn test_ssa_wasm_module_scoped_globals_and_void_calls() {
	dir := ssa_wasm_test_dir('module_globals')
	defer { os.rmdir_all(dir) or {} }
	os.mkdir_all(os.join_path(dir, 'foo')) or { panic(err) }
	main_source := os.join_path(dir, 'main.v')
	foo_source := os.join_path(dir, 'foo', 'foo.v')
	os.write_file(main_source, '
module main
import foo
__global counter int
pub fn counters() int {
	counter = 100
	foo.bump()
	foo.bump()
	foo.bump()
	return counter * 10 + foo.get()
}
') or { panic(err) }
	os.write_file(foo_source, '
module foo
__global counter int
pub fn bump() {
	counter++
}
pub fn get() int {
	return counter
}
') or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.enable_globals = true
	mut p := parser.Parser.new(prefs)
	a := p.parse_files([foo_source, main_source])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.enable_globals = true
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	mut metadata := Gen.new(a, &tc, map[string]bool{})
	config := metadata.ssa_configuration() or { panic(err) }
	assert metadata.import_paths == ['foo'], metadata.import_paths.str()
	assert config.used_fns['foo.bump'], config.used_fns.str()
	assert config.used_fns['foo.get'], config.used_fns.str()
	assert config.source_modules[foo_source] == 'foo', config.source_modules.str()
	assert config.source_imports[main_source]['foo'] == 'foo', config.source_imports.str()
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa.build_with_options(a, config.used_fns, &tc, ssa.BuildOptions{
			target:         ssa.TargetData{ ptr_size: 4 }
			exact_used_fns: true
			source_modules: config.source_modules
			source_imports: config.source_imports
		})
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.configure(config.exports, config.init_fns, config.main_fn)
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'globals_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, 'assert.equal(e.counters(), 1003);')
}

fn test_ssa_wasm_rejects_intrinsic_function_references() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ ptr_size: 4 }
	i64_type := m.type_store.get_int(64)
	ptr_type := m.type_store.get_ptr(m.type_store.get_int(8))
	external := m.new_function('C.malloc', ptr_type)
	m.funcs[external].is_c_extern = true
	func := m.new_function('intrinsic_reference', i64_type)
	entry := m.add_block(func, 'entry')
	ref := m.add_value(.func_ref, i64_type, 'C.malloc', external)
	m.add_instr(.ret, entry, 0, [ref])
	mut g := SSAGen.new(m)
	g.gen() or {
		assert err.msg().contains('unknown function reference'), err.msg()
		assert err.msg().contains('C.malloc'), err.msg()
		return
	}
	assert false, 'external intrinsic references require an explicit WebAssembly implementation'
}

fn test_ssa_wasm_pointer_integer_casts_preserve_wasm32_bits() {
	dir := ssa_wasm_test_dir('pointer_casts')
	defer { os.rmdir_all(dir) or {} }
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{ ptr_size: 4 }
		u64_type := m.type_store.get_uint(64)
		ptr_type := m.type_store.get_ptr(m.type_store.get_int(8))
		func := m.new_function('pointer_number', u64_type)
		ptr := m.add_value(.argument, ptr_type, 'ptr', 0)
		m.func_add_param(func, ptr)
		entry := m.add_block(func, 'entry')
		number := m.add_instr(.bitcast, entry, u64_type, [ptr])
		m.add_instr(.ret, entry, 0, [number])
		round_trip := m.new_function('pointer_round_trip', u64_type)
		input := m.add_value(.argument, u64_type, 'input', 0)
		m.func_add_param(round_trip, input)
		round_entry := m.add_block(round_trip, 'entry')
		narrowed := m.add_instr(.bitcast, round_entry, ptr_type, [input])
		widened := m.add_instr(.bitcast, round_entry, u64_type, [narrowed])
		m.add_instr(.ret, round_entry, 0, [widened])
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'pointer_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
assert.equal(e.pointer_number(0x80000000), 2147483648n);
assert.equal(e.pointer_number(0xffffffff), 4294967295n);
assert.equal(e.pointer_round_trip(-1n), 4294967295n);
assert.equal(e.pointer_round_trip(4294967296n), 0n);
')
}

fn test_ssa_wasm_signed_integer_constant_casts_keep_comparison_sign() {
	dir := ssa_wasm_test_dir('signed_constant_casts')
	defer { os.rmdir_all(dir) or {} }
	source := '
pub fn less(x u32) bool {
	return i64(u64(9223372036854775808)) < x
}

pub fn greater(x u32) bool {
	return x > i64(u64(0x8000_0000_0000_0000))
}

pub fn unsigned_again() u64 {
	return u64(i64(u64(0xffff_ffff_ffff_ffff)))
}
'
	for production in [false, true] {
		m, config := ssa_wasm_emit('signed_constant_comparisons', source, production)
		mut g := SSAGen.new(m)
		g.configure(config.exports, config.init_fns, config.main_fn)
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'comparisons_${production}.wasm')
		g.write(path) or { panic(err) }
		assert_ssa_wasm_execution([path], '
assert.equal(e.less(0), 1);
assert.equal(e.less(0xffffffff), 1);
assert.equal(e.greater(0), 1);
assert.equal(e.greater(0xffffffff), 1);
assert.equal(BigInt.asUintN(64, e.unsigned_again()), 0xffffffffffffffffn);
')
	}
}

fn test_ssa_wasm_imported_function_value_keeps_its_definition() {
	dir := ssa_wasm_test_dir('imported_fn_ref')
	defer { os.rmdir_all(dir) or {} }
	os.mkdir_all(os.join_path(dir, 'foo')) or { panic(err) }
	main_source := os.join_path(dir, 'main.v')
	foo_source := os.join_path(dir, 'foo', 'foo.v')
	os.write_file(main_source, '
module main
import foo as helper
pub fn invoke(value int) int {
	callback := helper.add
	return callback(value)
}
') or { panic(err) }
	os.write_file(foo_source, '
module foo
pub fn add(value int) int {
	return value + 7
}
') or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_files([foo_source, main_source])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	mut metadata := Gen.new(a, &tc, map[string]bool{})
	config := metadata.ssa_configuration() or { panic(err) }
	assert config.used_fns['foo.add'], config.used_fns.str()
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa.build_with_options(a, config.used_fns, &tc, ssa.BuildOptions{
			target:         ssa.TargetData{ ptr_size: 4 }
			exact_used_fns: true
			source_modules: config.source_modules
			source_imports: config.source_imports
		})
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.configure(config.exports, config.init_fns, config.main_fn)
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'imported_fn_ref_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, '
assert.equal(e.invoke(3), 10);
assert.equal(e.invoke(-7), 0);
')
}

// Arrays of primitive elements lower end to end on wasm: literals, init,
// index load/store, push, slice, and for-in. The pipeline below matches the
// driver's wasm path, including the transform pass that rewrites `<<` into a
// push call and `[]int{}` into `__new_array_noscan`; without both, the
// construct silently miscompiles instead of failing.
fn test_ssa_wasm_primitive_arrays() {
	dir := ssa_wasm_test_dir('arrays')
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'arrays.v')
	os.write_file(source, '
module main

pub fn arr_sum() int {
	mut total := 0
	a := [1, 2, 3]
	for x in a {
		total += x
	}
	return total
}

pub fn arr_push_len() int {
	mut b := []int{}
	b << 4
	b << 5
	return b.len * 100 + b[0] * 10 + b[1]
}

pub fn arr_index_assign() int {
	mut c := [10, 20, 30]
	c[1] = 99
	return c[0] + c[1] + c[2]
}

pub fn arr_slice_sum() int {
	a := [1, 2, 3, 4]
	s := a[1..3]
	return s.len * 100 + s[0] * 10 + s[1]
}

pub fn arr_init_fill() int {
	z := []int{len: 4, init: 7}
	return z.len * 100 + z[0] * 10 + z[3]
}

pub fn arr_floats() int {
	a := [1.5, 2.5]
	mut t := 0.0
	for x in a {
		t += x
	}
	return int(t * 10)
}

pub fn arr_bools() int {
	a := [true, false, true]
	mut n := 0
	for x in a {
		if x {
			n++
		}
	}
	return n
}

pub fn arr_bytes() int {
	a := [u8(7), u8(8)]
	return int(a[0]) * 10 + int(a[1])
}
') or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	mut ta := a
	transform.transform(mut ta, &tc)
	exports := {
		'arr_sum':          'arr_sum'
		'arr_push_len':     'arr_push_len'
		'arr_index_assign': 'arr_index_assign'
		'arr_slice_sum':    'arr_slice_sum'
		'arr_init_fill':    'arr_init_fill'
		'arr_floats':       'arr_floats'
		'arr_bools':        'arr_bools'
		'arr_bytes':        'arr_bytes'
	}
	checks := '
assert.equal(e.arr_sum(), 6);
assert.equal(e.arr_push_len(), 245);
assert.equal(e.arr_index_assign(), 139);
assert.equal(e.arr_slice_sum(), 223);
assert.equal(e.arr_init_fill(), 477);
assert.equal(e.arr_floats(), 40);
assert.equal(e.arr_bools(), 2);
assert.equal(e.arr_bytes(), 78);
'
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa.build_with_options(ta, map[string]bool{}, &tc, ssa.BuildOptions{
			target: ssa.TargetData{ ptr_size: 4 }
		})
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.configure(exports, []string{}, '')
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'arrays_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, checks)
}

fn test_ssa_wasm_structs_options_results() {
	dir := ssa_wasm_test_dir('aggregates')
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'aggregates.v')
	os.write_file(source, '
module main

struct Point {
mut:
	x int
	y int
}

struct Name {
	text string
}

struct Labelled {
	name Name
	id   int
}

fn make_point(a int, b int) Point {
	return Point{
		x: a,
		y: b
	}
}

fn (mut p Point) shift(dx int) {
	p.x += dx
}

fn label() Labelled {
	return Labelled{
		name: Name{
			text: "v"
		},
		id:   7
	}
}

fn find(ok bool) ?int {
	if ok {
		return 42
	}
	return none
}

fn find_point(ok bool) ?Point {
	if ok {
		return Point{
			x: 42,
			y: 0
		}
	}
	return none
}

fn parse(s string) !int {
	n := s.len
	if n == 0 {
		return error("empty")
	}
	return n
}

pub fn struct_literal() int {
	p := Point{
		x: 3,
		y: 4
	}
	return p.x * 10 + p.y
}

pub fn struct_param_and_return() int {
	q := make_point(5, 6)
	return q.x + q.y
}

pub fn struct_mut_method() int {
	mut p := Point{
		x: 1,
		y: 0
	}
	p.shift(4)
	return p.x * 10 + p.y
}

pub fn struct_equality() int {
	a := make_point(1, 2)
	b := make_point(1, 2)
	c := make_point(1, 3)
	mut r := 0
	if a == b {
		r += 10
	}
	if a == c {
		r += 1
	}
	return r
}

pub fn nested_struct_and_string() int {
	l := label()
	return l.id * 10 + l.name.text.len
}

pub fn option_or() int {
	a := find(true) or { -1 }
	b := find(false) or { -2 }
	return a * 10 + b
}

pub fn option_struct() int {
	p := find_point(true) or { Point{
		x: 0,
		y: 0
	} }
	return p.x
}

pub fn result_ok() int {
	return parse("abcd") or { -1 }
}

fn parse_i64(n i64) !i64 {
 return n
}

pub fn result_i64_ok() i64 {
 return parse_i64(9) or { i64(-1) }
}

pub fn result_err() int {
	return parse("") or { -9 }
}

fn require_value(ok bool) ! {
	if !ok {
		return error("missing")
	}
}

pub fn result_void_ok() int {
	require_value(true) or { return -1 }
	return 10
}

pub fn result_void_err() int {
	require_value(false) or { return -2 }
	return 20
}

pub fn array_growth_keeps_values() int {
	mut a := []int{}
	for i in 0 .. 64 {
		a << i
	}
	mut sum := 0
	for i, x in a {
		if x != i {
			return -1
		}
		sum += x
	}
	return sum
}

pub fn array_alloc_free_cycles() int {
	mut checksum := 0
	for i in 0 .. 50 {
		mut a := []int{}
		for j in 0 .. 8 {
			a << i + j
		}
		checksum += a[7]
	}
	return checksum
}

pub fn option_in_and_guard() int {
	mut total := 0
	for i in 0 .. 3 {
		if v := find(i > 0) {
			total += v
		}
	}
	return total
}
') or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	mut ta := a
	transform.transform(mut ta, &tc)
	exports := {
		'struct_literal':            'struct_literal'
		'struct_param_and_return':   'struct_param_and_return'
		'struct_mut_method':         'struct_mut_method'
		'struct_equality':           'struct_equality'
		'nested_struct_and_string':  'nested_struct_and_string'
		'option_or':                 'option_or'
		'option_struct':             'option_struct'
		'result_ok':                 'result_ok'
		'result_i64_ok':             'result_i64_ok'
		'result_err':                'result_err'
		'result_void_ok':            'result_void_ok'
		'result_void_err':           'result_void_err'
		'array_growth_keeps_values': 'array_growth_keeps_values'
		'array_alloc_free_cycles':   'array_alloc_free_cycles'
		'option_in_and_guard':       'option_in_and_guard'
	}
	checks := '
assert.equal(e.struct_literal(), 34);
assert.equal(e.struct_param_and_return(), 11);
assert.equal(e.struct_mut_method(), 50);
assert.equal(e.struct_equality(), 10);
assert.equal(e.nested_struct_and_string(), 71);
assert.equal(e.option_or(), 418);
assert.equal(e.option_struct(), 42);
assert.equal(e.result_ok(), 4);
assert.equal(e.result_i64_ok(), 9n);
assert.equal(e.result_err(), -9);
assert.equal(e.result_void_ok(), 10);
assert.equal(e.result_void_err(), -2);
assert.equal(e.array_growth_keeps_values(), 2016);
assert.equal(e.array_alloc_free_cycles(), 1575);
assert.equal(e.option_in_and_guard(), 84);
'
	mut modules := []string{cap: 2}
	for production in [false, true] {
		mut m := ssa.build_with_options(ta, map[string]bool{}, &tc, ssa.BuildOptions{
			target: ssa.TargetData{ ptr_size: 4 }
		})
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.configure(exports, []string{}, '')
		g.gen() or { panic(err) }
		path := os.join_path(dir, 'aggregates_${production}.wasm')
		g.write(path) or { panic(err) }
		modules << path
	}
	assert_ssa_wasm_execution(modules, checks)
}

// The bump allocator reclaims a block only when it is the most recent
// allocation: freeing the top block and allocating again reuses its address,
// while freeing a block below the top leaves the heap pointer alone. The
// C.malloc/C.free declarations reach the backend's allocator intrinsics with
// the real allocation pointer, which array frees do not pass on wasm.
fn test_ssa_wasm_malloc_free_reclaims_only_the_top_block() {
	dir := ssa_wasm_test_dir('free_reuse')
	defer { os.rmdir_all(dir) or {} }
	m, config := ssa_wasm_emit('free_reuse_module', '
fn C.malloc(n int) voidptr
fn C.free(p voidptr)
fn C.realloc(p voidptr, n int) voidptr

pub fn alloc_free_reuses_top() int {
	p := C.malloc(64)
	C.free(p)
	q := C.malloc(64)
	r := if p == q { 1 } else { 0 }
	C.free(q)
	return r
}

pub fn alloc_free_below_top_keeps() int {
	p := C.malloc(64)
	q := C.malloc(64)
	C.free(p)
	r := C.malloc(64)
	ok := if r != p && r != q { 1 } else { 0 }
	C.free(q)
	C.free(r)
	return ok
}

pub fn realloc_keeps_prefix() int {
	p := C.malloc(16)
	mut ok := 1
	unsafe {
		mut b := &u8(p)
		for i in 0 .. 16 {
			b[i] = u8(i + 1)
		}
	}
	q := C.realloc(p, 64)
	unsafe {
		mut c := &u8(q)
		for i in 0 .. 16 {
			if c[i] != u8(i + 1) {
				ok = 0
			}
		}
	}
	r := C.realloc(q, 8)
	unsafe {
		mut d := &u8(r)
		for i in 0 .. 8 {
			if d[i] != u8(i + 1) {
				ok = 0
			}
		}
	}
	C.free(r)
	return ok
}
', false)
	mut g := SSAGen.new(m)
	g.configure(config.exports, config.init_fns, config.main_fn)
	g.gen() or { panic(err) }
	path := os.join_path(dir, 'free_reuse.wasm')
	g.write(path) or { panic(err) }
	assert_ssa_wasm_execution([path], '
assert.equal(e.alloc_free_reuses_top(), 1);
assert.equal(e.alloc_free_below_top_keeps(), 1);
assert.equal(e.realloc_keeps_prefix(), 1);
')
}

// Each expectation is a value measured from a native build of the same
// expression, because `string.int()` is defined by strconv.common_parse_int and
// the wasm stub the builder generates for it has to reproduce it.
fn test_ssa_wasm_string_int_table() {
	for production in [false, true] {
		dir := ssa_wasm_test_dir('strint_table_${production}')
		defer {
			os.rmdir_all(dir) or {}
		}
		cases := ['', 'a', 'ab', '12', '42', '-7', '007', '0x', '0xg', '0xff', '0b101', '0o17',
			'+9', '1a', 'a1', '9999999999']
		expected := [0, 0, 0, 12, 42, -7, 7, 0, 0, 255, 5, 15, 9, 1, 0, 2147483647]
		mut src := ['module main', '']
		mut exports := map[string]string{}
		mut checks := []string{}
		for i, c in cases {
			name := 'case_${i}'
			src << 'pub fn ${name}() int {'
			src << "\treturn '${c}'.int()"
			src << '}'
			src << ''
			exports[name] = name
			checks << 'assert.equal(e.${name}(), ${expected[i]});'
		}
		path := os.join_path(dir, 'table.v')
		os.write_file(path, src.join('\n')) or { panic(err) }
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		_ = tc.check_semantics_opt(false)
		assert tc.errors.len == 0, tc.errors.str()
		tc.annotate_types()
		mut ta := a
		transform.transform(mut ta, &tc)
		mut m := ssa.build_with_options(ta, map[string]bool{}, &tc, ssa.BuildOptions{
			target: ssa.TargetData{ ptr_size: 4 }
		})
		if production {
			optimize.optimize(mut m)
		}
		mut g := SSAGen.new(m)
		g.configure(exports, []string{}, '')
		g.gen() or { panic(err) }
		wasm := os.join_path(dir, 'table.wasm')
		g.write(wasm) or { panic(err) }
		assert_ssa_wasm_execution([wasm], checks.join('\n'))
	}
}

// Regression: string.int() on an unparseable input must yield 0, the documented
// V behaviour. On wasm the builder generates its own body for string.int, so the
// real builtin.string.int() is never materialised and this used to return 540.
fn test_ssa_wasm_string_int_rejects_non_numeric() {
	dir := ssa_wasm_test_dir('strint')
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'strint.v')
	// The literals must sit in this module: the builder's own stub is what
	// lowers `.int()`, so a test driven only from JS would pass green.
	os.write_file(source, '
module main

pub fn literal_int() int {
	return "ab".int()
}

pub fn literal_valid() int {
	return "42".int()
}
') or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	mut ta := a
	transform.transform(mut ta, &tc)
	mut m := ssa.build_with_options(ta, map[string]bool{}, &tc, ssa.BuildOptions{
		target: ssa.TargetData{ ptr_size: 4 }
	})
	mut g := SSAGen.new(m)
	g.configure({
		'literal_int':   'literal_int'
		'literal_valid': 'literal_valid'
	}, []string{}, '')
	g.gen() or { panic(err) }
	path := os.join_path(dir, 'strint.wasm')
	g.write(path) or { panic(err) }
	assert_ssa_wasm_execution([path], '
assert.equal(e.literal_valid(), 42);
// "ab" must parse as 0.
assert.equal(e.literal_int(), 0);
')
}

// ssa_wasm_emit runs the driver's wasm pipeline for `source`: parse, check,
// annotate, transform, then the backend's own metadata pass and SSA. It returns
// the module and its configuration together, so a test can assert on what the
// frontend resolved and on the bytes the backend emitted for it.
fn ssa_wasm_emit(name string, source string, production bool) (&ssa.Module, SSAConfiguration) {
	dir := ssa_wasm_test_dir(name)
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, '${name}.v')
	os.write_file(path, source) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	transform.transform(mut a, &tc)
	mut metadata := Gen.new(a, &tc, map[string]bool{})
	config := metadata.ssa_configuration() or { panic(err) }
	mut m := ssa.build_with_options(a, map[string]bool{}, &tc, ssa.BuildOptions{
		target: ssa.TargetData{ ptr_size: 4 }
	})
	if production {
		optimize.optimize(mut m)
	}
	return m, config
}

// WasmReader walks the sections of an emitted `.wasm` module. There is no wasm
// runtime on this host, so the import tests assert on the module's own bytes
// rather than on an instantiated module.
struct WasmReader {
mut:
	bytes []u8
	pos   int
}

fn (mut r WasmReader) leb() int {
	mut n := 0
	mut shift := 0
	for {
		b := r.bytes[r.pos]
		r.pos++
		n |= (int(b) & 0x7f) << shift
		shift += 7
		if b & 0x80 == 0 {
			break
		}
	}
	return n
}

fn (mut r WasmReader) name() string {
	len := r.leb()
	mut out := ''
	for _ in 0 .. len {
		out += r.bytes[r.pos].ascii_str()
		r.pos++
	}
	return out
}

// wasm_imports maps every `module.name` the import section declares to its type
// index.
fn wasm_imports(bytes []u8) map[string]int {
	mut out := map[string]int{}
	mut r := WasmReader{
		bytes: bytes
		pos:   8
	}
	for r.pos + 2 <= bytes.len {
		id := bytes[r.pos]
		r.pos++
		size := r.leb()
		end := r.pos + size
		if id == 2 {
			mut count := r.leb()
			for _ in 0 .. count {
				module := r.name()
				name := r.name()
				kind := r.bytes[r.pos]
				r.pos++
				if kind != 0 {
					continue
				}
				out['${module}.${name}'] = r.leb()
			}
		}
		r.pos = end
	}
	return out
}

// wasm_type_at decodes the `(params) -> (results)` signature registered at
// `index`, so a test can check the shape of an import rather than only its name.
fn wasm_type_at(bytes []u8, index int) ([]u8, []u8) {
	mut params := []u8{}
	mut results := []u8{}
	mut r := WasmReader{
		bytes: bytes
		pos:   8
	}
	for r.pos + 2 <= bytes.len {
		id := bytes[r.pos]
		r.pos++
		size := r.leb()
		end := r.pos + size
		if id == 1 {
			mut count := r.leb()
			for idx in 0 .. count {
				if r.bytes[r.pos] != 0x60 {
					break
				}
				r.pos++
				nparams := r.leb()
				mut ps := []u8{}
				for _ in 0 .. nparams {
					ps << r.bytes[r.pos]
					r.pos++
				}
				nresults := r.leb()
				mut rs := []u8{}
				for _ in 0 .. nresults {
					rs << r.bytes[r.pos]
					r.pos++
				}
				if idx == index {
					params = ps.clone()
					results = rs.clone()
				}
			}
		}
		r.pos = end
	}
	return params, results
}

// A `@[wasm_import_namespace]` declaration becomes a real module import, and the
// signature it spells in V types is the one the host sees. The module carries no
// other import here, which also shows an unused declaration is not emitted.
fn test_ssa_wasm_declared_import_becomes_a_module_import() {
	// The attribute value is double quoted so the source can stay a plain literal.
	source := '
@[wasm_import_namespace: "wasi_snapshot_preview1"]
fn WASM.random_get(buf &u8, buf_len i64) int

@[wasm_import_namespace: "test"]
fn WASM.unused(buf &u8) int

pub fn seeded(n int) int {
	mut first := u8(0)
	WASM.random_get(&first, i64(n) * 8)
	return int(first)
}
'
	for production in [false, true] {
		m, config := ssa_wasm_emit('declared_import', source, production)
		assert config.imports.len == 2, config.imports.str()
		mut found := false
		for imp in config.imports {
			if imp.name != 'random_get' {
				assert imp.namespace == 'test', imp.namespace
				assert imp.params == [valtype_i32], imp.params.str()
				continue
			}
			assert imp.namespace == 'wasi_snapshot_preview1', imp.namespace
			assert imp.params == [valtype_i32, valtype_i64], imp.params.str()
			assert imp.results == [valtype_i32], imp.results.str()
			found = true
		}
		assert found, config.imports.str()
		mut g := SSAGen.new(m)
		g.configure(config.exports, config.init_fns, config.main_fn)
		g.declare_imports(config.imports)
		g.gen() or { panic(err) }
		imports := wasm_imports(g.mod.compile())
		type_idx := imports['wasi_snapshot_preview1.random_get'] or {
			assert false, 'import section: ${imports}'
			-1
		}
		params, results := wasm_type_at(g.mod.compile(), type_idx)
		assert params == [u8(0x7f), 0x7e], params.str()
		assert results == [u8(0x7f)], results.str()
		// The host sees only what the compiled code calls.
		assert imports.len == 1, imports.str()
	}
}

// The mapping is a single value per parameter, so a signature the backend cannot
// express is refused instead of silently producing an import the host cannot
// satisfy.
fn test_ssa_wasm_refuses_an_unmappable_import_signature() {
	source := '
@[wasm_import_namespace: "wasi_snapshot_preview1"]
fn WASM.fd_write(fd int, iovs [4]u8, iovs_len uint, ret &uint) int

pub fn report() int {
	mut n := uint(0)
	chunk := [u8(1), 2, 3, 4]!
	return WASM.fd_write(1, chunk, 4, &n) + int(n)
}
'
	dir := ssa_wasm_test_dir('unmappable_import')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'unmappable_import.v')
	os.write_file(path, source) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	assert tc.errors.len == 0, tc.errors.str()
	tc.annotate_types()
	transform.transform(mut a, &tc)
	mut metadata := Gen.new(a, &tc, map[string]bool{})
	metadata.ssa_configuration() or {
		// The message names the declaration the way source spells it.
		assert err.msg().contains('wasi_snapshot_preview1.fd_write'), err.msg()
		assert err.msg().contains('iovs'), err.msg()
		assert err.msg().contains('[4]u8'), err.msg()
		return
	}
	assert false, 'an import parameter with no wasm value type must be refused'
}

// wasm_load_op_at_offset returns the opcode of a memory load whose static byte
// offset is `offset`, or 0 when the code has no such load. Load encodings are
// `opcode align offset`, and the array header's offsets are all single-byte LEBs.
fn wasm_load_op_at_offset(code []u8, offset u8) u8 {
	for i in 0 .. code.len - 2 {
		if code[i + 2] != offset { continue }
		match code[i] {
			0x28, 0x29, 0x2c, 0x2d, 0x2e, 0x2f { return code[i] }
			else {}
		}
	}
	return 0
}

// The inlined array_get header load must use the declared type of field 5. On
// wasm32 `int` is i32, so an i64.load here reads past the 24-byte array header.
fn test_ssa_wasm_array_get_loads_element_size_at_declared_width() {
	m, config := ssa_wasm_emit('array_get_load_width', '
pub fn sum_i32(n int) i32 {
	mut a := []i32{len: n}
	for i in 0 .. n {
		a[i] = i
	}
	mut s := i32(0)
	for i in 0 .. n {
		s += a[i]
	}
	return s
}
', false)
	mut g := SSAGen.new(m)
	g.configure(config.exports, config.init_fns, config.main_fn)
	g.gen() or { panic(err) }
	mut found := false
	for f in g.mod.funcs {
		op := wasm_load_op_at_offset(f.code, 20)
		if op == 0 { continue }
		found = true
		assert op == 0x28, 'element_size at byte offset 20 must be an i32.load (0x28), got opcode ${op}'
	}
	assert found, 'no load at the element_size offset 20 was emitted'
}

// fd_write and proc_exit have no V declaration at all: the backend synthesises
// print bodies that call C.write and exit, so those two imports must keep coming
// out exactly as they did before declared imports existed.
fn test_ssa_wasm_keeps_the_synthesised_wasi_imports() {
	source := '
fn main() {
	println("hello")
	exit(3)
}
'
	m, config := ssa_wasm_emit('synthesised_imports', source, false)
	mut g := SSAGen.new(m)
	g.configure(config.exports, config.init_fns, config.main_fn)
	g.gen() or { panic(err) }
	bytes := g.mod.compile()
	imports := wasm_imports(bytes)
	write_idx := imports['wasi_snapshot_preview1.fd_write'] or {
		assert false, 'fd_write: ${imports}'
		-1
	}
	exit_idx := imports['wasi_snapshot_preview1.proc_exit'] or {
		assert false, 'proc_exit: ${imports}'
		-1
	}
	params, results := wasm_type_at(bytes, write_idx)
	assert params == [u8(0x7f), 0x7f, 0x7f, 0x7f], params.str()
	assert results == [u8(0x7f)], results.str()
	exit_params, exit_results := wasm_type_at(bytes, exit_idx)
	assert exit_params == [u8(0x7f)], exit_params.str()
	assert exit_results.len == 0, exit_results.str()
	assert imports.len == 2, imports.str()
}

// A call to a declared import keeps the whole module valid alongside the
// synthesised WASI pair, so both imports coexist in one module.
fn test_ssa_wasm_declared_import_and_synthesised_imports_coexist() {
	source := '
@[wasm_import_namespace: "wasi_snapshot_preview1"]
fn WASM.random_get(buf &u8, buf_len i64) int

pub fn seeded(n int) int {
	mut first := u8(0)
	WASM.random_get(&first, i64(n) * 8)
	println(int(first))
	return int(first)
}
'
	m, config := ssa_wasm_emit('mixed_imports', source, true)
	mut g := SSAGen.new(m)
	g.configure(config.exports, config.init_fns, config.main_fn)
	g.declare_imports(config.imports)
	g.gen() or { panic(err) }
	imports := wasm_imports(g.mod.compile())
	assert 'wasi_snapshot_preview1.random_get' in imports, imports.str()
	assert 'wasi_snapshot_preview1.fd_write' in imports, imports.str()
	assert imports.len == 2, imports.str()
}
