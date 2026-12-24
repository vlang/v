module wasm

// ssa_gen_edges_test.v drives SSAGen with SSA modules built by hand, for
// instructions and call shapes that V source either cannot spell or lowers
// differently: f32 constants, integer negation, multi-way switches, heap
// allocation, aggregate selects, C string literals, declared-import calls,
// wide memcmp/strlen results, abort, math.bits intrinsics, start-only modules,
// the unconfigured default mode, and the generator's error paths.
// Each case executes the emitted module under node where a value can be
// observed, so a branch is covered only when it computed the right answer.

import os
import v.ssa

fn edge_ssa() &ssa.Module {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ ptr_size: 4 }
	return m
}

fn edge_has(haystack []u8, needle []u8) bool {
	if needle.len == 0 {
		return true
	}
	for i in 0 .. haystack.len {
		if i + needle.len > haystack.len {
			break
		}
		mut ok := true
		for j in 0 .. needle.len {
			if haystack[i + j] != needle[j] {
				ok = false
				break
			}
		}
		if ok {
			return true
		}
	}
	return false
}

// edge_section_body returns the raw bytes of the wasm section with the given id.
fn edge_section_body(bytes []u8, id u8) []u8 {
	mut pos := 8
	for pos + 2 <= bytes.len {
		sid := bytes[pos]
		pos++
		mut size := 0
		mut shift := 0
		for {
			b := bytes[pos]
			pos++
			size |= (int(b) & 0x7f) << shift
			shift += 7
			if b & 0x80 == 0 {
				break
			}
		}
		end := pos + size
		if sid == id {
			return bytes[pos..end]
		}
		pos = end
	}
	return []u8{}
}

// edge_export_names lists the names in the module's export section.
fn edge_export_names(bytes []u8) []string {
	body := edge_section_body(bytes, 7)
	mut names := []string{}
	mut pos := 0
	mut count := 0
	mut shift := 0
	for {
		b := body[pos]
		pos++
		count |= (int(b) & 0x7f) << shift
		shift += 7
		if b & 0x80 == 0 {
			break
		}
	}
	for _ in 0 .. count {
		mut len := 0
		shift = 0
		for {
			b := body[pos]
			pos++
			len |= (int(b) & 0x7f) << shift
			shift += 7
			if b & 0x80 == 0 {
				break
			}
		}
		mut name := ''
		for _ in 0 .. len {
			name += body[pos].ascii_str()
			pos++
		}
		names << name
		pos++ // export kind
		for {
			b := body[pos]
			pos++
			if b & 0x80 == 0 {
				break
			}
		}
	}
	return names
}

fn edge_compile(m &ssa.Module, exports map[string]string, init_fns []string, main_fn string) ![]u8 {
	mut g := SSAGen.new(m)
	g.configure(exports, init_fns, main_fn)
	g.gen()!
	return g.mod.compile()
}

fn edge_compile_imports(m &ssa.Module, exports map[string]string, imports []WasmImport) ![]u8 {
	mut g := SSAGen.new(m)
	g.configure(exports, []string{}, '')
	g.declare_imports(imports)
	g.gen()!
	return g.mod.compile()
}

fn edge_compile_bits(m &ssa.Module, exports map[string]string, bits map[string]u8) ![]u8 {
	mut g := SSAGen.new(m)
	g.configure(exports, []string{}, '')
	g.declare_bits_intrinsics(bits)
	g.gen()!
	return g.mod.compile()
}

// edge_error returns the message gen() failed with, or '' when it succeeded.
fn edge_error(m &ssa.Module, exports map[string]string, init_fns []string, main_fn string) string {
	edge_compile(m, exports, init_fns, main_fn) or { return err.msg() }
	return ''
}

// edge_node_with_imports runs a module under node. `prelude` runs before
// instantiation, `imports` is the JS import object, and `checks` runs after
// the instance exists as `e`.
fn edge_node_with_imports(name string, bytes []u8, prelude string, imports string, checks string) {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> node unavailable; skipping ${name} execution')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'wasm_edge_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	wasm_path := os.join_path(dir, '${name}.wasm')
	os.write_file_array(wasm_path, bytes) or { panic(err) }
	runner := os.join_path(dir, 'check.mjs')
	os.write_file(runner, "import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
const bytes = readFileSync(process.argv[2]);
assert.ok(WebAssembly.validate(bytes));
${prelude}
const { instance } = await WebAssembly.instantiate(bytes, ${imports});
const e = instance.exports;
${checks}
") or { panic(err) }
	res := os.exec([node, runner, wasm_path])
	assert res.exit_code == 0, res.output
}

fn edge_node(name string, bytes []u8, checks string) {
	edge_node_with_imports(name, bytes, '', '{}', checks)
}

fn test_ssa_wasm_float32_constant_uses_f32_const() ! {
	mut m := edge_ssa()
	f32_t := m.type_store.get_float(32)
	fid := m.new_function('half', f32_t)
	entry := m.add_block(fid, 'entry')
	half := m.get_or_add_const(f32_t, '0.5')
	m.add_instr(.ret, entry, 0, [half])
	bytes := edge_compile(m, {
		'half': 'half'
	}, [], '')!
	// f32.const 0.5: opcode followed by the little-endian IEEE-754 bits.
	assert edge_has(bytes, [u8(0x43), 0x00, 0x00, 0x00, 0x3f])
	edge_node('f32_const', bytes, 'assert.equal(e.half(), 0.5);')
}

fn test_ssa_wasm_negation_lowers_integer_and_float() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	f64_t := m.type_store.get_float(64)
	neg_int := m.new_function('neg_int', i32_t)
	x := m.add_value(.argument, i32_t, 'x', 0)
	m.func_add_param(neg_int, x)
	ie := m.add_block(neg_int, 'entry')
	ri := m.add_instr(.neg, ie, i32_t, [x])
	m.add_instr(.ret, ie, 0, [ri])
	neg_float := m.new_function('neg_float', f64_t)
	y := m.add_value(.argument, f64_t, 'y', 0)
	m.func_add_param(neg_float, y)
	fe := m.add_block(neg_float, 'entry')
	rf := m.add_instr(.neg, fe, f64_t, [y])
	m.add_instr(.ret, fe, 0, [rf])
	bytes := edge_compile(m, {
		'neg_int':   'neg_int'
		'neg_float': 'neg_float'
	}, [], '')!
	edge_node('neg', bytes, 'assert.equal(e.neg_int(5), -5);
assert.equal(e.neg_int(-7), 7);
assert.equal(e.neg_float(2.5), -2.5);')
}

fn test_ssa_wasm_switch_lowers_case_comparisons() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	i64_t := m.type_store.get_int(64)
	pick := m.new_function('pick', i32_t)
	n := m.add_value(.argument, i32_t, 'n', 0)
	m.func_add_param(pick, n)
	entry := m.add_block(pick, 'entry')
	case0 := m.add_block(pick, 'case0')
	case1 := m.add_block(pick, 'case1')
	fallback := m.add_block(pick, 'fallback')
	c0 := m.get_or_add_const(i32_t, '0')
	c1 := m.get_or_add_const(i32_t, '1')
	ten := m.get_or_add_const(i32_t, '10')
	twenty := m.get_or_add_const(i32_t, '20')
	thirty := m.get_or_add_const(i32_t, '30')
	m.add_instr(.switch_, entry, 0, [n, ssa.ValueID(fallback), c0, ssa.ValueID(case0), c1,
		ssa.ValueID(case1)])
	m.add_instr(.ret, case0, 0, [ten])
	m.add_instr(.ret, case1, 0, [twenty])
	m.add_instr(.ret, fallback, 0, [thirty])
	// A 64-bit scrutinee selects the i64 comparison opcode.
	pick_wide := m.new_function('pick_wide', i32_t)
	w := m.add_value(.argument, i64_t, 'n', 0)
	m.func_add_param(pick_wide, w)
	wentry := m.add_block(pick_wide, 'entry')
	wcase := m.add_block(pick_wide, 'wide_case')
	wfallback := m.add_block(pick_wide, 'wide_fallback')
	wc := m.get_or_add_const(i64_t, '7')
	m.add_instr(.switch_, wentry, 0, [w, ssa.ValueID(wfallback), wc, ssa.ValueID(wcase)])
	m.add_instr(.ret, wcase, 0, [ten])
	m.add_instr(.ret, wfallback, 0, [thirty])
	bytes := edge_compile(m, {
		'pick':      'pick'
		'pick_wide': 'pick_wide'
	}, [], '')!
	edge_node('switch', bytes, 'assert.equal(e.pick(0), 10);
assert.equal(e.pick(1), 20);
assert.equal(e.pick(5), 30);
assert.equal(e.pick_wide(7n), 10);
assert.equal(e.pick_wide(8n), 30);')
}

fn test_ssa_wasm_heap_alloc_returns_a_writable_pointer() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	ptr_t := m.type_store.get_ptr(i32_t)
	fid := m.new_function('alloc_and_store', i32_t)
	entry := m.add_block(fid, 'entry')
	slot := m.add_instr(.heap_alloc, entry, ptr_t, [])
	seven := m.get_or_add_const(i32_t, '7')
	m.add_instr(.store, entry, 0, [seven, slot])
	loaded := m.add_instr(.load, entry, i32_t, [slot])
	m.add_instr(.ret, entry, 0, [loaded])
	bytes := edge_compile(m, {
		'alloc_and_store': 'alloc_and_store'
	}, [], '')!
	edge_node('heap_alloc', bytes, 'assert.equal(e.alloc_and_store(), 7);')
}

fn test_ssa_wasm_aggregate_select_copies_the_chosen_struct() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	bool_t := m.type_store.get_int(1)
	pair := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [i32_t, i32_t]
		field_names: ['a', 'b']
	})
	fid := m.new_function('choose', pair)
	c := m.add_value(.argument, bool_t, 'c', 0)
	pa := m.add_value(.argument, pair, 'a', 0)
	pb := m.add_value(.argument, pair, 'b', 0)
	m.func_add_param(fid, c)
	m.func_add_param(fid, pa)
	m.func_add_param(fid, pb)
	entry := m.add_block(fid, 'entry')
	sel := m.add_instr(.select, entry, pair, [c, pa, pb])
	m.add_instr(.ret, entry, 0, [sel])
	bytes := edge_compile(m, {
		'choose': 'choose'
	}, [], '')!
	edge_node('aggregate_select', bytes, '
function writePair(a, b) {
  const p = e.__v_alloc(8) >>> 0;
  const view = new DataView(e.memory.buffer);
  view.setInt32(p, a, true);
  view.setInt32(p + 4, b, true);
  return p;
}
const out = e.__v_alloc(8) >>> 0;
e.choose(1, writePair(3, 4), writePair(5, 6), out);
let view = new DataView(e.memory.buffer);
assert.equal(view.getInt32(out, true), 3);
assert.equal(view.getInt32(out + 4, true), 4);
e.choose(0, writePair(3, 4), writePair(5, 6), out);
view = new DataView(e.memory.buffer);
assert.equal(view.getInt32(out, true), 5);
assert.equal(view.getInt32(out + 4, true), 6);')
}

fn test_ssa_wasm_c_string_literals_share_their_text() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	first := m.new_function('first', i32_t)
	fe := m.add_block(first, 'entry')
	f := m.add_value(.c_string_literal, i32_t, 'shared', 0)
	m.add_instr(.ret, fe, 0, [f])
	second := m.new_function('second', i32_t)
	se := m.add_block(second, 'entry')
	s := m.add_value(.c_string_literal, i32_t, 'shared', 0)
	m.add_instr(.ret, se, 0, [s])
	bytes := edge_compile(m, {
		'first':  'first'
		'second': 'second'
	}, [], '')!
	edge_node('c_string', bytes, 'const p = e.first() >>> 0;
const q = e.second() >>> 0;
assert.equal(p, q);
const memory = new Uint8Array(e.memory.buffer);
assert.equal(new TextDecoder().decode(memory.subarray(p, p + 6)), "shared");
assert.equal(memory[p + 6], 0);')
}

fn test_ssa_wasm_declared_import_call_shapes() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	i64_t := m.type_store.get_int(64)
	sink := m.new_function('C.env.sink', 0)
	m.func_set_c_extern(sink, true)
	give := m.new_function('C.env.give', i32_t)
	m.func_set_c_extern(give, true)
	wide := m.new_function('C.env.wide', i32_t)
	m.func_set_c_extern(wide, true)
	// A no-result import, called with a wider argument than it declares.
	call_sink := m.new_function('call_sink', i32_t)
	ce := m.add_block(call_sink, 'entry')
	sink_ref := m.add_value(.func_ref, i32_t, 'C.env.sink', sink)
	five := m.get_or_add_const(i64_t, '5')
	m.add_instr(.call, ce, 0, [sink_ref, five])
	answer := m.get_or_add_const(i32_t, '42')
	m.add_instr(.ret, ce, 0, [answer])
	// A result the caller ignores is dropped.
	ignore := m.new_function('ignore_result', i32_t)
	ie := m.add_block(ignore, 'entry')
	give_ref := m.add_value(.func_ref, i32_t, 'C.env.give', give)
	m.add_instr(.call, ie, 0, [give_ref])
	seven := m.get_or_add_const(i32_t, '7')
	m.add_instr(.ret, ie, 0, [seven])
	// A declared i32 result widens into the caller's i64 value.
	take_wide := m.new_function('take_wide', i64_t)
	we := m.add_block(take_wide, 'entry')
	wide_ref := m.add_value(.func_ref, i32_t, 'C.env.wide', wide)
	called := m.add_instr(.call, we, i64_t, [wide_ref])
	m.add_instr(.ret, we, 0, [called])
	imports := [
		WasmImport{
			namespace: 'env'
			name:      'sink'
			qualified: 'C.env.sink'
			params:    [valtype_i32]
		},
		WasmImport{
			namespace: 'env'
			name:      'give'
			qualified: 'C.env.give'
			results:   [valtype_i32]
		},
		WasmImport{
			namespace: 'env'
			name:      'wide'
			qualified: 'C.env.wide'
			results:   [valtype_i32]
		},
	]
	bytes := edge_compile_imports(m, {
		'call_sink':     'call_sink'
		'ignore_result': 'ignore_result'
		'take_wide':     'take_wide'
	}, imports)!
	edge_node_with_imports('imports', bytes, 'const calls = [];',
		'{ env: { sink: (x) => { calls.push(x); }, give: () => 9, wide: () => -3 } }',
		'assert.equal(e.call_sink(), 42);
assert.deepEqual(calls, [5]);
assert.equal(e.ignore_result(), 7);
assert.equal(e.take_wide(), -3n);')
}

fn test_ssa_wasm_memcmp_and_strlen_wide_results() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	i64_t := m.type_store.get_int(64)
	u8_t := m.type_store.get_int(8)
	ptr_t := m.type_store.get_ptr(u8_t)
	memcmp := m.new_function('C.memcmp', i64_t)
	m.func_set_c_extern(memcmp, true)
	strlen := m.new_function('C.strlen', i64_t)
	m.func_set_c_extern(strlen, true)
	compare := m.new_function('compare', i32_t)
	ca := m.add_value(.argument, ptr_t, 'a', 0)
	cb := m.add_value(.argument, ptr_t, 'b', 1)
	m.func_add_param(compare, ca)
	m.func_add_param(compare, cb)
	ce := m.add_block(compare, 'entry')
	memcmp_ref := m.add_value(.func_ref, i64_t, 'C.memcmp', memcmp)
	three := m.get_or_add_const(i64_t, '3')
	diff := m.add_instr(.call, ce, i64_t, [memcmp_ref, ca, cb, three])
	m.add_instr(.ret, ce, 0, [diff])
	length := m.new_function('length', i32_t)
	cp := m.add_value(.argument, ptr_t, 'p', 0)
	m.func_add_param(length, cp)
	le := m.add_block(length, 'entry')
	strlen_ref := m.add_value(.func_ref, i64_t, 'C.strlen', strlen)
	len := m.add_instr(.call, le, i64_t, [strlen_ref, cp])
	m.add_instr(.ret, le, 0, [len])
	bytes := edge_compile(m, {
		'compare': 'compare'
		'length':  'length'
	}, [], '')!
	edge_node('c_intrinsics', bytes, '
function put(text) {
  const p = e.__v_alloc(text.length + 1) >>> 0;
  const target = new Uint8Array(e.memory.buffer, p, text.length);
  for (let i = 0; i < text.length; i++) target[i] = text.charCodeAt(i);
  return p;
}
assert.equal(e.compare(put("abc"), put("abc")), 0);
assert.ok(e.compare(put("abc"), put("abd")) < 0);
assert.ok(e.compare(put("abd"), put("abc")) > 0);
assert.equal(e.length(put("hello")), 5);
assert.equal(e.length(put("")), 0);')
}

fn test_ssa_wasm_abort_lowers_to_proc_exit_one() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	abort := m.new_function('C.abort', 0)
	m.func_set_c_extern(abort, true)
	die := m.new_function('die', 0)
	entry := m.add_block(die, 'entry')
	abort_ref := m.add_value(.func_ref, i32_t, 'C.abort', abort)
	m.add_instr(.call, entry, 0, [abort_ref])
	m.add_instr(.ret, entry, 0, [])
	bytes := edge_compile(m, {
		'die': 'die'
	}, [], '')!
	edge_node_with_imports('abort', bytes, '',
		'{ wasi_snapshot_preview1: { proc_exit: (code) => { throw new Error("exit " + code); } } }',
		'assert.throws(() => e.die(), /exit 1/);')
}

fn test_ssa_wasm_bits_intrinsics_emit_mvp_opcodes() ! {
	mut m := edge_ssa()
	f64_t := m.type_store.get_float(64)
	u32_t := m.type_store.get_uint(32)
	i32_t := m.type_store.get_int(32)
	sqrt := m.new_function('math.sqrt', f64_t)
	sx := m.add_value(.argument, f64_t, 'x', 0)
	m.func_add_param(sqrt, sx)
	se := m.add_block(sqrt, 'entry')
	m.add_instr(.ret, se, 0, [sx])
	clz := m.new_function('bits.leading_zeros_32', i32_t)
	cx := m.add_value(.argument, u32_t, 'x', 0)
	m.func_add_param(clz, cx)
	cle := m.add_block(clz, 'entry')
	m.add_instr(.ret, cle, 0, [cx])
	// sqrt as a value, and its result dropped.
	root := m.new_function('root', f64_t)
	re := m.add_block(root, 'entry')
	sqrt_ref := m.add_value(.func_ref, i32_t, 'math.sqrt', sqrt)
	nine := m.get_or_add_const(f64_t, '9')
	r := m.add_instr(.call, re, f64_t, [sqrt_ref, nine])
	m.add_instr(.ret, re, 0, [r])
	root_void := m.new_function('root_void', i32_t)
	rve := m.add_block(root_void, 'entry')
	m.add_instr(.call, rve, 0, [sqrt_ref, nine])
	zero := m.get_or_add_const(i32_t, '0')
	m.add_instr(.ret, rve, 0, [zero])
	// clz as a value, and its result dropped.
	count := m.new_function('count', i32_t)
	coe := m.add_block(count, 'entry')
	clz_ref := m.add_value(.func_ref, i32_t, 'bits.leading_zeros_32', clz)
	one := m.get_or_add_const(u32_t, '1')
	c := m.add_instr(.call, coe, i32_t, [clz_ref, one])
	m.add_instr(.ret, coe, 0, [c])
	count_void := m.new_function('count_void', i32_t)
	cve := m.add_block(count_void, 'entry')
	m.add_instr(.call, cve, 0, [clz_ref, one])
	m.add_instr(.ret, cve, 0, [zero])
	bits := {
		'math.sqrt':             u8(0x9f)
		'bits.leading_zeros_32': u8(0x67)
	}
	bytes := edge_compile_bits(m, {
		'root':       'root'
		'root_void':  'root_void'
		'count':      'count'
		'count_void': 'count_void'
	}, bits)!
	assert edge_has(bytes, [u8(0x9f)])
	assert edge_has(bytes, [u8(0x67)])
	edge_node('bits_intrinsics', bytes, 'assert.equal(e.root(), 3);
assert.equal(e.root_void(), 0);
assert.equal(e.count(), 31);
assert.equal(e.count_void(), 0);')
}

fn test_ssa_wasm_start_section_runs_init_without_main() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	marker := m.add_global('marker', i32_t)
	init_fn := m.new_function('init', 0)
	ie := m.add_block(init_fn, 'entry')
	seven := m.get_or_add_const(i32_t, '7')
	m.add_instr(.store, ie, 0, [seven, marker])
	m.add_instr(.ret, ie, 0, [])
	work := m.new_function('work', i32_t)
	we := m.add_block(work, 'entry')
	loaded := m.add_instr(.load, we, i32_t, [marker])
	m.add_instr(.ret, we, 0, [loaded])
	bytes := edge_compile(m, {
		'work': 'work'
	}, ['init'], '')!
	start := edge_section_body(bytes, 8)
	assert start.len == 1, 'start section must name one function index'
	assert '_start' !in edge_export_names(bytes)
	// The start function runs during instantiation, before work() is called.
	edge_node('start', bytes, 'assert.equal(e.work(), 7);')
}

fn test_ssa_wasm_unconfigured_module_exports_main_as_start() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	ran := m.add_global('ran', i32_t)
	main_fn := m.new_function('main', 0)
	me := m.add_block(main_fn, 'entry')
	one := m.get_or_add_const(i32_t, '1')
	m.add_instr(.store, me, 0, [one, ran])
	m.add_instr(.ret, me, 0, [])
	helper := m.new_function('helper', i32_t)
	he := m.add_block(helper, 'entry')
	loaded := m.add_instr(.load, he, i32_t, [ran])
	m.add_instr(.ret, he, 0, [loaded])
	mut g := SSAGen.new(m)
	g.gen()!
	bytes := g.mod.compile()
	names := edge_export_names(bytes)
	assert 'main' in names
	assert '_start' in names
	edge_node('unconfigured', bytes, 'e._start();
assert.equal(e.helper(), 1);')
}

fn test_ssa_wasm_error_paths_are_reported() ! {
	// An export that names no SSA function.
	mut unknown := edge_ssa()
	i32_t := unknown.type_store.get_int(32)
	f := unknown.new_function('real', i32_t)
	entry := unknown.add_block(f, 'entry')
	zero := unknown.get_or_add_const(i32_t, '0')
	unknown.add_instr(.ret, entry, 0, [zero])
	mut msg := edge_error(unknown, {
		'ghost': 'ghost'
	}, [], '')
	assert msg.contains('unknown SSA function'), msg

	// A reachable external function that is neither an import nor an intrinsic.
	mut external := edge_ssa()
	ext_t := external.type_store.get_int(32)
	ext := external.new_function('C.mystery', ext_t)
	external.func_set_c_extern(ext, true)
	caller := external.new_function('caller', ext_t)
	ce := external.add_block(caller, 'entry')
	ref := external.add_value(.func_ref, ext_t, 'C.mystery', ext)
	called := external.add_instr(.call, ce, ext_t, [ref])
	external.add_instr(.ret, ce, 0, [called])
	msg = edge_error(external, {
		'caller': 'caller'
	}, [], '')
	assert msg.contains('unsupported external function'), msg

	// An alloca whose size is not a constant.
	mut dynamic := edge_ssa()
	di32 := dynamic.type_store.get_int(32)
	dptr := dynamic.type_store.get_ptr(di32)
	df := dynamic.new_function('dynamic', di32)
	n := dynamic.add_value(.argument, di32, 'n', 0)
	dynamic.func_add_param(df, n)
	de := dynamic.add_block(df, 'entry')
	dynamic.add_instr(.alloca, de, dptr, [n])
	dynamic.add_instr(.ret, de, 0, [n])
	msg = edge_error(dynamic, {
		'dynamic': 'dynamic'
	}, [], '')
	assert msg.contains('dynamic alloca'), msg

	// A reference to value 0, which is not a value.
	mut invalid := edge_ssa()
	ii32 := invalid.type_store.get_int(32)
	inf := invalid.new_function('invalid', ii32)
	ie := invalid.add_block(inf, 'entry')
	invalid.add_instr(.ret, ie, 0, [ssa.ValueID(0)])
	msg = edge_error(invalid, {
		'invalid': 'invalid'
	}, [], '')
	assert msg.contains('invalid SSA value'), msg

	// A global value the module's global list never registered.
	mut global := edge_ssa()
	gi32 := global.type_store.get_int(32)
	ghost := global.add_value(.global, gi32, 'ghost', 0)
	gf := global.new_function('global_user', gi32)
	ge := global.add_block(gf, 'entry')
	global.add_instr(.ret, ge, 0, [ghost])
	msg = edge_error(global, {
		'global_user': 'global_user'
	}, [], '')
	assert msg.contains('unknown global'), msg

	// An instruction value that no block reserved a local for.
	mut missing := edge_ssa()
	mi32 := missing.type_store.get_int(32)
	orphan := missing.add_value(.instruction, mi32, 'orphan', 0)
	mf := missing.new_function('missing_local', mi32)
	me := missing.add_block(mf, 'entry')
	missing.add_instr(.ret, me, 0, [orphan])
	msg = edge_error(missing, {
		'missing_local': 'missing_local'
	}, [], '')
	assert msg.contains('missing local'), msg

	// A bitcast between wasm types that have no bit-level reinterpretation.
	mut cast := edge_ssa()
	cf32 := cast.type_store.get_float(32)
	ci64 := cast.type_store.get_int(64)
	cfunc := cast.new_function('bad_cast', ci64)
	cx := cast.add_value(.argument, cf32, 'x', 0)
	cast.func_add_param(cfunc, cx)
	cfe := cast.add_block(cfunc, 'entry')
	cb := cast.add_instr(.bitcast, cfe, ci64, [cx])
	cast.add_instr(.ret, cfe, 0, [cb])
	msg = edge_error(cast, {
		'bad_cast': 'bad_cast'
	}, [], '')
	assert msg.contains('incompatible bitcast'), msg
}

fn test_ssa_wasm_array_get_inlining_declines_unsupported_shapes() ! {
	mut m := edge_ssa()
	i32_t := m.type_store.get_int(32)
	f32_t := m.type_store.get_float(32)
	// The real helper the fallback call resolves to.
	helper := m.new_function('array_get', i32_t)
	ha := m.add_value(.argument, i32_t, 'arr', 0)
	hi := m.add_value(.argument, i32_t, 'idx', 0)
	m.func_add_param(helper, ha)
	m.func_add_param(helper, hi)
	he := m.add_block(helper, 'entry')
	m.add_instr(.ret, he, 0, [ha])
	ref := m.add_value(.func_ref, i32_t, 'array_get', helper)
	// A scalar "array" has no header to read.
	scalar := m.new_function('scalar_array', i32_t)
	sx := m.add_value(.argument, i32_t, 'x', 0)
	m.func_add_param(scalar, sx)
	se := m.add_block(scalar, 'entry')
	sr := m.add_instr(.call, se, i32_t, [ref, sx, sx])
	m.add_instr(.ret, se, 0, [sr])
	// A header-shaped struct with fewer than six fields is not an array.
	short := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [i32_t, i32_t]
	})
	small := m.new_function('short_struct', i32_t)
	sv := m.add_value(.argument, short, 's', 0)
	si := m.add_value(.argument, i32_t, 'i', 0)
	m.func_add_param(small, sv)
	m.func_add_param(small, si)
	sme := m.add_block(small, 'entry')
	smr := m.add_instr(.call, sme, i32_t, [ref, sv, si])
	m.add_instr(.ret, sme, 0, [smr])
	// A fully shaped array header indexed by a float is still refused.
	header := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [i32_t, i32_t, i32_t, i32_t, i32_t, i32_t]
	})
	header_ptr := m.type_store.get_ptr(header)
	floaty := m.new_function('float_index', i32_t)
	fv := m.add_value(.argument, header_ptr, 'a', 0)
	fi := m.add_value(.argument, f32_t, 'i', 0)
	m.func_add_param(floaty, fv)
	m.func_add_param(floaty, fi)
	fe := m.add_block(floaty, 'entry')
	fr := m.add_instr(.call, fe, i32_t, [ref, fv, fi])
	m.add_instr(.ret, fe, 0, [fr])
	bytes := edge_compile(m, {
		'scalar_array': 'scalar_array'
		'short_struct': 'short_struct'
		'float_index':  'float_index'
	}, [], '')!
	edge_node('array_get_fallbacks', bytes, 'assert.equal(e.scalar_array(5), 5);')
}
