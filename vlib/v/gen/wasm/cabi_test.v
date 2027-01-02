module wasm

// cabi_test.v proves the native canonical-ABI path for exported string params.
//
// A guest `echo_len(s string) int` compiled with wasm_cabi on must export
// `echo_len` as (i32 ptr, i32 len) -> i32, with memory and cabi_realloc
// exported. A backend-generated wrapper materializes the V string and calls
// the original single-pointer function, which stays unexported. A guest
// `hello() string` exports `hello` as () -> i32, the canonical indirect
// single-pointer result pointing at an 8-byte (ptr, len) pair (sync lifts
// allow MAX_FLAT_RESULTS = 1). cabi_cli_test.v covers `-d wasm_cabi`.

import os
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types

const cabi_guest_source = "module main

@[export: 'echo_len']
pub fn echo_len(s string) int {
	return s.len
}

@[export: 'first_byte']
pub fn first_byte(s string) u8 {
	return s[0]
}

@[export: 'shout']
pub fn shout(s string, loud u8) int {
	if loud == 1 {
		return s.len + 100
	}
	return s.len
}

@[export: 'to_i64']
pub fn to_i64(s string) i64 {
	return i64(s.len) - 5000000000
}

@[export: 'to_u64']
pub fn to_u64(s string) u64 {
	return u64(s.len) + 0xfffffffffffffff0
}

@[export: 'to_f32']
pub fn to_f32(s string) f32 {
	return f32(s.len) + f32(0.5)
}

@[export: 'to_f64']
pub fn to_f64(scale f64, s string) f64 {
	return f64(s.len) * scale
}

@[export: 'hello']
pub fn hello() string {
	return 'hi'
}

fn main() {}
"

fn cabi_test_module_bytes(source string, cabi bool) []u8 {
	dir := os.join_path(os.vtmp_dir(), 'cabi_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'guest.v')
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
	mut g := SSAGen.new(m)
	g.set_wasm_cabi(cabi)
	g.configure(config.exports, config.init_fns, config.main_fn)
	g.gen() or { panic(err) }
	return g.mod.compile()
}

struct CabiTypeSig {
	params  []u8
	results []u8
}

struct CabiReader {
mut:
	bytes []u8
	pos   int
}

fn (mut r CabiReader) leb() int {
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

fn (mut r CabiReader) cname() string {
	len := r.leb()
	mut out := ''
	for _ in 0 .. len {
		out += r.bytes[r.pos].ascii_str()
		r.pos++
	}
	return out
}

fn cabi_section(bytes []u8, id u8) []u8 {
	mut r := CabiReader{
		bytes: bytes
		pos:   8
	}
	for r.pos + 2 <= bytes.len {
		sid := bytes[r.pos]
		r.pos++
		size := r.leb()
		end := r.pos + size
		if sid == id {
			return bytes[r.pos..end]
		}
		r.pos = end
	}
	return []u8{}
}

fn cabi_type_section(bytes []u8) []CabiTypeSig {
	body := cabi_section(bytes, 1)
	mut r := CabiReader{
		bytes: body
		pos:   0
	}
	count := r.leb()
	mut out := []CabiTypeSig{}
	for _ in 0 .. count {
		assert r.bytes[r.pos] == 0x60
		r.pos++
		pc := r.leb()
		mut params := []u8{}
		for _ in 0 .. pc {
			params << r.bytes[r.pos]
			r.pos++
		}
		rc := r.leb()
		mut results := []u8{}
		for _ in 0 .. rc {
			results << r.bytes[r.pos]
			r.pos++
		}
		out << CabiTypeSig{ params: params, results: results }
	}
	return out
}

fn cabi_func_section(bytes []u8) []int {
	body := cabi_section(bytes, 3)
	mut r := CabiReader{
		bytes: body
		pos:   0
	}
	count := r.leb()
	mut out := []int{}
	for _ in 0 .. count {
		out << r.leb()
	}
	return out
}

fn cabi_code_bodies(bytes []u8) [][]u8 {
	body := cabi_section(bytes, 10)
	mut r := CabiReader{
		bytes: body
		pos:   0
	}
	count := r.leb()
	mut out := [][]u8{}
	for _ in 0 .. count {
		size := r.leb()
		out << r.bytes[r.pos..r.pos + size]
		r.pos += size
	}
	return out
}

fn cabi_import_func_count(bytes []u8) int {
	body := cabi_section(bytes, 2)
	if body.len == 0 {
		return 0
	}
	mut r := CabiReader{
		bytes: body
		pos:   0
	}
	count := r.leb()
	mut funcs := 0
	for _ in 0 .. count {
		_ = r.cname()
		_ = r.cname()
		kind := r.bytes[r.pos]
		r.pos++
		if kind == 0 {
			_ = r.leb()
			funcs++
		} else if kind == 1 {
			r.pos++ // elem type
			flags := r.leb()
			_ = r.leb()
			if flags & 1 != 0 {
				_ = r.leb()
			}
		} else if kind == 2 {
			flags := r.leb()
			_ = r.leb()
			if flags & 1 != 0 {
				_ = r.leb()
			}
		} else if kind == 3 {
			r.pos += 2
		}
	}
	return funcs
}

// cabi_wasm_exports maps every exported function's name to its function index.
fn cabi_wasm_exports(bytes []u8) map[string]int {
	mut out := map[string]int{}
	mut r := CabiReader{
		bytes: cabi_section(bytes, 7)
		pos:   0
	}
	count := r.leb()
	for _ in 0 .. count {
		name := r.cname()
		kind := r.bytes[r.pos]
		r.pos++
		idx := r.leb()
		if kind == 0 {
			out[name] = idx
		}
	}
	return out
}

fn cabi_export_kind(bytes []u8, name string) int {
	body := cabi_section(bytes, 7)
	mut r := CabiReader{
		bytes: body
		pos:   0
	}
	count := r.leb()
	for _ in 0 .. count {
		n := r.cname()
		kind := r.bytes[r.pos]
		r.pos++
		idx := r.leb()
		_ = idx
		if n == name {
			return kind
		}
	}
	return -1
}

fn test_cabi_export_signature() {
	b := cabi_test_module_bytes(cabi_guest_source, true)
	// memory, cabi_realloc and echo_len are exported; echo_len is a function.
	assert cabi_export_kind(b, 'memory') == 2
	assert cabi_export_kind(b, 'cabi_realloc') == 0
	assert cabi_export_kind(b, 'echo_len') == 0
	exports := cabi_wasm_exports(b)
	funcs := cabi_func_section(b)
	sigs := cabi_type_section(b)
	n_imports := cabi_import_func_count(b)
	assert n_imports == 0
	echo_idx := exports['echo_len']
	echo_type := sigs[funcs[echo_idx - n_imports]]
	assert echo_type.params == [u8(0x7f), u8(0x7f)], 'echo_len params must be (i32, i32)'
	assert echo_type.results == [u8(0x7f)], 'echo_len result must be i32'
	// cabi_realloc is the canonical 4-argument allocator.
	realloc_idx := exports['cabi_realloc']
	realloc_type := sigs[funcs[realloc_idx - n_imports]]
	assert realloc_type.params == [u8(0x7f), u8(0x7f), u8(0x7f), u8(0x7f)], 'cabi_realloc params must be (i32, i32, i32, i32)'
	assert realloc_type.results == [u8(0x7f)], 'cabi_realloc result must be i32'
	// hello uses the indirect single-pointer string result.
	hello_idx := exports['hello']
	hello_type := sigs[funcs[hello_idx - n_imports]]
	assert hello_type.params == [], 'hello params must be empty'
	assert hello_type.results == [u8(0x7f)], 'hello result must be a single i32 pointer'
	// the inner single-pointer function is still present but unexported
	mut found_inner := false
	for name, _ in exports {
		_ = name
	}
	for fi, ti in funcs {
		if sigs[ti].params == [u8(0x7f)] && sigs[ti].results == [u8(0x7f)] {
			global_idx := n_imports + fi
			mut exported := false
			for _, eidx in exports {
				if eidx == global_idx {
					exported = true
					break
				}
			}
			if !exported {
				found_inner = true
			}
		}
	}
	assert found_inner, 'inner single-pointer function must exist unexported'
}

fn test_cabi_wrapper_simulation() {
	b := cabi_test_module_bytes(cabi_guest_source, true)
	exports := cabi_wasm_exports(b)
	funcs := cabi_func_section(b)
	sigs := cabi_type_section(b)
	bodies := cabi_code_bodies(b)
	n_imports := cabi_import_func_count(b)
	echo_idx := exports['echo_len']
	wrapper := bodies[echo_idx - n_imports]
	// decode the straight-line wrapper body
	mut pos := 0
	// locals decls
	mut ndecl := 0
	mut shift := 0
	for {
		byte := wrapper[pos]
		pos++
		ndecl |= (int(byte) & 0x7f) << shift
		shift += 7
		if byte & 0x80 == 0 {
			break
		}
	}
	assert ndecl == 0, 'wrapper must declare no locals'
	for _ in 0 .. ndecl {
		// count + type per entry (none expected)
		mut c := 0
		shift = 0
		for {
			byte := wrapper[pos]
			pos++
			c |= (int(byte) & 0x7f) << shift
			shift += 7
			if byte & 0x80 == 0 {
				break
			}
		}
		pos++
		_ = c
	}
	// the inner single-pointer function index is discovered from the wrapper's
	// own call target below; here just require that some unexported (i32)->i32
	// function exists at all.
	mut inner_idx := -1
	for fi, ti in funcs {
		t := sigs[ti]
		if t.params == [u8(0x7f)] && t.results == [u8(0x7f)] {
			global_idx := n_imports + fi
			mut exported := false
			for _, eidx in exports {
				if eidx == global_idx {
					exported = true
					break
				}
			}
			if !exported && inner_idx == -1 {
				inner_idx = global_idx
			}
		}
	}
	assert inner_idx >= 0
	// simulate: locals are [ptr, len]; memory is a fresh map
	case_bytes := ['hello'.bytes(), ''.bytes(), 'héllo'.bytes()]
	case_lens := [5, 0, 6]
	case_first := [u8(`h`), u8(0), u8(`h`)]
	for ci in 0 .. 3 {
		str_bytes := case_bytes[ci]
		str_len := case_lens[ci]
		// host places the string at guest address 0x1000
		base := 0x1000
		mut mem := map[int]u8{}
		for i, byte in str_bytes {
			mem[base + i] = byte
		}
		mut locals := [base, str_len]
		mut stack := []int{}
		mut p := pos
		mut scratch := -1
		mut called := -1
		for p < wrapper.len {
			op := wrapper[p]
			p++
			if op == 0x0b {
				break
			} else if op == 0x20 {
				mut v := 0
				shift = 0
				for {
					byte := wrapper[p]
					p++
					v |= (int(byte) & 0x7f) << shift
					shift += 7
					if byte & 0x80 == 0 {
						break
					}
				}
				stack << locals[v]
			} else if op == 0x41 {
				mut v := 0
				shift = 0
				mut by := u8(0)
				for {
					by = wrapper[p]
					p++
					v |= (int(by) & 0x7f) << shift
					shift += 7
					if by & 0x80 == 0 {
						break
					}
				}
				if by & 0x40 != 0 {
					v -= 1 << shift
				}
				stack << v
			} else if op == 0x36 || op == 0x3a {
				mut al := 0
				shift = 0
				for {
					byte := wrapper[p]
					p++
					al |= (int(byte) & 0x7f) << shift
					shift += 7
					if byte & 0x80 == 0 {
						break
					}
				}
				mut off := 0
				shift = 0
				for {
					byte := wrapper[p]
					p++
					off |= (int(byte) & 0x7f) << shift
					shift += 7
					if byte & 0x80 == 0 {
						break
					}
				}
				_ = al
				val := stack.pop()
				addr := stack.pop()
				if scratch == -1 {
					scratch = addr
				}
				assert addr == scratch, 'all struct stores hit the scratch slot'
				if op == 0x36 {
					for k in 0 .. 4 {
						mem[addr + off + k] = u8((val >> (8 * k)) & 0xff)
					}
				} else {
					mem[addr + off] = u8(val & 0xff)
				}
			} else if op == 0x10 {
				mut v := 0
				shift = 0
				for {
					byte := wrapper[p]
					p++
					v |= (int(byte) & 0x7f) << shift
					shift += 7
					if byte & 0x80 == 0 {
						break
					}
				}
				called = v
				_ = stack.pop()
				stack << -1 // call result marker
			} else {
				assert false, 'unexpected wrapper op ${op:02x} in case ${ci}'
			}
		}
		// the wrapper's own call target must be an unexported single-pointer func
		called_sig := sigs[funcs[called - n_imports]]
		assert called_sig.params == [u8(0x7f)], 'callee takes one i32'
		assert called_sig.results == [u8(0x7f)], 'callee returns i32'
		mut called_exported := false
		for _, eidx in exports {
			if eidx == called {
				called_exported = true
			}
		}
		assert !called_exported, 'callee must be the unexported inner function'
		assert stack.len == 1, 'wrapper must leave exactly the call result'
		// the materialized V string the inner function will read
		mut got_ptr := 0
		for k in 0 .. 4 {
			got_ptr |= int(mem[scratch + k]) << (8 * k)
		}
		mut got_len := 0
		for k in 0 .. 4 {
			got_len |= int(mem[scratch + 4 + k]) << (8 * k)
		}
		assert got_ptr == base, 'struct.str must be the host pointer'
		assert got_len == str_len, 'struct.len must be the host length'
		assert mem[scratch + 8] == 0, 'is_lit must be false'
		// first byte the guest would read
		if str_len > 0 {
			assert mem[got_ptr] == case_first[ci], 'first byte must match'
		}
	}
	// length pinning: host passes len 2 for the 3-byte é prefix
	he := 'héllo'.bytes()
	assert he.len == 6
	assert he[0] == `h`
	pinned := he[..2]
	assert pinned.len == 2
}

fn test_cabi_native_len_semantics() {
	assert 'hello'.len == 5
	assert ''.len == 0
	assert 'héllo'.len == 6, 'len counts UTF-8 bytes, not codepoints'
	assert 'hello'[0] == `h`
	pinned := 'héllo'[..2]
	assert pinned.len == 2, 'a 2-byte slice has len 2'
}

fn test_cabi_runtime_node() {
	b := cabi_test_module_bytes(cabi_guest_source, true)
	node := os.find_abs_path_of_executable('node') or {
		panic('node is required to run the cabi runtime test')
	}
	dir := os.join_path(os.vtmp_dir(), 'cabi_run_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	wasm_path := os.join_path(dir, 'guest.wasm')
	os.write_file_array(wasm_path, b) or { panic(err) }
	mjs := "import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
const bytes = readFileSync(process.argv[2]);
const { instance } = await WebAssembly.instantiate(bytes, {});
const mem = () => new Uint8Array(instance.exports.memory.buffer);
const echo_len = instance.exports.echo_len;
const first_byte = instance.exports.first_byte;
const shout = instance.exports.shout;
const { hello, to_i64, to_u64, to_f32, to_f64 } = instance.exports;
const realloc = instance.exports.cabi_realloc;
function put(off, arr) { mem().set(arr, off); }
// canonical realloc takes (old, old_size, align, new_size)
const r1 = realloc(0, 0, 1, 8);
const r2 = realloc(0, 0, 1, 8);
assert(r1 !== 0 && r2 !== 0);
assert.notEqual(r1, r2);
// hello -> 5
put(4096, [104, 101, 108, 108, 111]);
assert.equal(echo_len(4096, 5), 5);
assert.equal(first_byte(4096, 5), 104);
// empty -> 0
assert.equal(echo_len(4096, 0), 0);
// h + U+00E9 + llo is 6 UTF-8 bytes, not 5 codepoints
put(8192, [104, 195, 169, 108, 108, 111]);
assert.equal(echo_len(8192, 6), 6);
assert.equal(first_byte(8192, 6), 104);
// length pins to what the host passes, not the NUL scan
assert.equal(echo_len(8192, 2), 2);
assert.equal(shout(4096, 5, 1), 105);
assert.equal(shout(4096, 5, 0), 5);
console.log('cabi-shout-ok shout=105,5');
// 64-bit and floating-point results keep their own core type
assert.equal(to_i64(4096, 5), -4999999995n);
assert.equal(BigInt.asUintN(64, to_u64(4096, 5)), 0xfffffffffffffff5n);
assert.equal(to_f32(4096, 5), 5.5);
assert.equal(to_f64(0.25, 4096, 5), 1.25);
console.log('cabi-scalar-results-ok');
const rp = hello();
const dv = new DataView(instance.exports.memory.buffer);
const hp = dv.getUint32(rp, true);
const hl = dv.getUint32(rp + 4, true);
assert.equal(hl, 2);
const got = Array.from(mem().slice(hp, hp + hl));
assert.deepEqual(got, [104, 105]);
console.log('cabi-runtime-ok echo_len=5,0,6 first_byte=104 hello=hi pin=2');
"
	runner := os.join_path(dir, 'check.mjs')
	os.write_file(runner, mjs) or { panic(err) }
	result := os.exec([node, runner, wasm_path])
	assert result.exit_code == 0, result.output
	assert result.output.contains('cabi-shout-ok'), result.output
	assert result.output.contains('cabi-scalar-results-ok'), result.output
	assert result.output.contains('cabi-runtime-ok'), result.output
}

fn test_cabi_realloc_reuses_memory_and_keeps_contents() {
	b := cabi_test_module_bytes(cabi_guest_source, true)
	node := os.find_abs_path_of_executable('node') or {
		panic('node is required to run the cabi realloc test')
	}
	dir := os.join_path(os.vtmp_dir(), 'cabi_realloc_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	wasm_path := os.join_path(dir, 'guest.wasm')
	os.write_file_array(wasm_path, b) or { panic(err) }
	mjs := "import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
const { instance } = await WebAssembly.instantiate(readFileSync(process.argv[2]), {});
const { memory, cabi_realloc: realloc } = instance.exports;
const bytes = (ptr, len) => Array.from(new Uint8Array(memory.buffer, ptr, len));
const pattern = (len) => Array.from({ length: len }, (_, i) => (i * 7 + 1) & 0xff);
// contents survive growing and shrinking, within and across size classes, and
// for blocks above the largest size class
for (const [from, to] of [[3, 9], [9, 3], [20, 700], [700, 20], [4000, 9000], [9000, 4000], [9000, 20000]]) {
  const a = realloc(0, 0, 1, from);
  new Uint8Array(memory.buffer).set(pattern(from), a);
  const b = realloc(a, from, 1, to);
  const kept = Math.min(from, to);
  assert.notEqual(b, 0);
  assert.deepEqual(bytes(b, kept), pattern(kept), from + ' -> ' + to);
  if (to > from) assert.deepEqual(bytes(b + from, to - from), Array(to - from).fill(0));
  assert.equal(realloc(b, to, 1, 0), 0);
}
// a zero size without a block is a no-op
assert.equal(realloc(0, 0, 1, 0), 0);
// every old block returns to the allocator: neither resizing nor freeing grows memory
const before = memory.buffer.byteLength;
for (let i = 0; i < 20000; i++) {
  let p = realloc(0, 0, 1, 1000);
  p = realloc(p, 1000, 1, 4096);
  p = realloc(p, 4096, 1, 100);
  realloc(p, 100, 1, 0);
}
assert.equal(memory.buffer.byteLength, before);
// live blocks never alias a freed one
const live = realloc(0, 0, 1, 64);
const freed = realloc(0, 0, 1, 64);
realloc(freed, 64, 1, 0);
assert.equal(realloc(0, 0, 1, 64), freed);
assert.notEqual(live, freed);
console.log('cabi-realloc-ok');
"
	runner := os.join_path(dir, 'check.mjs')
	os.write_file(runner, mjs) or { panic(err) }
	result := os.exec([node, runner, wasm_path])
	assert result.exit_code == 0, result.output
	assert result.output.contains('cabi-realloc-ok'), result.output
}
