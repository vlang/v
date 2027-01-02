module main

import os

// The guests run through `v -b wasm`, so these tests cover the wiring of
// `-d wasm_cabi` in the driver as well as the generated wrappers.

const supported_guest = "module main

@[wasm_import_namespace: 'host']
fn WASM.again(n int) int

@[export: 'join']
pub fn join(a string, b string) string {
	return a + b
}

@[export: 'pick']
pub fn pick(a string, b string) string {
	if WASM.again(1) == 0 {
		return a
	}
	return b
}

@[export: 'size_i64']
pub fn size_i64(s string) i64 {
	return -i64(s.len)
}

@[export: 'size_u64']
pub fn size_u64(s string) u64 {
	return u64(s.len) + 5000000000
}

@[export: 'size_f32']
pub fn size_f32(s string) f32 {
	return f32(s.len) + f32(0.5)
}

@[export: 'size_f64']
pub fn size_f64(s string, scale f64) f64 {
	return f64(s.len) * scale
}
"

const supported_check = "
const text = new TextEncoder();
const put = (s) => {
  const data = text.encode(s);
  const ptr = e.cabi_realloc(0, 0, 1, data.length);
  new Uint8Array(e.memory.buffer).set(data, ptr);
  return [ptr, data.length];
};
const get = (pair) => {
  const view = new DataView(e.memory.buffer);
  const ptr = view.getUint32(pair, true);
  return new TextDecoder().decode(new Uint8Array(e.memory.buffer, ptr, view.getUint32(pair + 4, true)));
};
assert.equal(get(e.join(...put('héllo '), ...put('wörld'))), 'héllo wörld');
assert.equal(e.size_i64(...put('hello')), -5n);
assert.equal(e.size_u64(...put('hello')), 5000000005n);
assert.equal(e.size_f32(...put('hello')), 5.5);
assert.equal(e.size_f64(...put('hello'), 0.25), 1.25);
// A nested call from a host import does not disturb the strings of the outer call.
again = () => {
  again = () => 1;
  assert.equal(get(e.pick(...put('inner a'), ...put('inner b'))), 'inner b');
  return 0;
};
assert.equal(get(e.pick(...put('outer a'), ...put('outer b'))), 'outer a');
"

// No exported signature here has a canonical-ABI lowering in the backend yet.
// `helper` and `main_helper` are internal: only `@[export]` asks for an ABI.
const unsupported_guest = "module main

struct Pair {
	a int
	b int
}

@[export: 'to_struct']
pub fn to_struct(s string) Pair {
	return Pair{s.len, 2}
}

@[export: 'to_bytes']
pub fn to_bytes(s string) []u8 {
	return [u8(s.len), 2]
}

@[export: 'to_option']
pub fn to_option(s string) ?string {
	if s.len == 0 {
		return none
	}
	return s
}

@[export: 'to_multi']
pub fn to_multi(s string) (int, int) {
	return s.len, 2
}

@[export: 'from_struct']
pub fn from_struct(s string, p Pair) int {
	return s.len + p.a
}

@[export: 'nine']
pub fn nine(a string, b string, c string, d string, e string, f string, g string, h string, i string) int {
	return i.len
}

@[export: 'eight']
pub fn eight(a string, b string, c string, d string, e string, f string, g string, h string) int {
	return h.len
}

fn helper(s string) Pair {
	return Pair{s.len, 3}
}

pub fn main_helper(n int) int {
	return helper('abc').a + n
}
"

const unsupported_exports = ['to_struct', 'to_bytes', 'to_option', 'to_multi', 'from_struct', 'nine']

// build_guest compiles source and returns the module path with the compiler output.
fn build_guest(dir string, name string, source string, flags []string) (string, string) {
	path := os.join_path(dir, '${name}.wasm.v')
	wasm := os.join_path(dir, '${name}${flags.join('').replace(' ', '')}.wasm')
	os.write_file(path, source) or { panic(err) }
	mut args := [@VEXE, '-b', 'wasm']
	args << flags
	args << ['-o', wasm, path]
	result := os.exec(args)
	assert result.exit_code == 0, result.output
	return wasm, result.output
}

// run_guest validates and instantiates the module, then runs the check script.
fn run_guest(dir string, wasm string, check string) {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> node unavailable; skipping WebAssembly canonical-ABI execution')
		return
	}
	runner := os.join_path(dir, 'check.mjs')
	os.write_file(runner, "import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
const bytes = readFileSync(process.argv[2]);
assert.ok(WebAssembly.validate(bytes), 'invalid module');
let again = () => 0;
const module = await WebAssembly.compile(bytes);
const imports = {};
for (const { module: ns, name } of WebAssembly.Module.imports(module)) {
  (imports[ns] ??= {})[name] = ns === 'host' ? () => again() : () => 0;
}
const e = (await WebAssembly.instantiate(module, imports)).exports;
${check}") or {
		panic(err)
	}
	result := os.exec([node, runner, wasm])
	assert result.exit_code == 0, '${wasm}: ${result.output}'
}

fn guest_dir(name string) string {
	dir := os.join_path(os.vtmp_dir(), 'wasm_cabi_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

fn test_wasm_cabi_define_wraps_string_exports() {
	dir := guest_dir('strings')
	defer {
		os.rmdir_all(dir) or {}
	}
	for flags in [['-d', 'wasm_cabi'], ['-d', 'wasm_cabi', '-prod']] {
		wasm, output := build_guest(dir, 'guest', supported_guest, flags)
		assert !output.contains('canonical-ABI'), output
		run_guest(dir, wasm, supported_check)
	}
}

fn test_wasm_cabi_is_off_by_default() {
	dir := guest_dir('default')
	defer {
		os.rmdir_all(dir) or {}
	}
	wasm, output := build_guest(dir, 'guest', unsupported_guest, [])
	assert !output.contains('canonical-ABI'), output
	run_guest(dir, wasm, "
assert.ok(!('cabi_realloc' in e));
assert.equal(e.eight.length, 8);
")
}

fn test_wasm_cabi_reports_exports_without_a_canonical_signature() {
	dir := guest_dir('unsupported')
	defer {
		os.rmdir_all(dir) or {}
	}
	for flags in [['-d', 'wasm_cabi'], ['-d', 'wasm_cabi', '-prod']] {
		wasm, output := build_guest(dir, 'guest', unsupported_guest, flags)
		for name in unsupported_exports {
			assert output.contains('wasm: export `${name}` has no canonical-ABI signature'), output
		}
		// Supported exports and internal helpers stay quiet.
		assert output.count('canonical-ABI') == unsupported_exports.len, output
		// An aggregate result keeps the internal signature with its result slot.
		run_guest(dir, wasm, '
assert.equal(e.to_struct.length, 2);
assert.equal(e.to_multi.length, 2);
assert.equal(e.from_struct.length, 2);
assert.equal(e.nine.length, 9);
assert.equal(e.eight.length, 16);
assert.equal(e.main_helper(4), 7);
')
	}
}
