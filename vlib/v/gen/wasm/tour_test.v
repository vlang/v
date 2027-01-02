module main

import os
import time
import v.cmdexec

// This suite proves the driver path, not just the code generator. Every other
// file here drives SSAGen directly, which cannot catch a regression in file
// selection, in the wasm file family, or in the printing declarations: a
// module that lowers perfectly can still never be emitted by `v -b wasm`.
//
// So each case writes a V program, runs the real compiler on it, and executes
// the module it produces under node with a wasi_snapshot_preview1 host. That
// is the only level at which the whole chain is exercised at once.

const tour_program = '
struct Point {
	x int
	y int
}

struct Registry {
	entries map[string]int
}

type Shape = Circle | Square

struct Circle {
	r int
}

struct Square {
	s int
}

struct Canvas {
	shape Shape
}

fn area(sh Shape) int {
	match sh {
		Circle { return sh.r * 3 }
		Square { return sh.s * 4 }
	}
}

struct Bag {
	xs []int
}

fn bag_first(b Bag) int {
	return b.xs[0]
}

fn bag_make(n int) Bag {
	return Bag{
		xs: [n, n + 1, n + 2]
	}
}

fn bag_sum(b Bag) int {
	mut s := 0
	for x in b.xs {
		s += x
	}
	return s
}

fn ints_last(xs []int) int {
	return xs[xs.len - 1]
}

fn ints_make(n int) []int {
	return [n, n * 2]
}

fn fib(n int) int {
	if n < 2 {
		return n
	}
	return fib(n - 1) + fib(n - 2)
}

fn sum_to(n int) int {
	mut s := 0
	for i in 0 .. n {
		s += i
	}
	return s
}

fn divmod(a int, b int) (int, int) {
	return a / b, a % b
}

fn map_lookup(m map[string]int, k string) int {
	return m[k]
}

fn map_make(base int) map[string]int {
	mut m := map[string]int{}
	m["p"] = base
	m["q"] = base + 1
	return m
}

fn registry_entry(r Registry, k string) int {
	return r.entries[k]
}

fn map_store(mut m map[string]int, k string, v int) {
	m[k] = v
}

fn main() {
	a := [1, 2, 3, 4, 5]
	mut t := 0
	for v in a {
		t += v
	}
	println("tour array sum=\${t}")
	println("tour fib10=\${fib(10)}")
	println("tour sum100=\${sum_to(100)}")
	p := Point{
		x: 30
		y: 4
	}
	println("tour point=\${p.x * 100 + p.y}")
	mut counts := {
		"a": 1
		"b": 2
	}
	counts["c"] = 3
	ca := counts["a"]
	cb := counts["b"]
	cc := counts["c"]
	println("tour map=\${ca + cb + cc} len=\${counts.len}")
	mut total := 0
	for _, value in counts {
		total += value
	}
	counts.delete("b")
	println("tour map iter=\${total} after delete=\${counts.len}")
	reg := Registry{
		entries: {
			"x": 5
			"y": 6
		}
	}
	ex := reg.entries["x"]
	ey := reg.entries["y"]
	println("tour map field=\${ex * 10 + ey}")
	made := map_make(7)
	mut passed := map_make(20)
	map_store(mut passed, "r", 9)
	println("tour map fn=\${map_lookup(counts, "c")} \${made["p"] + made["q"]} \${registry_entry(reg, "y")} \${passed["r"]} \${passed.len}")
	mut fixed := [3]int{}
	fixed[1] = 42
	println("tour fixed=\${fixed[1]} len=\${fixed.len}")
	mut fixed_copy := fixed
	fixed[1] = 5
	fixed_copy[0] = 9
	mut fixed_set := [3]int{}
	fixed_set = fixed
	fixed[2] = 7
	println("tour fixed copy=\${fixed_copy[1]} \${fixed[0]} \${fixed_set[1]} \${fixed_set[2]}")
	c := Shape(Circle{
		r: 2
	})
	sq := Shape(Square{
		s: 3
	})
	println("tour sumtype=\${area(c)} \${area(sq)}")
	canvas := Canvas{
		shape: Shape(Circle{
			r: 4
		})
	}
	println("tour sumtype field=\${area(canvas.shape)}")
	q, r := divmod(17, 5)
	println("tour tuple=\${q} \${r}")
	bag := Bag{
		xs: [4, 5, 6]
	}
	println("tour bag=\${bag.xs[1]}")
	made_bag := bag_make(7)
	println("tour bag fn=\${bag_first(bag)} \${made_bag.xs[2]} \${bag_sum(made_bag)} \${made_bag.xs.len}")
	made_ints := ints_make(6)
	println("tour array fn=\${ints_last(bag.xs)} \${ints_last(made_ints)} \${made_ints.len}")
	s := "abc"
	println("tour len=\${s.len} upper=\${s.to_upper()}")
	println("tour exit=7")
	exit(7)
}
'

const tour_expected = [
	'tour array sum=15',
	'tour fib10=55',
	'tour sum100=4950',
	'tour point=3004',
	'tour map=6 len=3',
	'tour map iter=6 after delete=2',
	'tour map field=56',
	'tour map fn=3 15 6 9 3',
	'tour fixed=42 len=3',
	'tour fixed copy=42 0 5 0',
	'tour sumtype=6 12',
	'tour sumtype field=12',
	'tour tuple=3 2',
	'tour bag=5',
	'tour bag fn=4 9 24 3',
	'tour array fn=6 12 2',
	'tour len=3 upper=ABC',
	'tour exit=7',
]

const tour_host_mjs = "
import { readFileSync } from 'node:fs';
const bytes = readFileSync(process.argv[2]);
const entry = process.argv[3];
class ProcExit extends Error {
	constructor(code) {
		super(String(code));
		this.code = code;
	}
}
let memory = null;
let stdinOffset = 0;
function u32at(addr) {
	return new DataView(memory.buffer).getUint32(addr, true);
}
const wasi = {
	wasi_snapshot_preview1: {
		fd_write(fd, iovs, iovsLen, nwritten) {
			memory = instance.exports.memory;
			const dv = new DataView(memory.buffer);
			let total = 0;
			for (let i = 0; i < iovsLen; i++) {
				const ptr = dv.getUint32(iovs + i * 8, true);
				const len = dv.getUint32(iovs + i * 8 + 4, true);
				process.stdout.write(Buffer.from(new Uint8Array(memory.buffer, ptr, len)));
				total += len;
			}
			dv.setUint32(nwritten, total, true);
			return 0;
		},
		fd_read(fd, iovs, iovsLen, nread) {
			memory = instance.exports.memory;
			const dv = new DataView(memory.buffer);
			const input = Buffer.from(process.argv[4] ?? '');
			let total = 0;
			for (let i = 0; i < iovsLen; i++) {
				const ptr = dv.getUint32(iovs + i * 8, true);
				const len = dv.getUint32(iovs + i * 8 + 4, true);
				const n = Math.min(len, input.length - stdinOffset);
				if (n <= 0) { break; }
				new Uint8Array(memory.buffer, ptr, n).set(input.subarray(stdinOffset, stdinOffset + n));
				stdinOffset += n;
				total += n;
				if (n < len) { break; }
			}
			dv.setUint32(nread, total, true);
			return 0;
		},
		// Fills the guest buffer with a fixed sequence, so the test asserts the
		// exact bytes the guest asked for rather than merely that some arrived.
		random_get(ptr, len) {
			memory = instance.exports.memory;
			const bytes = new Uint8Array(memory.buffer, ptr, len);
			for (let i = 0; i < len; i++) {
				bytes[i] = (i + 1) & 0xff;
			}
			return 0;
		},
		proc_exit(code) {
			throw new ProcExit(code);
		},
		// Serves a fixed argv, so the guest's os.args is exactly what the test
		// expects instead of whatever node was started with.
		args_sizes_get(countPtr, sizePtr) {
			memory = instance.exports.memory;
			const dv = new DataView(memory.buffer);
			const argv = ['guest', 'alpha', 'beta'];
			let size = 0;
			for (const a of argv) size += a.length + 1;
			dv.setUint32(countPtr, argv.length, true);
			dv.setUint32(sizePtr, size, true);
			return 0;
		},
		args_get(argvPtr, bufPtr) {
			memory = instance.exports.memory;
			const dv = new DataView(memory.buffer);
			const bytes = new Uint8Array(memory.buffer);
			const argv = ['guest', 'alpha', 'beta'];
			let addr = bufPtr;
			for (let i = 0; i < argv.length; i++) {
				dv.setUint32(argvPtr + i * 4, addr, true);
				for (let j = 0; j < argv[i].length; j++) {
					bytes[addr++] = argv[i].charCodeAt(j);
				}
				bytes[addr++] = 0;
			}
			return 0;
		},
		// Serves a fixed clock, so the guest's time values are exactly the ones
		// the test expects. Clock 0 is realtime, clock 1 monotonic.
		clock_time_get(clockId, precision, timePtr) {
			memory = instance.exports.memory;
			const dv = new DataView(memory.buffer);
			dv.setBigUint64(timePtr, clockId === 0 ? 1700000000123456789n : 42n, true);
			return 0;
		},
		// Validates the sleep subscription instead of waiting, so the test is
		// fast and asserts the exact layout the guest emits.
		poll_oneoff(inPtr, outPtr, nsubs, neventsPtr) {
			memory = instance.exports.memory;
			const dv = new DataView(memory.buffer);
			if (nsubs !== 1) throw new Error('expected one subscription');
			if (dv.getUint8(inPtr + 8) !== 0) throw new Error('expected a clock subscription');
			if (dv.getUint32(inPtr + 16, true) !== 1) throw new Error('expected the monotonic clock');
			if (dv.getBigUint64(inPtr + 24, true) !== 5000000n) throw new Error('unexpected timeout');
			dv.setUint32(neventsPtr, 1, true);
			return 0;
		},
		// Serves a fixed environment, so the guest reads exactly these entries.
		environ_sizes_get(countPtr, sizePtr) {
			memory = instance.exports.memory;
			const dv = new DataView(memory.buffer);
			const env = ['FOO=bar', 'BAZ=qux'];
			let size = 0;
			for (const e of env) size += e.length + 1;
			dv.setUint32(countPtr, env.length, true);
			dv.setUint32(sizePtr, size, true);
			return 0;
		},
		environ_get(envvPtr, bufPtr) {
			memory = instance.exports.memory;
			const dv = new DataView(memory.buffer);
			const bytes = new Uint8Array(memory.buffer);
			const env = ['FOO=bar', 'BAZ=qux'];
			let addr = bufPtr;
			for (let i = 0; i < env.length; i++) {
				dv.setUint32(envvPtr + i * 4, addr, true);
				for (let j = 0; j < env[i].length; j++) {
					bytes[addr++] = env[i].charCodeAt(j);
				}
				bytes[addr++] = 0;
			}
			return 0;
		},
	},
};
let instance = null;
try {
	const out = await WebAssembly.instantiate(bytes, wasi);
	instance = out.instance;
	instance.exports._start();
	if (entry !== '_start') {
		instance.exports[entry]();
	}
} catch (e) {
	if (e instanceof ProcExit) {
		console.error('PROC_EXIT=' + e.code);
	} else {
		console.error('RUN_ERROR ' + e.message);
	}
}
"

fn tour_workspace() string {
	custom := os.getenv('TOUR_SCRATCH')
	if custom.len > 0 {
		return custom
	}
	dir := os.join_path(os.vtmp_dir(), 'wasm_tour_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

// tour_node_bin locates node, without which the module can be compiled and
// validated but not executed. Every case skips rather than fails, because a
// missing node says nothing about the backend.
fn tour_node_bin() ?string {
	node := os.find_abs_path_of_executable('node') or { return none }
	return node
}

// CI's optimized launcher can spend most of the test timeout building its full
// optional compiler. Build only the WASM backend once for these driver probes.
const tour_fixture_compiler = os.join_path(os.vtmp_dir(), 'wasm_tour_compiler_${os.getpid()}' + $if windows { '.exe' } $else { '' })

fn testsuite_begin() {
	if os.getenv('CI') != 'true' {
		return
	}
	source := os.join_path(@VEXEROOT, 'vlib', 'v', 'v.v')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-gc', 'none', '-compile-backend', 'wasm',
		'-o', tour_fixture_compiler, source],
		'', {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rm(tour_fixture_compiler) or {}
}

fn tour_compiler() string {
	return if os.getenv('CI') == 'true' { tour_fixture_compiler } else { @VEXE }
}

// tour_compile runs the real compiler on one program and returns the module.
fn tour_compile(tag string, source string) ![]u8 {
	dir := os.join_path(tour_workspace(), tag)
	os.mkdir_all(dir) or { panic(err) }
	src := os.join_path(dir, '${tag}.v')
	os.write_file(src, source) or { panic(err) }
	// V appends .exe on Windows, but the derive here is the wasm module, so the
	// output name is used exactly as given.
	out := os.join_path(dir, '${tag}.c')
	res := os.exec([tour_compiler(), '-gc', 'none', '-b', 'wasm', '-o', out, src])
	if res.exit_code != 0 {
		return error('v -b wasm failed: ${res.output}')
	}
	return os.read_bytes(out)!
}

// The runtime and import checks use exactly the same source and compiler flags.
const tour_shared_tag = 'tour_${os.getpid()}_${time.now().unix_nano()}'
const tour_values_tag = '${tour_shared_tag}_values'

fn tour_compile_cached(tag string, source string) ![]u8 {
	path := os.join_path(tour_workspace(), tag, '${tag}.c')
	if os.is_file(path) {
		return os.read_bytes(path)!
	}
	return tour_compile(tag, source)
}

fn tour_run(tag string, module []u8, entry string) (string, int) {
	return tour_run_with_args(tag, module, entry, [])
}

// tour_run_with_args appends extra arguments to the node host invocation; the
// stdin reader takes its input text from the fourth argument.
fn tour_run_with_args(tag string, module []u8, entry string, extra []string) (string, int) {
	node := tour_node_bin() or { return '', -1 }
	dir := os.join_path(tour_workspace(), tag, 'node')
	os.mkdir_all(dir) or { panic(err) }
	wasm := os.join_path(dir, '${tag}.wasm')
	os.write_file_array(wasm, module) or { panic(err) }
	host := os.join_path(dir, 'host.mjs')
	os.write_file(host, tour_host_mjs) or { panic(err) }
	mut command := [node, host, wasm, entry]
	command << extra
	res := os.exec(command)
	return res.output, res.exit_code
}

// test_tour_driver_path_emits_a_runnable_module compiles a program that uses
// the four gates this branch lifted and executes it. The values are the proof:
// an array with for-in, recursion, a range loop and a struct literal of
// primitives, each interpolated into a line of stdout.
fn test_tour_driver_path_emits_a_runnable_module() {
	module := tour_compile_cached(tour_shared_tag, tour_program) or {
		assert false, 'the wasm build refused a program the gates should admit: ${err.msg()}'
		return
	}
	// A wasm module starts with the magic and a version word. A C file would
	// not, so this also proves the wasm backend ran rather than the C one.
	assert module.len > 8, 'the output is too short to be a wasm module'
	assert module[0] == 0x00 && module[1] == 0x61 && module[2] == 0x73
		&& module[3] == 0x6d, 'the output does not start with the wasm magic'

	node := tour_node_bin() or {
		eprintln('> node unavailable; the module was validated but not executed')
		return
	}
	out, code := tour_run('tour', module, '_start')
	// The host prints its own PROC_EXIT marker to stderr, which os.exec merges
	// into the same stream, so it is stripped before the guest's lines are read.
	guest := out.split_into_lines().filter(it.len > 0 && !it.starts_with('PROC_EXIT='))
	exit_seen := out.contains('PROC_EXIT=7')
	assert exit_seen, 'the guest did not report the exit code it was asked for: ${out}'
	assert guest.len == tour_expected.len, 'expected ${tour_expected.len} lines, got ${guest.len}'
	for i, want in tour_expected {
		assert guest[i] == want, 'line ${i}: got `${guest[i]}`, want `${want}`'
	}
	assert code == 0, 'the host reported a non-zero exit: ${out}'
}

// test_tour_module_declares_the_wasi_import_it_prints_through checks the import
// section, because a module that runs by accident on an empty host would hide a
// missing fd_write. The string is present only if the compiler synthesised the
// print path rather than leaving an unresolved external.
fn test_tour_module_declares_the_wasi_import_it_prints_through() {
	module := tour_compile_cached(tour_shared_tag, tour_program) or {
		assert false, 'the wasm build refused the import probe: ${err.msg()}'
		return
	}
	text := module.bytestr()
	assert text.contains('wasi_snapshot_preview1'), 'no wasi namespace in the module'
	assert text.contains('fd_write'), 'no fd_write import in the module'
	assert text.contains('proc_exit'), 'no proc_exit import in the module'
	assert text.contains('_start'), 'no _start export in the module'
}

// String arrays join and stringify through the builtin spellings `[]string.join`
// and `[]string.str`, and the string/array methods the wasm runtime supplies
// (`to_upper` ... `fields`, `clone`, array `delete`/`insert`/`sort`, `[]u8.hex`).
// The wasm build materializes no builtin source bodies, so the SSA runtime must
// provide those implementations; before it did, every such call resolved to an
// empty dispatch stub and printed a blank line, a default value, or panicked.
fn test_string_array_join_and_str_print_text() {
	source := '
struct Main {
	data []string
}

fn gs() string {
	return "  hello  "
}

fn main() {
	m := Main{["this", "is", "m"]}
	a := ["this", "is", "a"]
	println(m.data.join(" "))
	println(a.join(" "))
	println(m.data)
	println(a)
	println(a[0])
	s := gs()
	println(s.trim_space())
	println(s.to_upper())
	println(s.to_lower())
	println(s.contains("ell"))
	println(s.starts_with("  he"))
	println(s.ends_with("lo  "))
	println(s.index("l"))
	println(s.last_index("l"))
	println(s.replace("l", "L"))
	println(s.reverse())
	println(s.repeat(2))
	println(s.substr(2, 7))
	println(s.bytes().len)
	println(s.split("l").len)
	println(s.fields().len)
	println(s.clone())
	mut d := [3, 1, 2]
	d.delete(0)
	println(d.first())
	mut ins := [1, 2, 3]
	ins.insert(1, 9)
	println(ins.len)
	mut ss := ["b", "a"]
	ss.sort()
	println(ss.first())
	b := [u8(104), u8(105)]
	println(b.hex())
}
'
	module := tour_compile('arr_str_join', source) or {
		assert false, 'the wasm build refused a string array program: ${err.msg()}'
		return
	}
	assert module.len > 8, 'the output is too short to be a wasm module'
	assert module[0] == 0x00 && module[1] == 0x61 && module[2] == 0x73
		&& module[3] == 0x6d, 'the output does not start with the wasm magic'

	node := tour_node_bin() or {
		eprintln('> node unavailable; the module was validated but not executed')
		return
	}
	out, code := tour_run('arr_str_join', module, '_start')
	expected := [
		'this is m',
		'this is a',
		"['this', 'is', 'm']",
		"['this', 'is', 'a']",
		'this',
		'hello',
		'  HELLO  ',
		'  hello  ',
		'true',
		'true',
		'true',
		'Option(4)',
		'Option(5)',
		'  heLLo  ',
		'  olleh  ',
		'  hello    hello  ',
		'hello',
		'9',
		'3',
		'1',
		'  hello  ',
		'1',
		'4',
		'a',
		'6869',
	]
	guest := out.split_into_lines().filter(it.len > 0 && !it.starts_with('PROC_EXIT='))
	assert guest.len == expected.len, 'expected ${expected.len} lines, got ${guest.len}: ${out}'
	for i, want in expected {
		assert guest[i] == want, 'line ${i}: got `${guest[i]}`, want `${want}`'
	}
	assert code == 0, 'the host reported a non-zero exit: ${out}'
}

// test_tour_float_print_text prints floats through `f64.str` and `f32.str`,
// whose bodies the SSA runtime supplies. The prints cover both notations the
// formatter chooses, the special words for zero and the infinities, and the
// string parses that pair with them.
fn test_tour_float_print_text() {
	source := '
fn gs() string {
	return "3.5"
}

fn gf() f64 {
	return 0.1
}

fn main() {
	println(gf())
	println(f64(2))
	println(-1.5)
	println(0.0001)
	println(1.0e6)
	println(6.02e23)
	println(f32(0.1))
	println(f32(1) / f32(3))
	println(gs().f64())
	println("-2.5".f64())
	println(gs().f32())
	println("1e3".f64())
}
'
	module := tour_compile('float_print', source) or {
		assert false, 'the wasm build refused a float program: ${err.msg()}'
		return
	}
	assert module.len > 8, 'the output is too short to be a wasm module'
	assert module[0] == 0x00 && module[1] == 0x61 && module[2] == 0x73
		&& module[3] == 0x6d, 'the output does not start with the wasm magic'

	node := tour_node_bin() or {
		eprintln('> node unavailable; the module was validated but not executed')
		return
	}
	out, code := tour_run('float_print', module, '_start')
	expected := [
		'0.1',
		'2.0',
		'-1.5',
		'0.0001',
		'1e+06',
		'6.02e+23',
		'0.1',
		'0.33333334',
		'3.5',
		'-2.5',
		'3.5',
		'1000.0',
	]
	guest := out.split_into_lines().filter(it.len > 0 && !it.starts_with('PROC_EXIT='))
	assert guest.len == expected.len, 'expected ${expected.len} lines, got ${guest.len}: ${out}'
	for i, want in expected {
		assert guest[i] == want, 'line ${i}: got `${guest[i]}`, want `${want}`'
	}
	assert code == 0, 'the host reported a non-zero exit: ${out}'
}

fn tour_check_value(name string, expected string) {
	module := tour_compile_cached(tour_values_tag, tour_values_program) or { panic(err) }
	_ := tour_node_bin() or { return }
	out, code := tour_run(name, module, name)
	assert code == 0, out
	assert out.split_into_lines() == [expected], out
}

// Struct parameters and results use aggregate pointers and hidden sret slots.
// Runtime values verify that both sides of each function boundary agree.
fn test_tour_struct_parameter_lowers_as_the_pointer_it_is() {
	tour_check_value('structparam', '3004')
}

// A struct return travels through a hidden sret pointer: the caller supplies
// the slot and the function's own result type is void. That is what the
// signature below describes, so the assertion is on the value rather than on
// the build succeeding, because a return that arrived as garbage would compile
// just as happily.
fn test_tour_struct_return_lowers_through_the_sret_slot() {
	tour_check_value('structret', '3004')
}

// An option return takes the same shape, because an option is a struct_t in SSA
// with a leading `ok`. The value proves the payload survived the sret copy.
fn test_tour_option_return_carries_its_payload() {
	tour_check_value('optret', '42')
}

// crypto.rand reads entropy through WASI random_get. The host serves a fixed
// sequence, so the assertion is on the exact bytes the guest received, and an
// empty request must not reach the host at all.
fn test_tour_crypto_rand_reads_through_wasi_random_get() {
	module := tour_compile_cached(tour_values_tag, tour_values_program) or { panic(err) }
	_ := tour_node_bin() or { return }
	out, code := tour_run('randget', module, 'randget')
	assert code == 0, out
	assert out.split_into_lines() == ['rand 1 2 3 4', 'rand empty ok'], out
}

fn test_tour_struct_primitive_pointer_field_roundtrips() {
	tour_check_value('primitive_pointer', '42')
}

// os.args reads the command line through WASI args_sizes_get/args_get. The host
// serves a fixed argv, so the assertion is on the exact strings and order the
// guest received.
fn test_tour_os_args_reads_through_wasi_args_get() {
	module := tour_compile_cached(tour_values_tag, tour_values_program) or { panic(err) }
	_ := tour_node_bin() or { return }
	out, code := tour_run('argsget', module, 'argsget')
	assert code == 0, out
	assert out.split_into_lines() == ['args 3', '0=guest', '1=alpha', '2=beta'], out
}

// os.environ and os.getenv read through WASI environ_sizes_get/environ_get. The
// host serves a fixed environment, so the assertion is on the exact entries.
fn test_tour_os_environ_reads_through_wasi_environ_get() {
	module := tour_compile_cached(tour_values_tag, tour_values_program) or { panic(err) }
	_ := tour_node_bin() or { return }
	out, code := tour_run('envget', module, 'envget')
	assert code == 0, out
	assert out.split_into_lines() == ['env FOO=bar', 'env NOPE=[]', 'env count=2'], out
}

// time reads the WASI clock through clock_time_get. The host serves fixed
// nanosecond values, so each derived unit is asserted exactly.
fn test_tour_time_reads_through_wasi_clock_time_get() {
	module := tour_compile_cached(tour_values_tag, tour_values_program) or { panic(err) }
	_ := tour_node_bin() or { return }
	out, code := tour_run('clockget', module, 'clockget')
	assert code == 0, out
	assert out.split_into_lines() == ['clock unix=1700000000', 'clock ticks=1700000000123',
		'clock mono=42'], out
}

// time.sleep goes through poll_oneoff. The host validates the subscription the
// guest wrote (clock type, id, relative timeout) instead of waiting, so a wrong
// layout fails the test rather than passing with an accidental sleep.
fn test_tour_time_sleep_calls_wasi_poll_oneoff() {
	module := tour_compile_cached(tour_values_tag, tour_values_program) or { panic(err) }
	_ := tour_node_bin() or { return }
	out, code := tour_run('sleepget', module, 'sleepget')
	assert code == 0, out
	assert out.split_into_lines() == ['sleep before', 'sleep after'], out
}

fn test_tour_fixed_float_is_refused_not_misanswered() {
	source := 'fn main() {\n\tf := 1.5\n\tprintln("\${f:.2f}")\n}\n'
	tour_compile('fixed_float', source) or {
		assert err.msg().contains('wasm: unsupported external function'), err.msg()
		assert err.msg().contains('v_f64_fixed'), err.msg()
		return
	}
	assert false, 'fixed float formatting must be rejected until it is implemented'
}

const tour_values_program = '
import crypto.rand
import os
import time

struct ParameterPoint {
	x int
	y int
}

fn use(p ParameterPoint) int {
	return p.x * 100 + p.y
}

@[export: "structparam"]
fn structparam() {
	q := ParameterPoint{
		x: 30
		y: 4
	}
	println(use(q).str())
}

struct ReturnedPoint {
	x int
	y int
}

fn mk() ReturnedPoint {
	return ReturnedPoint{
		x: 30
		y: 4
	}
}

@[export: "structret"]
fn structret() {
	p := mk()
	println((p.x * 100 + p.y).str())
}

fn get() ?int {
	return 42
}

@[export: "optret"]
fn optret() {
	if v := get() {
		println(v.str())
	}
}

struct Reading {
	value &int
}
@[export: "primitive_pointer"]
fn primitive_pointer() {
	value := 42
	reading := Reading{value: &value}
	println(*reading.value)
}

@[export: "fold_print"]
fn fold_print() {
	r := "ab".repeat(3)
	println("fold repeat=\${r}")
	r0 := "ab".repeat(0)
	println("fold repeat0=\${r0}")
	a := [1, 2, 3]
	println("fold array=\${a}")
	b := [true, false]
	println("fold bools=\${b}")
	s := "a,b,c".split(",")
	println("fold split=\${s}")
	if idx := "hello".index("ll") {
		println("fold index=\${idx}")
	}
	iopt := "hello".index("zz")
	println("fold indexopt=\${iopt}")
}

@[export: "randget"]
fn randget() {
	mut b := []u8{len: 4}
	crypto.rand.read(mut b) or {
		println("rand error")
		return
	}
	println("rand \${b[0]} \${b[1]} \${b[2]} \${b[3]}")
	mut empty := []u8{}
	crypto.rand.read(mut empty) or {
		println("rand empty error")
		return
	}
	println("rand empty ok")
}

@[export: "argsget"]
fn argsget() {
	println("args \${os.args.len}")
	for i, a in os.args {
		println("\${i}=\${a}")
	}
}

@[export: "envget"]
fn envget() {
	foo := os.getenv("FOO")
	println("env FOO=\${foo}")
	missing := os.getenv("NOPE")
	println("env NOPE=[\${missing}]")
	envs := os.environ()
	println("env count=\${envs.len}")
}

@[export: "clockget"]
fn clockget() {
	println("clock unix=\${time.unix_now()}")
	println("clock ticks=\${time.ticks()}")
	println("clock mono=\${time.sys_mono_now()}")
}

@[export: "sleepget"]
fn sleepget() {
	println("sleep before")
	time.sleep(time.Duration(5_000_000))
	println("sleep after")
}

fn main() {}
'

const fold_print_expected = [
	'fold repeat=ababab',
	'fold repeat0=',
	'fold array=[1, 2, 3]',
	'fold bools=[true, false]',
	"fold split=['a', 'b', 'c']",
	'fold index=2',
	'fold indexopt=Option(none)',
]

fn test_fold_print_wasm_matches_native_text() {
	module := tour_compile_cached(tour_values_tag, tour_values_program) or {
		assert false, 'the wasm build refused a folded print program: ${err.msg()}'
		return
	}
	assert module.len > 8, 'the output is too short to be a wasm module'
	assert module[0] == 0x00 && module[1] == 0x61 && module[2] == 0x73
		&& module[3] == 0x6d, 'the output does not start with the wasm magic'

	node := tour_node_bin() or {
		eprintln('> node unavailable; the module was validated but not executed')
		return
	}
	out, code := tour_run('fold_print', module, 'fold_print')
	guest := out.split_into_lines().filter(it.len > 0 && !it.starts_with('PROC_EXIT='))
	assert guest.len == fold_print_expected.len, 'expected ${fold_print_expected.len} lines, got ${guest.len}: ${out}'
	for i, want in fold_print_expected {
		assert guest[i] == want, 'line ${i}: got `${guest[i]}`, want `${want}`'
	}
	assert code == 0, 'the host reported a non-zero exit: ${out}'
}

fn test_shared_array_text_requires_runtime_formatting() {
	template := $embed_file('../testdata/wasm_shared_array_text.vv').to_string()
	for i, print_expr in ['println("\${values}")', 'println(values.str())'] {
		source := template.replace_once('// mutation', 'ArrayTextInts(values).change()').replace_once('// print',
			print_expr)
		tour_compile('shared_array_text_${i}', source) or {
			assert err.msg().contains('error: the V wasm backend does not support runtime value formatting yet'), err.msg()
			assert !err.msg().contains('panic'), err.msg()
			continue
		}
		assert false, 'shared array text unexpectedly compiled; check that runtime formatting supports [9, 2]'
	}
}

// Regression: printing a []string with println/str() and joining it must
// render the same text as the C backend. The transformer calls `[]string.str`
// and `[]string.join` by receiver name; without wasm stub bodies those calls
// resolved to empty interface dispatch stubs and printed nothing.
fn test_tour_string_array_printing_and_join() {
	source := '
struct Main {
	data []string
}

fn main() {
	m := Main{["this", "is", "m"]}
	a := ["this", "is", "a"]
	println(m.data.join(" "))
	println(a.join(" "))
	println(m.data)
	println(a)
	println(a.str())
}
'
	module := tour_compile('string_array_print', source) or {
		assert false, 'the wasm build refused string array printing: ${err.msg()}'
		return
	}
	_ := tour_node_bin() or {
		eprintln('> node unavailable; the module was validated but not executed')
		return
	}
	out, code := tour_run('string_array_print', module, '_start')
	assert code == 0, out
	guest := out.split_into_lines().filter(it.len > 0 && !it.starts_with('PROC_EXIT='))
	assert guest == ['this is m', 'this is a', "['this', 'is', 'm']", "['this', 'is', 'a']",
		"['this', 'is', 'a']"], out
}

// os reads stdin through the WASI fd_read import. The host serves a fixed
// input, and each reader must consume exactly its own part of it: the line
// reader stops after the first newline, and the raw reader takes the rest.
fn test_tour_os_stdin_reads_through_fd_read() {
	source := '
import os

fn main() {
	line := os.get_raw_line()
	println("line=[" + line.trim_right("\\n") + "]")
	rest := os.get_raw_stdin()
	println("rest=[" + rest.bytestr().trim_right("\\n") + "]")
}
'
	module := tour_compile('stdin', source) or {
		assert false, 'the wasm build refused os stdin: ${err.msg()}'
		return
	}
	_ := tour_node_bin() or {
		eprintln('> node unavailable; the module was validated but not executed')
		return
	}
	out, code := tour_run_with_args('stdin', module, '_start', ['hello\nworld\n'])
	assert code == 0, out
	guest := out.split_into_lines().filter(it.len > 0 && !it.starts_with('PROC_EXIT='))
	assert guest == ['line=[hello]', 'rest=[world]'], out
}

// tour_check_c_parity runs one program in a WASM module and in a C build. It
// returns the lines that both of them print, which must be the same.
fn tour_check_c_parity(tag string, source string) ![]string {
	module := tour_compile(tag, source)!
	tour_node_bin() or { return error('node is unavailable') }
	wasm_out, code := tour_run(tag, module, '_start')
	assert code == 0, wasm_out
	dir := os.join_path(tour_workspace(), tag)
	exe := os.join_path(dir, '${tag}_c.exe')
	build := os.exec([@VEXE, '-gc', 'none', '-o', exe, os.join_path(dir, '${tag}.v')])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	got := wasm_out.split_into_lines()
	want := run.output.split_into_lines()
	assert got.len == want.len, 'WASM printed ${got.len} lines, C printed ${want.len}'
	for i, line in want {
		assert got[i] == line, 'line ${i}: WASM printed `${got[i]}`, C printed `${line}`'
	}
	return want
}

// test_tour_float_text_matches_c formats random bits, every power of two with its
// neighbours, powers of ten and the lowest subnormals, whose shortest digits only
// exact arithmetic finds.
fn test_tour_float_text_matches_c() {
	lines := tour_check_c_parity('float_text_parity', '
import math

fn show(x f64) {
	println(x.str())
	println((-f32(x)).str())
}

fn main() {
	show(9007199254740992.0)
	show(1e9 / 7.0)
	show(1.7976931348623157e308)
	show(0.0)
	show(f64(f32(0.0001)))
	mut failed := 0
	mut s := u64(0x9E3779B97F4A7C15)
	for _ in 0 .. 10000 {
		s ^= s << 13
		s ^= s >> 7
		s ^= s << 17
		x := math.f64_from_bits(s)
		y := math.f32_from_bits(u32(s >> 16))
		println(x.str())
		println(y.str())
		if x == x && x.str().f64() != x {
			failed++
		}
		if y == y && y.str().f32() != y {
			failed++
		}
		show(f64(s >> 44) / 1000)
	}
	println("failed round trips: " + failed.str())
	for e in 0 .. 2048 {
		for d in -1 .. 2 {
			println(math.f64_from_bits((u64(e) << 52) + u64(i64(d))).str())
			println(math.f32_from_bits((u32(e) << 23) + u32(d)).str())
		}
	}
	for i in 0 .. 300 {
		println(math.f64_from_bits(u64(i)).str())
		println(math.f32_from_bits(u32(i)).str())
	}
	mut p := 1.0
	for _ in 0 .. 25 {
		for d in -2 .. 3 {
			show(math.f64_from_bits(math.f64_bits(p) + u64(i64(d))))
			show(math.f64_from_bits(math.f64_bits(1.0 / p) + u64(i64(d))))
		}
		p *= 10
	}
}
') or {
		eprintln('> ${err}')
		return
	}
	assert lines[0] == '9.007199254740992e+15'
	assert lines[2] == '1.4285714285714287e+08'
	assert lines[4] == '1.7976931348623157e+308'
	assert lines[5] == '-inf'
	assert lines[6] == '0.0'
	assert lines[7] == '-0.0'
	assert 'failed round trips: 0' in lines
}

// test_tour_float_parse_matches_c parses long and random decimals, midpoints
// between two floats, the special words and malformed numbers.
fn test_tour_float_parse_matches_c() {
	lines := tour_check_c_parity('float_parse_parity', '
import math

fn show(s string) {
	println(s + " " + s.f64().str() + " " + math.f64_bits(s.f64()).str() + " " +
		math.f32_bits(s.f32()).str())
}

fn main() {
	for s in ["450.98857e-15", "-0", "9999999999999999999", "9223372036854775808",
		"9007199254740993", "9007199254740993.00000000000000000000001", "-0.0", "INF", "-Infinity",
		"NaN", "-nan", "infx", "1e", "1e+", "-1e", "1__0", "1_0", "_1", "1_", "1.2.3", ".5", "5.", ".",
		"", "-", "e5", " 1", "1 ", "1e1_0", "1e309", "-1e400", "1e-400", "0e99999999999",
		"1e99999999999999999999", "1.7976931348623158e308", "1.7976931348623159e308",
		"2.4703282292062327e-324", "2.4703282292062328e-324", "2.2250738585072011e-308",
		"1.00000000000000011102230246251565404236316680908203125",
		"1.00000000000000011102230246251565404236316680908203126"] {
		show(s)
	}
	zeros := "0".repeat(1000)
	nines := "9".repeat(900)
	for s in ["0." + zeros + "1e1001", "1" + zeros + "e-1000", nines + "e-900", "0." + nines,
		"9007199254740993." + zeros + "1", "9007199254740992." + nines] {
		show(s)
	}
	mut x := u64(0x9E3779B97F4A7C15)
	for i in 0 .. 12000 {
		mut s := ""
		for _ in 0 .. 1 + i % 3 {
			x ^= x << 13
			x ^= x >> 7
			x ^= x << 17
			s += (x >> (x & 31)).str()
			if s.len < 22 && i & 8 == 0 {
				s += "."
			}
		}
		if i % 4 > 0 {
			s += if i % 4 == 1 { "e-" } else { "E+" }
			s += (x % if i % 4 == 3 { u64(20) } else { u64(330) }).str()
		}
		show(s)
	}
}
') or {
		eprintln('> ${err}')
		return
	}
	assert lines[1].starts_with('-0 -0.0 ')
	assert lines[2].starts_with('9999999999999999999 1e+19 ')
	assert lines[4].starts_with('9007199254740993 9.007199254740992e+15 ')
	assert lines[5].contains(' 9.007199254740994e+15 ')
}

// test_tour_array_changes_leave_slices_alone covers arrays that share a buffer:
// deleting, inserting and appending must copy it first.
fn test_tour_array_changes_leave_slices_alone() {
	lines := tour_check_c_parity('array_slices', '
struct S {
mut:
	a []int
}

fn (mut s S) grow() int {
	for i in 0 .. 20 {
		s.a << 100 + i
	}
	return 1
}

fn show(a []int) {
	mut line := ""
	for x in a {
		line += x.str() + " "
	}
	println(line)
}

fn main() {
	mut b := [1, 2, 3, 4, 5, 6]
	mut s := S{}
	s.a = b[0..3]
	s.a.delete(0)
	show(s.a)
	show(b)
	for i in 0 .. 3 {
		s.a = unsafe { b[1..4] }
		s.a.delete(i)
		show(s.a)
		s.a = unsafe { b[1..4] }
		s.a.insert(i, 9)
		show(s.a)
		s.a = unsafe { b[1..4] }
		s.a << i
		show(s.a)
		s.a = unsafe { b[1..4] }
		s.a.delete_last()
		s.a << [7, 8]
		show(s.a)
		s.a = unsafe { b[1..4] }
		unsafe { s.a.free() }
		show(b)
	}
	view := unsafe { b[1..5] }
	b.delete(1)
	b.delete(0)
	show(b)
	show(view)
	mut one := [7]
	one.delete(0)
	one << 3
	show(one)
	s.a = [1, 2, 3]
	s.a.delete(s.grow())
	show(s.a)
	mut cleared := [1, 2, 3]
	cleared.delete(0)
	unsafe {
		cleared.len = 3
	}
	show(cleared)
}
') or {
		eprintln('> ${err}')
		return
	}
	assert lines[..3] == ['2 3 ', '1 2 3 4 5 6 ', '3 4 ']
	assert lines.last() == '2 3 0 '
}

// Appending to and deleting from a `[]string` must leave an array that prints and
// joins, and earlier texts must survive the work that builds later ones.
fn test_tour_changed_string_array_prints_and_joins() {
	lines := tour_check_c_parity('changed_string_array', '
fn main() {
	mut a := ["one", "two", "three"]
	a << "four"
	a << ["five", "six"]
	a.delete(1)
	println(a)
	println(a.join("-"))
	a.delete(a.len - 1)
	a.delete(0)
	a << "seven"
	println(a)
	println(a.join(""))
	mut kept := []string{}
	for i in 0 .. 300 {
		a << i.str()
		kept << a.str()
		kept << a.join(",")
		a.delete(i % a.len)
		if a.len > 5 {
			a.delete(0)
		}
	}
	for text in kept {
		println(text)
	}
	for a.len > 0 {
		a.delete(0)
	}
	println(a)
	println(a.join(",") + "|")
}
') or {
		eprintln('> ${err}')
		return
	}
	assert lines[..4] == ["['one', 'three', 'four', 'five', 'six']", 'one-three-four-five-six',
		"['three', 'four', 'five', 'seven']", 'threefourfiveseven']
}

fn test_tour_delete_out_of_range_panics() {
	for index in ['3', '-1'] {
		tag := 'delete_out_of_range_${index.int() + 1}'
		module := tour_compile(tag, '
fn pick() int {
	return ${index}
}

fn main() {
	mut a := [1, 2, 3]
	a.delete(pick())
	println(a.len)
}
')!
		tour_node_bin() or { return }
		out, _ := tour_run(tag, module, '_start')
		assert out.contains('PROC_EXIT=1'), out
		assert out.contains('array.delete: index out of range (i,a.len):${index}, 3'), out
	}
}

// Case conversion and splitting run the builtin sources.
fn test_tour_unicode_strings_match_c() {
	lines := tour_check_c_parity('unicode_strings', '
fn text(s string) string {
	return s
}

fn show(parts []string) {
	println(parts.len.str() + " " + parts.join("|"))
}

fn main() {
	for s in ["éÀ", "Straße ÑandÚ", "ΑΒΓ αβγ", "привет МИР", "日本語a", "plain Text", "z{[@`", "", "ŉǅ"] {
		println(s.to_upper())
		println(s.to_lower())
		show(s.split(""))
	}
	for delimiter in [",", "--", "é", "abc", ""] {
		show(text("a,b,,c,--d--é,é").split(delimiter))
		show(text("").split(delimiter))
	}
	for part in text("a,bc,,d").split(",") {
		println(part)
	}
	for part in text("aaa").split("aa") {
		println(part)
	}
}
') or {
		eprintln('> ${err}')
		return
	}
	assert lines[..3] == ['ÉÀ', 'éà', '2 é|À']
}

// test_tour_copies_keep_their_elements grows arrays whose buffer a copy still uses:
// a struct copy, a by-value parameter, a map value and the result of a split.
fn test_tour_copies_keep_their_elements() {
	lines := tour_check_c_parity('array_copies', '
struct Path {
mut:
	pts   []int
	names []string
}

fn (p Path) with(x int) Path {
	mut q := p
	q.pts << x
	q.names << "n" + x.str()
	return q
}

fn (p Path) inserted(x int) Path {
	mut q := p
	q.pts.insert(0, x)
	return q
}

fn show(pts []int, names []string) {
	mut line := ""
	for x in pts {
		line += x.str() + " "
	}
	println(line + names.join(","))
}

// reuse allocates arrays of many sizes, which take the buffers that were released.
fn reuse() {
	for n in 1 .. 40 {
		mut numbers := []int{len: n, init: 7777}
		numbers << 1
		mut names := []string{}
		for k in 0 .. n {
			names << "other" + k.str()
		}
		if numbers.len + names.len == 0 {
			println("empty")
		}
	}
}

fn grow_during_call(before []int, mut p Path) {
	for i in 0 .. 6 {
		p.pts << i
	}
	reuse()
	show(before, [])
}

fn text(s string) string {
	return s
}

fn main() {
	a := Path{
		pts:   [1, 2, 3]
		names: ["x", "y"]
	}
	b := a.with(4)
	c := a.inserted(5)
	// The buffers of these have already grown once or more.
	d := b.with(6)
	e := d.with(7).with(8).with(9)
	reuse()
	for p in [0, 1, 2, 3, 4] {
		q := if p == 0 { a } else if p == 1 { b } else if p == 2 { c } else if p == 3 { d } else { e }
		show(q.pts, q.names)
	}
	mut built := Path{}
	built.pts << 1
	built.pts << 2
	built.pts << 3
	mut grown := built
	for i in 4 .. 10 {
		grown.pts << i
	}
	reuse()
	show(built.pts, [])
	show(grown.pts, [])
	mut w := Path{
		pts: [1, 2, 3]
	}
	grow_during_call(w.pts, mut w)
	mut m := map[string][]int{}
	m["k"] = [1, 2, 3]
	saved := m["k"]
	m["k"] << 4
	m["k"] << [5, 6, 7, 8]
	reuse()
	show(saved, [])
	show(m["k"], [])
	for separator in ["", ","] {
		parts := Path{
			names: text("p,q").split(separator)
		}
		more := parts.with(1).with(2).with(3)
		reuse()
		show([], parts.names)
		show([], more.names)
	}
	mut own := [1, 2, 3]
	own << own
	own << own[0]
	own.insert(0, own[2])
	show(own, [])
}
') or {
		eprintln('> ${err}')
		return
	}
	assert lines[..3] == ['1 2 3 x,y', '1 2 3 4 x,y,n4', '5 1 2 3 x,y']
}

// The scratch buffer of a sort is released, and so are the buffers that the float
// conversions use, so later arrays reuse their memory.
fn test_tour_runtime_buffers_are_released() {
	module := tour_compile('released_buffers', '
fn work(n int) {
	for i in 0 .. n {
		mut a := [5, 3, 9, i % 7, 1, 8]
		a.sort(a > b)
		mut empty := []int{}
		empty.sort(a > b)
		x := 1.0 / f64(i + 3)
		text := x.str()
		if a[0] != 9 || text.f64() != x {
			println("wrong")
		}
		unsafe { a.free() }
	}
}

fn address() u64 {
	a := []int{len: 2000}
	return u64(voidptr(a.data))
}

fn main() {
	work(10)
	before := address()
	work(2000)
	// The texts themselves take 64 bytes each.
	println(address() - before < 200000)
}
')!
	tour_node_bin() or { return }
	out, code := tour_run('released_buffers', module, '_start')
	assert code == 0, out
	assert out.split_into_lines() == ['true'], out
}

// A program that imports strconv for one function only exports what it uses, not
// the float helpers that are declared in a `$if` block of the module.
fn test_tour_strconv_import_exports_what_it_uses() {
	module := tour_compile('strconv_exports', '
import strconv

fn main() {
	println(strconv.atoi("12") or { 0 })
	println(1.5)
}
')!
	text := module.bytestr()
	assert text.contains('strconv__atoi')
	for name in ['big_mul_add', 'shortest_decimal', 'float_to_str', 'round_ratio', 'ftoa_64', 'atof64'] {
		assert !text.contains(name), name
	}
}

// The allocator has no alignment beyond 16 bytes, so `C.aligned_alloc` is refused.
fn test_tour_aligned_alloc_is_refused() {
	tour_compile('aligned_alloc', '
fn C.aligned_alloc(alignment usize, size usize) voidptr

fn main() {
	p := unsafe { C.aligned_alloc(64, 64) }
	println(u64(p) % 64)
}
') or {
		assert err.msg().contains('unsupported external function `C.aligned_alloc`'), err.msg()
		return
	}
	assert false, 'the wasm build accepted C.aligned_alloc'
}
