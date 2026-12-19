// On wasm32, linear memory starts at address 0 and holds static data and the
// stack in its first 64 KiB. The builtin memory wrappers (vmemcpy, vmemmove,
// vmemcmp, vmemset) and string helpers must not treat those addresses as nil,
// or map stores and copies of stack values are silently dropped.
import os

const vexe = @VEXE

const vroot = os.dir(vexe)

const work_dir = os.join_path(os.vtmp_dir(), 'wasm32_low_address_memory_${os.getpid()}')

const probe_source = 'fn main() {
	mut m := map[int]int{}
	m[42] = 7
	println(m[42])
	mut s := map[string]int{}
	s["a"] = 5
	println(s["a"])
	src := [4]u8{init: u8(index + 1)}
	mut dst := [4]u8{}
	unsafe { vmemcpy(&dst[0], &src[0], 4) }
	println(dst)
	unsafe { vmemmove(&dst[1], &dst[0], 3) }
	println(dst)
	println(unsafe { vmemcmp(&dst[0], &src[0], 4) })
	unsafe { vmemset(&dst[0], 9, 4) }
	println(dst)
	low := unsafe { tos(&src[0], 4) }
	println(low.starts_with(unsafe { tos(&src[0], 2) }))
	println(low.ends_with(unsafe { tos(&src[2], 2) }))
	println(low.index(unsafe { tos(&src[1], 2) }) or { -1 })
}
'

const expected_output = '7
5
[1, 2, 3, 4]
[1, 1, 2, 3]
-1
[9, 9, 9, 9]
true
true
1'

// v_install_segfault_handler is referenced by V's C output but defined in a
// helper file that is not part of it; weak, so a real definition wins.
const stub_source = '__attribute__((weak)) void v_install_segfault_handler(void* fallback, void* main_argv) {}
__attribute__((weak)) void v_segfault_set_printing_backtrace(int active) {}
'

fn testsuite_begin() {
	os.mkdir_all(work_dir) or { panic(err) }
	os.write_file(os.join_path(work_dir, 'probe.v'), probe_source) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(work_dir) or {}
}

fn run(args []string) os.Result {
	res := os.exec(args)
	assert res.exit_code == 0, '`${args.join(' ')}` failed:\n${res.output}'
	return res
}

fn test_native_behaviour() {
	probe := os.join_path(work_dir, 'probe.v')
	exe := os.join_path(work_dir, 'probe_native')
	run([vexe, '-o', exe, probe])
	res := run([exe])
	assert res.output.trim_space() == expected_output
}

fn test_wasm32_emscripten_low_addresses() {
	if os.user_os() == 'windows' {
		return
	}
	emcc := os.find_abs_path_of_executable('emcc') or {
		println('skipping ${@FN} since `emcc` is not found')
		return
	}
	node := os.find_abs_path_of_executable('node') or {
		println('skipping ${@FN} since `node` is not found')
		return
	}
	probe := os.join_path(work_dir, 'probe.v')
	c_file := os.join_path(work_dir, 'probe.c')
	stub := os.join_path(work_dir, 'stub.c')
	js_file := os.join_path(work_dir, 'probe.js')
	os.write_file(stub, stub_source)!
	run([vexe, '-os', 'wasm32_emscripten', '-gc', 'none', '-o', c_file, probe])
	atomic_include := os.join_path(vroot, 'thirdparty', 'stdatomic', 'nix')
	run([emcc, '-w', '-sALLOW_MEMORY_GROWTH', '-I' + atomic_include, c_file, stub, '-o', js_file])
	res := run([node, js_file])
	assert res.output.trim_space() == expected_output
}
