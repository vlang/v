// vlib/time/time.wasm.v and vlib/os/os_env.wasm.v hold the WASI clock, sleep
// and environment readers of the wasm backend. The C backend compiles
// `.wasm.v` files too, and `wasm32` is true for `-os wasm32_emscripten`, so no
// `WASM.*` call may reach the C output: a C build for Emscripten keeps the
// time.c.v and environment.c.v implementations. There is no host C syntax
// check here: the time/sync C code uses sem_timedwait, which the macOS headers
// lack, so only the Emscripten SDK could compile this output.
import os

const vexe = @VEXE

const work_dir = os.join_path(os.vtmp_dir(), 'wasm32_emscripten_time_env_${os.getpid()}')

const probe_source = 'import os
import time

fn main() {
	println(time.unix_now())
	println(time.ticks())
	println(time.sys_mono_now())
	time.sleep(time.millisecond)
	println(os.getenv("HOME"))
	println(os.getenv_opt("HOME") or { "" })
	println(os.environ().len)
}
'

fn test_emscripten_c_output_keeps_the_c_clock_and_environment_readers() {
	os.mkdir_all(work_dir) or { panic(err) }
	defer {
		os.rmdir_all(work_dir) or {}
	}
	source := os.join_path(work_dir, 'probe.v')
	c_file := os.join_path(work_dir, 'probe.c')
	os.write_file(source, probe_source) or { panic(err) }
	res := os.exec([vexe, '-os', 'wasm32_emscripten', '-o', c_file, source])
	assert res.exit_code == 0, res.output
	c_code := os.read_file(c_file) or { panic(err) }
	assert c_code.contains('time__unix_now(')
	assert c_code.contains('os__environ(')
	assert !c_code.contains('clock_time_get')
	assert !c_code.contains('poll_oneoff')
	assert !c_code.contains('environ_sizes_get')
	assert !c_code.contains('environ_get(')
	assert !c_code.contains('unknown__')
	assert !c_code.contains('WASM')
}
