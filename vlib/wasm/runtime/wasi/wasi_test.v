module wasi

import os
import time
import wasm
import wasm.runtime

fn test_wasi_arguments_environment_and_exit() ! {
	mut m := wasm.Module{}
	m.assign_memory('memory', true, 1, 1)
	for name in ['args_sizes_get', 'args_get', 'environ_sizes_get', 'environ_get'] {
		m.new_function_import('wasi_snapshot_preview1', name, [.i32_t, .i32_t], [.i32_t])
	}
	m.new_function_import('wasi_snapshot_preview1', 'proc_exit', [.i32_t], [])
	mut f := m.new_function('args', [], [])
	f.i32_const(0)
	f.i32_const(4)
	f.call_import('wasi_snapshot_preview1', 'args_sizes_get')
	f.drop()
	f.i32_const(8)
	f.i32_const(64)
	f.call_import('wasi_snapshot_preview1', 'args_get')
	f.drop()
	f.i32_const(24)
	f.i32_const(28)
	f.call_import('wasi_snapshot_preview1', 'environ_sizes_get')
	f.drop()
	f.i32_const(1024)
	f.i32_const(4096)
	f.call_import('wasi_snapshot_preview1', 'environ_get')
	f.drop()
	m.commit(f, true)
	mut exit_fn := m.new_function('exit', [.i32_t], [])
	exit_fn.local_get(0)
	exit_fn.call_import('wasi_snapshot_preview1', 'proc_exit')
	m.commit(exit_fn, true)
	mod := runtime.load(m.compile())!
	mut vm := runtime.instantiate(mod, imports(['guest.wasm', 'hello world']), runtime.Config{})!
	vm.call('args', [])!
	meta := vm.read_memory(0, 32)!
	assert get_u32(meta, 0) == 2
	assert get_u32(meta, 4) == 23
	assert get_u32(meta, 8) == 64
	assert get_u32(meta, 12) == 75
	assert vm.read_memory(64, 23)!.bytestr() == 'guest.wasm\x00hello world\x00'
	// The host serves this process's environment, so the expected values are
	// derived from os.environ rather than hardcoded.
	envs := os.environ()
	mut want_size := 0
	for name, value in envs {
		want_size += name.len + 1 + value.len + 1
	}
	env_count := int(get_u32(meta, 24))
	assert env_count == envs.len
	assert int(get_u32(meta, 28)) == want_size
	raw_pointers := vm.read_memory(1024, u32(env_count * 4))!
	raw_env := vm.read_memory(4096, u32(want_size))!
	mut want := []string{}
	for name, value in envs {
		want << '${name}=${value}'
	}
	want.sort()
	mut got := []string{}
	for i in 0 .. env_count {
		offset := int(get_u32(raw_pointers, i * 4)) - 4096
		mut end := offset
		for end < raw_env.len && raw_env[end] != 0 {
			end++
		}
		got << raw_env[offset..end].bytestr()
	}
	got.sort()
	assert got == want
	mut exited := false
	vm.call('exit', [runtime.Value.i32(7)]) or {
		assert err is Exit
		assert err.code() == 7
		exited = true
	}
	assert exited
	vm.call('args', [])!
}

fn test_wasi_read_skips_empty_buffers_and_reports_eof() ! {
	path := os.join_path(os.vtmp_dir(), 'wasi_stdin_${os.getpid()}')
	os.write_file(path, 'abc')!
	defer { os.rm(path) or {} }
	mut input := os.open(path)!
	defer { input.close() }

	mut m := wasm.Module{}
	m.assign_memory('memory', true, 1, 1)
	mut vm := runtime.instantiate(runtime.load(m.compile())!, [], runtime.Config{})!
	// An empty iovec, a buffer that fits the input exactly, and a buffer that sees EOF.
	put_u32(mut vm, 8, 64)!
	put_u32(mut vm, 12, 3)!
	put_u32(mut vm, 16, 67)!
	put_u32(mut vm, 20, 2)!
	args := [runtime.Value.i32(0), runtime.Value.i32(0), runtime.Value.i32(3), runtime.Value.i32(24)]
	assert read_input(mut vm, args, input)![0].as_i32() == 0
	assert get_u32(vm.read_memory(24, 4)!, 0) == 3
	assert vm.read_memory(64, 5)! == [u8(`a`), `b`, `c`, 0, 0]

	// A read that starts at EOF must still store a zero byte count.
	assert read_input(mut vm, args, input)![0].as_i32() == 0
	assert get_u32(vm.read_memory(24, 4)!, 0) == 0
}

fn test_wasi_poll_oneoff_sleeps_for_a_clock_subscription() ! {
	mut m := wasm.Module{}
	m.assign_memory('memory', true, 1, 1)
	m.new_function_import('wasi_snapshot_preview1', 'poll_oneoff', [.i32_t, .i32_t, .i32_t, .i32_t], [.i32_t])
	mut f := m.new_function('wait', [], [])
	f.i32_const(0) // subscriptions
	f.i32_const(64) // events
	f.i32_const(1) // one subscription
	f.i32_const(96) // resulting event count
	f.call_import('wasi_snapshot_preview1', 'poll_oneoff')
	f.drop()
	m.commit(f, true)
	mut vm := runtime.instantiate(runtime.load(m.compile())!, imports([]), runtime.Config{})!
	// A relative monotonic clock subscription for 10 ms: type 0 at offset 8,
	// clock id 1 at 16, and the timeout as a little-endian u64 at 24.
	put_u32(mut vm, 16, 1)!
	put_u32(mut vm, 24, 10_000_000)!
	put_u32(mut vm, 28, 0)!
	started := time.sys_mono_now()
	vm.call('wait', [])!
	elapsed := time.sys_mono_now() - started
	assert get_u32(vm.read_memory(96, 4)!, 0) == 1
	assert elapsed >= 9_000_000, 'slept only ${elapsed} ns'
}
