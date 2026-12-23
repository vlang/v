// Minimal WASI Preview 1 host services for command-line WebAssembly programs.
module wasi

import crypto.rand
import os
import time
import wasm.runtime

// Exit is returned by proc_exit without terminating the embedding application.
pub struct Exit {
pub:
	status int
}

// msg describes the guest exit.
pub fn (e Exit) msg() string { return 'WebAssembly exited with status ${e.status}' }

// code returns the guest exit status.
pub fn (e Exit) code() int { return e.status }

fn put_u32(mut vm runtime.Instance, address u32, value u32) ! {
	vm.write_memory(address, [u8(value), u8(value >> 8), u8(value >> 16), u8(value >> 24)])!
}

fn get_u32(data []u8, offset int) u32 {
	return u32(data[offset]) | (u32(data[offset + 1]) << 8) | (u32(data[offset + 2]) << 16) | (u32(data[offset + 3]) << 24)
}

fn get_u64(data []u8, offset int) u64 {
	mut value := u64(0)
	for i in 0 .. 8 {
		value |= u64(data[offset + i]) << (i * 8)
	}
	return value
}

fn fd_write(mut vm runtime.Instance, args []runtime.Value) ![]runtime.Value {
	fd := args[0].as_i32()
	if fd != 1 && fd != 2 { return [runtime.Value.i32(8)] }
	iovs := u32(args[1].bits)
	count := u32(args[2].bits)
	if count > 0x1fffffff { return [runtime.Value.i32(21)] }
	result := u32(args[3].bits)
	vm.read_memory(result, 4)!
	vectors := vm.read_memory(iovs, count * 8)!
	mut output := if fd == 1 { os.stdout() } else { os.stderr() }
	mut written := u32(0)
	for i in 0 .. int(count) {
		address := get_u32(vectors, i * 8)
		length := get_u32(vectors, i * 8 + 4)
		data := vm.read_memory(address, length)!
		n := output.write(data) or { return [runtime.Value.i32(29)] }
		written += u32(n)
		if n < data.len { break }
	}
	put_u32(mut vm, result, written)!
	return [runtime.Value.i32(0)]
}

fn fd_read(mut vm runtime.Instance, args []runtime.Value) ![]runtime.Value {
	if args[0].as_i32() != 0 { return [runtime.Value.i32(8)] }
	return read_input(mut vm, args, os.stdin())
}

fn read_input(mut vm runtime.Instance, args []runtime.Value, input os.File) ![]runtime.Value {
	count := u32(args[2].bits)
	if count > 0x1fffffff { return [runtime.Value.i32(21)] }
	result := u32(args[3].bits)
	vm.read_memory(result, 4)!
	vectors := vm.read_memory(u32(args[1].bits), count * 8)!
	mut total := u32(0)
	for i in 0 .. int(count) {
		address := get_u32(vectors, i * 8)
		length := get_u32(vectors, i * 8 + 4)
		if length == 0 { continue }
		mut data := vm.read_memory(address, length)!
		n := input.read(mut data) or {
			if err is os.Eof { break }
			return [runtime.Value.i32(29)]
		}
		vm.write_memory(address, data[..n])!
		total += u32(n)
		if n < data.len { break }
	}
	put_u32(mut vm, result, total)!
	return [runtime.Value.i32(0)]
}

fn proc_exit(mut vm runtime.Instance, args []runtime.Value) ![]runtime.Value {
	_ = vm
	return Exit{ status: int(u32(args[0].bits)) }
}

fn random_get(mut vm runtime.Instance, args []runtime.Value) ![]runtime.Value {
	buf := u32(args[0].bits)
	len := u32(args[1].bits)
	if len == 0 {
		return [runtime.Value.i32(0)]
	}
	mut bytes := []u8{len: int(len)}
	rand.read(mut bytes) or { return [runtime.Value.i32(29)] }
	vm.write_memory(buf, bytes)!
	return [runtime.Value.i32(0)]
}

fn clock_time_get(mut vm runtime.Instance, args []runtime.Value) ![]runtime.Value {
	clock_id := u32(args[0].bits)
	result := u32(args[2].bits)
	mut ns := u64(0)
	match clock_id {
		0 {
			// Realtime: nanoseconds since the UNIX epoch.
			ns = u64(time.now().unix_nano())
		}
		1 {
			// Monotonic: nanoseconds since an arbitrary start, for elapsed time.
			ns = time.sys_mono_now()
		}
		else {
			return [runtime.Value.i32(58)] // ENOTSUP
		}
	}
	vm.write_memory(result, [u8(ns), u8(ns >> 8), u8(ns >> 16), u8(ns >> 24), u8(ns >> 32),
		u8(ns >> 40), u8(ns >> 48), u8(ns >> 56)])!
	return [runtime.Value.i32(0)]
}

fn poll_oneoff(mut vm runtime.Instance, args []runtime.Value) ![]runtime.Value {
	in_addr := u32(args[0].bits)
	out_addr := u32(args[1].bits)
	nsubscriptions := u32(args[2].bits)
	nevents_addr := u32(args[3].bits)
	if nsubscriptions == 0 || nsubscriptions > 0xffff {
		return [runtime.Value.i32(28)] // EINVAL
	}
	// Only clock subscriptions make the host wait. The subscription is 48
	// bytes: type at 8, clock id at 16, timeout at 24, and both clocks count
	// nanoseconds. The longest requested timeout is enough: all are relative.
	mut wait_ns := u64(0)
	for i in 0 .. int(nsubscriptions) {
		sub := vm.read_memory(in_addr + u32(i) * 48, 48)!
		if sub[8] != 0 {
			continue
		}
		clock_id := get_u32(sub, 16)
		timeout := get_u64(sub, 24)
		if clock_id in [u32(0), u32(1)] && timeout > wait_ns {
			wait_ns = timeout
		}
	}
	if wait_ns > 0 {
		time.sleep(time.Duration(i64(wait_ns)))
	}
	// Every subscription completes successfully; an event is 32 bytes and its
	// userdata is copied from the subscription so the guest can match them.
	for i in 0 .. int(nsubscriptions) {
		sub := vm.read_memory(in_addr + u32(i) * 48, 48)!
		mut event := []u8{len: 32}
		for j in 0 .. 8 {
			event[j] = sub[j]
		}
		vm.write_memory(out_addr + u32(i) * 32, event)!
	}
	put_u32(mut vm, nevents_addr, nsubscriptions)!
	return [runtime.Value.i32(0)]
}

fn environ_sizes_get(mut vm runtime.Instance, args []runtime.Value) ![]runtime.Value {
	envs := os.environ()
	mut size := u64(0)
	for name, value in envs {
		size += u64(name.len) + 1 + u64(value.len) + 1
	}
	if size > 0xffffffff {
		return error('WASI environment too large')
	}
	put_u32(mut vm, u32(args[0].bits), u32(envs.len))!
	put_u32(mut vm, u32(args[1].bits), u32(size))!
	return [runtime.Value.i32(0)]
}

fn environ_get(mut vm runtime.Instance, args []runtime.Value) ![]runtime.Value {
	envs := os.environ()
	mut pointers := u64(u32(args[0].bits))
	mut address := u64(u32(args[1].bits))
	for name, value in envs {
		entry := '${name}=${value}'
		if pointers + 4 > 0x100000000 || address + u64(entry.len) + 1 > 0x100000000 {
			return error('WASI environment out of bounds')
		}
		put_u32(mut vm, u32(pointers), u32(address))!
		vm.write_memory(u32(address), entry.bytes())!
		vm.write_memory(u32(address + u64(entry.len)), [u8(0)])!
		pointers += 4
		address += u64(entry.len) + 1
	}
	return [runtime.Value.i32(0)]
}

fn host(name string, parameters []runtime.ValueType, results []runtime.ValueType, callback runtime.Callback) runtime.HostFunction {
	return runtime.HostFunction{
		module:    'wasi_snapshot_preview1'
		name:      name
		signature: runtime.Signature{parameters, results}
		callback:  callback
	}
}

// imports supplies stdio, process exit, arguments, and the process environment.
// No filesystem or network access is provided. Include argv[0] in args.
pub fn imports(args []string) []runtime.HostFunction {
	guest_args := args.clone()
	return [
		host('fd_write', [.i32, .i32, .i32, .i32], [.i32], fd_write),
		host('fd_read', [.i32, .i32, .i32, .i32], [.i32], fd_read),
		host('proc_exit', [.i32], [], proc_exit),
		host('random_get', [.i32, .i32], [.i32], random_get),
		host('clock_time_get', [.i32, .i64, .i32], [.i32], clock_time_get),
		host('poll_oneoff', [.i32, .i32, .i32, .i32], [.i32], poll_oneoff),
		host('environ_sizes_get', [.i32, .i32], [.i32], environ_sizes_get),
		host('environ_get', [.i32, .i32], [.i32], environ_get),
		host('args_sizes_get', [.i32, .i32], [.i32], fn [guest_args] (mut vm runtime.Instance, values []runtime.Value) ![]runtime.Value {
			mut size := u64(0)
			for arg in guest_args { size += u64(arg.len) + 1 }
			if size > 0xffffffff { return error('WASI arguments too large') }
			put_u32(mut vm, u32(values[0].bits), u32(guest_args.len))!
			put_u32(mut vm, u32(values[1].bits), u32(size))!
			return [runtime.Value.i32(0)]
		}),
		host('args_get', [.i32, .i32], [.i32], fn [guest_args] (mut vm runtime.Instance, values []runtime.Value) ![]runtime.Value {
			mut pointers := u64(u32(values[0].bits))
			mut address := u64(u32(values[1].bits))
			for arg in guest_args {
				if pointers + 4 > 0x100000000 || address + u64(arg.len) + 1 > 0x100000000 {
					return error('WASI arguments out of bounds')
				}
				put_u32(mut vm, u32(pointers), u32(address))!
				vm.write_memory(u32(address), arg.bytes())!
				vm.write_memory(u32(address + u64(arg.len)), [u8(0)])!
				pointers += 4
				address += u64(arg.len) + 1
			}
			return [runtime.Value.i32(0)]
		}),
	]
}
