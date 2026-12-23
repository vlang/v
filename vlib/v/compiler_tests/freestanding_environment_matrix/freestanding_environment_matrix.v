// Helpers shared by freestanding_environment_test.v and
// freestanding_environment_autofree_test.v. The two halves of the environment matrix
// run as separate test files: together they took longer than the 300 s limit of one
// test on a loaded CI runner.
module freestanding_environment_matrix

import encoding.binary as endian
import os
import time

// run_fixture runs an environment fixture through its launcher with a 30 s limit.
pub fn run_fixture(command []string) os.Result {
	mut child := os.new_process(command[0])
	child.set_args(command[1..])
	child.set_redirect_stdio_merged()
	child.run()
	defer { child.close() }
	deadline := time.sys_mono_now() + u64(30 * time.second)
	for child.is_alive() && time.sys_mono_now() < deadline { time.sleep(time.millisecond) }
	timed_out := child.is_alive()
	if timed_out { child.signal_kill() }
	child.wait()
	output := child.stdout_slurp()
	assert !timed_out, '${command}: environment fixture timed out: ${output}'
	return os.Result{ exit_code: child.code, output: output }
}

// assert_standalone_binary checks that a freestanding output loads no libraries.
pub fn assert_standalone_binary(path string) ! {
	$if macos && arm64 {
		return
	} // This target deliberately retains libSystem.
	bytes := os.read_bytes(path)!
	$if macos {
		assert bytes.len >= 32 && endian.little_endian_u32_at(bytes, 0) == 0xfeedfacf
		assert endian.little_endian_u32_at(bytes, 24) & 4 == 0
		commands := endian.little_endian_u32_at(bytes, 16)
		limit := u64(32) + endian.little_endian_u32_at(bytes, 20)
		assert limit <= u64(bytes.len)
		mut offset := 32
		mut entries := 0
		for _ in 0 .. commands {
			assert u64(offset) + 8 <= limit
			kind := endian.little_endian_u32_at(bytes, offset)
			size := endian.little_endian_u32_at(bytes, offset + 4)
			assert size >= 8 && u64(offset) + size <= limit
			assert kind !in [u32(0xc), 0xe, 0x80000018, 0x8000001f, 0x20, 0x80000023]
			if kind == 5 { entries++ }
			offset += int(size)
		}
		assert u64(offset) == limit && entries == 1
	} $else {
		assert bytes.len >= 64 && bytes[..4] == [u8(0x7f), `E`, `L`, `F`]
		assert bytes[4] == 2 && bytes[5] == 1
		start := endian.little_endian_u64_at(bytes, 32)
		stride := endian.little_endian_u16_at(bytes, 54)
		count := endian.little_endian_u16_at(bytes, 56)
		assert stride >= 56 && start + u64(stride) * count <= u64(bytes.len)
		for index in 0 .. count {
			entry := int(start + u64(stride) * index)
			kind := endian.little_endian_u32_at(bytes, entry)
			assert kind != 3, 'freestanding output has an ELF interpreter'
			if kind == 2 {
				offset := endian.little_endian_u64_at(bytes, entry + 8)
				size := endian.little_endian_u64_at(bytes, entry + 32)
				assert offset + size <= u64(bytes.len)
				for pos := u64(0); pos + 16 <= size; pos += 16 {
					assert endian.little_endian_u64_at(bytes, int(offset + pos)) != 1, 'freestanding output loads a dynamic library'
				}
			}
		}
	}
	undefined := os.exec(['nm', '-u', path])
	assert undefined.exit_code == 0 && undefined.output.trim_space() == '', undefined.output
}
