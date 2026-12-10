import os

const example_dir = os.dir(@FILE)

fn find_tool(name string) !string {
	return os.find_abs_path_of_executable(name)
}

// test_cortex_m_hello_runs_under_qemu builds the example for a Cortex-M3 and
// checks the output of the firmware running in QEMU. It is skipped when the ARM
// toolchain or QEMU is not installed.
fn test_cortex_m_hello_runs_under_qemu() {
	arm_gcc := find_tool('arm-none-eabi-gcc') or { return }
	qemu := find_tool('qemu-system-arm') or { return }
	_ := arm_gcc
	tmp := os.join_path(os.temp_dir(), 'v_cortex_m_${os.getpid()}')
	os.mkdir_all(tmp)!
	defer {
		os.rmdir_all(tmp) or {}
	}
	elf := os.join_path(tmp, 'hello.elf')
	build := os.exec_opt([
		@VEXE,
		'-nocache',
		'-cc',
		'arm-none-eabi-gcc',
		'-os',
		'linux',
		'-arch',
		'arm32',
		'-freestanding',
		'-target-libc-headers',
		'-bare-builtin-dir',
		os.join_path(example_dir, 'bare'),
		'-enable-globals',
		'-cflags',
		'-mcpu=cortex-m3 -mthumb',
		'-ldflags',
		'-static -T ${os.join_path(example_dir, 'lm3s6965.ld')} -lc -lgcc',
		'-o',
		elf,
		os.join_path(example_dir, 'hello.v'),
	])!
	assert build.exit_code == 0, build.output
	// QEMU may report a nonzero status after the firmware exits cleanly, so
	// take the output from either the result or the error and assert on it.
	run := os.exec_opt([
		qemu,
		'-M',
		'lm3s6965evb',
		'-kernel',
		elf,
		'-nographic',
		'-semihosting-config',
		'enable=on,target=native',
	]) or {
		os.Result{
			exit_code: -1
			output:    err.msg()
		}
	}
	assert run.output.contains('Hello from V on Cortex-M!'), run.output
	assert run.output.contains('1 + 2 = 3'), run.output
}
