// Regressions for the native inline-asm lowering (secondary outputs, the unsuffixed
// `div`, wide immediates), hosted wait4 and fork/execve, the aligned allocation
// of the freestanding runtime, and the macOS arm64 freestanding build.
import os
import v.cmdexec
import v.util.vtest.native_fixture

const vexe = @VEXE

const native_asm_program = "import math.bits

fn check_secondary_outputs_and_div() {
	hi, lo := bits.mul_add_64(u64(0x123456789abcdef0), u64(0xfedcba9876543210), u64(0xffffffffffffffff))
	q, r := bits.div_64(0, 100, 7)
	println(hi.hex() + ' ' + lo.hex() + ' ' + q.str() + ' ' + r.str())
}

fn check_wide_immediates() {
	initial := u64(1)
	mut result := u64(0)
	asm amd64 {
		addq rax, 256
		subq rax, -129
		xorq rax, 0x7fff0000
		; =a (result)
		; a (initial)
		; cc
	}
	println(result)
}

fn main() {
	check_secondary_outputs_and_div()
	check_wide_immediates()
}
"

const posix_memalign_source = "
fn C.posix_memalign(memptr &voidptr, alignment usize, size usize) int
fn C.realloc(ptr voidptr, size usize) voidptr
fn C.free(ptr voidptr)
fn C.malloc(size usize) voidptr

fn check_fill(p voidptr, size int, seed int) bool {
	mut b := &u8(p)
	for i in 0 .. size {
		unsafe {
			b[i] = u8((i + seed) & 0xff)
		}
	}
	for i in 0 .. size {
		if unsafe { b[i] } != u8((i + seed) & 0xff) {
			return false
		}
	}
	return true
}

fn check_posix_memalign() {
	mut bad := 0
	mut p := voidptr(0)
	for align in [16, 32, 64, 256, 4096, 16384] {
		for size in [1, 100, 5000, 70000] {
			rc := C.posix_memalign(&p, usize(align), usize(size))
			if rc != 0 || u64(p) % u64(align) != 0 || !check_fill(p, size, align) {
				bad++
				continue
			}
			C.free(p)
		}
	}
	if C.posix_memalign(&p, usize(3), usize(10)) != 22 {
		bad++
	}
	mut q := voidptr(0)
	C.posix_memalign(&q, usize(64), usize(100))
	check_fill(q, 100, 7)
	r := C.realloc(q, usize(300))
	mut ok := true
	for i in 0 .. 100 {
		if unsafe { (&u8(r))[i] } != u8((i + 7) & 0xff) {
			ok = false
		}
	}
	if !ok {
		bad++
	}
	C.free(r)
	C.free(C.malloc(usize(64)))
	println('bad=' + bad.str())
}
"

const native_asm_imm_too_wide_program = 'fn main() {
	mut result := u64(0)
	asm amd64 {
		xorq rax, 0x80000000
		; =a (result)
		; a (result)
		; cc
	}
	println(result)
}
'

const linux_process_probes = $embed_file('testdata/linux_process_probes.vv')

const hosted_process_program = "import os
fn main() {
	match os.args[1] {
		'wait4' { check_wait4_rusage() }
		'fork_execve' { check_fork_execve() }
		else { panic('unexpected process case') }
	}
}
"

const fork_execve_output = 'reaped=true exit=7\nchild: 2\nexit2=3\n'

const file_close_source = "
fn check_file_close(path string) ! {
	os.write_file(path, 'abc')!
	println(os.read_file(path)!)
}
"

const freestanding_runtime_program = "import os
${posix_memalign_source}${file_close_source}
fn main() {
	match os.args[1] {
		'posix_memalign' { check_posix_memalign() }
		'fork_execve' { check_fork_execve() }
		'file_close' { check_file_close(os.args[2])! }
		else { panic('unexpected freestanding runtime case') }
	}
}
"

// test_native_asm_lowering checks secondary outputs, unsuffixed division, and
// arithmetic immediates that require more than eight bits.
fn test_native_asm_lowering() {
	// The amd64 backend builds only on, and for, linux/amd64.
	$if !(linux && amd64) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native_asm_regress_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, native_asm_program)!
	exe := os.join_path(root, 'main')
	build := native_fixture.run('amd64', vexe, os.join_path(root, 'compiler'), [vexe, '-nocache',
		'-b', 'amd64', '-o', exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output == '121fa00ad77d7423 236d88fe5618ceff 14 2\n2147418498\n', run.output
}

// Run each freestanding runtime probe in its own process from the same build.
// A wrong close syscall can fork the file probe, causing it to print again.
fn test_linux_amd64_freestanding_runtime() {
	$if !amd64 || !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'freestanding_runtime_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, freestanding_runtime_program + linux_process_probes.to_string())!
	exe := os.join_path(root, 'main')
	build := native_fixture.run('amd64', vexe, os.join_path(root, 'compiler'), [vexe, '-nocache',
		'-freestanding', '-b', 'amd64', '-o', exe, source])
	assert build.exit_code == 0, build.output
	assert_probe_output([exe, 'posix_memalign'], 'bad=0\n')
	assert_probe_output([exe, 'fork_execve'], fork_execve_output)
	assert_probe_output([exe, 'file_close', os.join_path(root, 'data.txt')], 'abc\n')
}

// test_native_asm_rejects_out_of_range_immediates checks the diagnostic for
// immediates that cannot be encoded as a sign-extended 32-bit operand.
fn test_native_asm_rejects_out_of_range_immediates() {
	$if !amd64 || !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native_asm_imm_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	wide_source := os.join_path(root, 'wide.v')
	os.write_file(wide_source, native_asm_imm_too_wide_program)!
	wide := native_fixture.run('amd64', vexe, os.join_path(root, 'compiler'), [vexe, '-nocache',
		'-b', 'amd64', '-o', os.join_path(root, 'wide'), wide_source])
	assert wide.exit_code != 0, wide.output
	assert wide.output.contains('does not fit a sign-extended 32-bit immediate'), wide.output
}

// test_linux_process_syscalls checks the hosted versions of wait4 and fork/execve.
fn test_linux_process_syscalls() {
	$if !linux || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'linux_process_syscalls_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	hosted := os.join_path(root, 'hosted')
	os.write_file(source, hosted_process_program + linux_process_probes.to_string())!
	hosted_build := os.exec([vexe, '-nocache', '-o', hosted, source])
	assert hosted_build.exit_code == 0, hosted_build.output
	assert_probe_output([hosted, 'wait4'], 'true 3 true\n')
	assert_probe_output([hosted, 'fork_execve'], fork_execve_output)
}

fn assert_probe_output(args []string, expected string) {
	run := os.exec(args)
	assert run.exit_code == 0, '${args}: ${run.output}'
	assert run.output == expected, '${args}: ${run.output}'
}

const macos_arm64_freestanding_program = "import os

fn helper() int {
	return 1
}

fn main() {
	path := os.args[1]
	os.write_file(path, 'abc')!
	println(os.read_file(path)!)
	println(os.getenv('V_FREESTANDING_PROBE'))
	if os.args.len > 2 {
		helper := fn () int {
			return 2
		}
		println(helper())
	}
	println(helper())
	narrow := i32(os.args.len) - 10
	println(narrow >>> 28)
	print(os.get_raw_line())
}
"

// test_macos_arm64_freestanding_builds_and_runs checks that `-freestanding` on the
// native arm64 backend takes the macos_bare runtime: the os module's bf_* surface
// resolves, `-b arm64` selects the arm64 asm, and the result is an
// arm64 Mach-O whose stdin line reader does not import libSystem's getline (its
// line would be freed by the runtime's own free). On Apple Silicon the binary also
// runs its syscalls, a block-local function value that shadows a function, and
// `>>>` on a negative i32.
fn test_macos_arm64_freestanding_builds_and_runs() {
	$if !macos || !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'macos_arm64_freestanding_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, macos_arm64_freestanding_program)!
	exe := os.join_path(root, 'main')
	build := native_fixture.run('arm64', vexe, os.join_path(root, 'compiler'), [vexe, '-nocache',
		'-freestanding', '-os', 'macos', '-b', 'arm64', '-o', exe, source])
	assert build.exit_code == 0, build.output
	header := os.read_bytes(exe)!
	assert header.len > 8
	// MH_MAGIC_64 followed by CPU_TYPE_ARM64, both little endian
	assert header[0..8] == [u8(0xcf), 0xfa, 0xed, 0xfe, 0x0c, 0x00, 0x00, 0x01]
	assert !header.bytestr().contains('_getline')
	$if macos && arm64 {
		data := os.join_path(root, 'data.txt')
		run := cmdexec.run_in_merged_with_env('sh', ['-c', 'printf "line\\nrest" | "$@"', 'sh',
			exe, data, 'shadow'], '', {
			'V_FREESTANDING_PROBE': 'probe'
		})
		assert run.exit_code == 0, run.output
		// argc 3: the local `helper` gives 2 inside its block and the function 1 after
		// it, and -7 >>> 28 is 15 at 32 bits
		assert run.output == 'abc\nprobe\n2\n1\n15\nline\n', run.output
	}
}
