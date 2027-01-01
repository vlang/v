import os
import v.cmdexec
import v.tests.testdata.c_compiler_choices
import v.tests.testdata.file_permission_probes
import v.util.vtest.native_fixture

const vexe = @VEXE

// Regressions for the native inline-asm lowering (secondary outputs, the unsuffixed
// `div`, wide immediates), hosted wait4 and fork/execve, the aligned allocation
// of the freestanding runtime, and the macOS arm64 freestanding build.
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

// A build with `-freestanding` links no libc: vlib/builtin/linux_bare supplies
// its `_start` and syscalls, and vlib/os supplies its own syscall wrappers
// (`$if freestanding && linux` in vlib/os/freestanding.c.v), so the os file,
// env and cwd paths here run without glibc.
const freestanding_runtime_probe = "struct Point {
	x int
	y int
}

fn probe_runtime(args []string) {
	mut nums := []int{}
	for i in 0 .. 50000 {
		nums << i
	}
	mut total := i64(0)
	for n in nums {
		total += n
	}
	mut s := ''
	for i in 0 .. 100 {
		s += i.str()
	}
	mut points := []Point{}
	for i in 0 .. 1000 {
		points << Point{i, -i}
	}
	words := 'bare metal v'.split(' ')
	mut m := map[string]int{}
	for i, w in words {
		m[w] = i
	}
	big := []u8{len: 3_000_000, init: 1}
	println([nums.len.str(), total.str(), s.len.str(), points[999].y.str(), words.join('+'),
		m['metal'].str(), big[big.len - 1].str()].join(' '))
	println(args.join(','))
	exit(7)
}
"

const freestanding_os_program = "import os

fn main() {
	\$if linux {
		args := arguments()
		if args.len > 1 && args[1] == '--runtime' {
			probe_runtime(args[2..])
			return
		}
		if args.len > 1 && args[1] == '--file-permissions' {
			write_files(args[2], args[3..])!
			return
		}
	}
	println(@CCOMPILER)
	root := os.join_path(os.dir(os.executable()), 'freestanding_os_' + os.getpid().str())
	os.rmdir_all(root) or { }
	os.mkdir_all(os.join_path_single(root, 'sub'))!
	os.write_file(os.join_path_single(root, 'a.txt'), 'hello freestanding')!
	cont := os.read_file(os.join_path_single(root, 'a.txt'))!
	println('read: ' + cont)
	if !os.exists(os.join_path_single(root, 'a.txt')) || !os.is_file(os.join_path_single(root, 'a.txt')) {
		println('stat: bad')
		return
	}
	if os.is_dir(os.join_path_single(root, 'a.txt')) || !os.is_dir(root) {
		println('stat: bad')
		return
	}
	entries_count := os.read_bytes(os.join_path_single(root, 'a.txt'))!.len
	println('bytes: ' + entries_count.str())
	mut f := os.open_file(os.join_path_single(root, 'b.bin'), 'w+')!
	f.write_string('xyz')!
	telly := f.tell()!
	f.seek(0, .start)!
	mut ibuf := []u8{len: 3}
	nb := f.read(mut ibuf)!
	f.close()
	println('file: ' + telly.str() + ' ' + nb.str() + ' ' + ibuf[0].str() + ' ' + ibuf[0].str() + ibuf[1].str() + ibuf[2].str())
	os.rename(os.join_path_single(root, 'a.txt'), os.join_path_single(root, 'c.txt'))!
	os.truncate(os.join_path_single(root, 'c.txt'), 5)!
	println('trunc: ' + os.read_file(os.join_path_single(root, 'c.txt'))!)
	entries := os.ls(root)!
	println('ls: ' + entries.contains('sub').str() + ' ' + entries.contains('c.txt').str()
		+ ' ' + entries.contains('a.txt').str())
	println('env: ' + (os.getenv('PATH').len > 1).str() + ' ' + (os.environ().len > 0).str())
	mut exe_ok := false
	\$if windows {
		exe := os.executable()
		exe_ok = exe.len > 0 && exe.contains(':')
	} \$else {
		exe_ok = os.executable().len > 0 && os.executable()[0..1] == '/'
	}
	println('exe: ' + exe_ok.str())
	println('wd: ' + (os.getwd().len > 0).str())
	os.flush()
	os.rm(os.join_path_single(root, 'c.txt'))!
	os.rmdir_all(root)!
	println('clean: ' + (!os.exists(root)).str())
	println(arguments()[1..].join(','))
}
"

// test_freestanding_os_program_runs_without_libc exercises the freestanding os
// surface. On Linux the explicit GCC and Clang cases also run the core runtime probe.
fn test_freestanding_os_program_runs_without_libc() {
	// linux_bare makes syscalls only on these.
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'freestanding_os_linux_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	program := freestanding_os_program + $if linux {
		freestanding_runtime_probe + file_permission_probes.writer_source
	} $else {
		''
	}
	os.write_file(source, program)!
	mut compilers := ['']
	for cc in ['gcc', 'clang'] {
		if _ := os.find_abs_path_of_executable(cc) {
			compilers << cc
		}
	}
	// freestanding_tls_test.v covers the TinyCC rejection on Linux.
	$if macos && amd64 {
		if os.is_file(os.join_path(os.dir(vexe), 'thirdparty', 'tcc', 'tcc.exe')) {
			rejected := os.exec([vexe, '-nocache', '-freestanding', '-cc', 'tcc', '-o',
				os.join_path(root, 'main_tcc'), source])
			assert rejected.exit_code != 0, rejected.output
			assert rejected.output.contains('-freestanding requires a C compiler with native TLS support'), rejected.output
		}
	}
	asan_job := $if linux { os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' } $else { false }
	asan_flags := $if linux && glibc ? {
		if asan_job { ['-glibc'] } else { []string{} }
	} $else {
		[]string{}
	}
	inherited_clang := c_compiler_choices.inherits_sanitizer_clang()
	// Build independent executables together. Defer a possible alias of the
	// default compiler until its program reports which compiler was used.
	mut jobs := []thread FreestandingBuild{}
	for cc in compilers {
		if c_compiler_choices.matches_default(cc, cc) || (inherited_clang && cc == 'clang') {
			continue
		}
		name := if cc == '' { 'default' } else { cc }
		jobs << spawn build_freestanding(root, source, name, cc, ...asan_flags)
	}
	mut builds := map[string]FreestandingBuild{}
	for build in jobs.wait() {
		builds[build.name] = build
	}
	mut default_cc := ''
	mut default_exe := ''
	for cc in compilers {
		name := if cc == '' { 'default' } else { cc }
		reused := c_compiler_choices.matches_default(default_cc, cc)
			|| (inherited_clang && default_cc == 'clang' && cc == 'clang')
		exe := if reused {
			default_exe
		} else {
			build := builds[name] or { build_freestanding(root, source, name, cc, ...asan_flags) }
			build.checked_exe()!
		}
		if !reused {
			run := os.exec([exe, 'first', 'second'])
			assert run.exit_code == 0, '${name}: ${run.output}'
			compiler, output := run.output.split_once('\n') or { panic(run.output) }
			expected := 'read: hello freestanding\nbytes: 18\nfile: 3 3 120 120121122\ntrunc: hello\nls: true true false\nenv: true true\nexe: true\nwd: true\nclean: true\nfirst,second\n'
			assert output == expected, '${name}: ${run.output}'
			if cc == '' {
				default_cc = compiler
				default_exe = exe
			}
		}
		$if linux {
			if cc == '' {
				file_permission_probes.check(root, [exe, '--file-permissions'], 'freestanding')!
			} else {
				assert_freestanding_runtime(os.exec([exe, '--runtime', 'first', 'second']), name)
			}
		}
	}
}

// test_freestanding_program_runs_without_libc covers the default build of the
// core runtime without importing os.
fn test_freestanding_program_runs_without_libc() {
	$if !linux || (!amd64 && !arm64) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'freestanding_runtime_linux_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, freestanding_runtime_probe + '\nfn main() { probe_runtime(arguments()[1..]) }\n')!
	exe := build_freestanding(root, source, 'default', '').checked_exe()!
	assert_freestanding_runtime(os.exec([exe, 'first', 'second']), 'default')
}

struct FreestandingBuild {
	name   string
	exe    string
	result os.Result
}

fn build_freestanding(root string, source string, name string, cc string, flags ...string) FreestandingBuild {
	// A bare -o name gains the platform executable suffix in the driver.
	suffix := $if windows { '.exe' } $else { '' }
	exe := os.join_path(root, 'main_${name}${suffix}')
	mut args := [vexe, '-nocache', '-freestanding', ...flags]
	$if linux {
		args << ['-ldflags', '-static']
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// Use the Ubuntu shard's host libc define for the compiler probes.
			args << '-glibc'
		}
	}
	if cc != '' {
		args << ['-cc', cc]
	}
	args << ['-o', exe, source]
	return FreestandingBuild{name, exe, os.exec(args)}
}

fn (b FreestandingBuild) checked_exe() !string {
	assert b.result.exit_code == 0, '${b.name}: ${b.result.output}'
	// A static Linux image has no ELF interpreter.
	assert !os.read_file(b.exe)!.contains('ld-linux'), b.name
	return b.exe
}

fn assert_freestanding_runtime(run os.Result, name string) {
	assert run.exit_code == 7, '${name}: ${run.output}'
	assert run.output == '50000 1249975000 190 -999 bare+metal+v 1 1\nfirst,second\n', '${name}: ${run.output}'
}
