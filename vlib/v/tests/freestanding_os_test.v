// A build with `-freestanding` links no libc: vlib/builtin/linux_bare supplies
// its `_start` and syscalls, and vlib/os supplies its own syscall wrappers
// (`$if freestanding && linux` in vlib/os/freestanding.c.v), so the os file,
// env and cwd paths here run without glibc.
import os
import v.tests.testdata.c_compiler_choices
import v.tests.testdata.file_permission_probes

const vexe = @VEXE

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
	root := '/tmp/freestanding_os_' + os.getpid().str()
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
	println('exe: ' + (os.executable().len > 0 && os.executable()[0..1] == '/').str())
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
	// `-freestanding` has no Windows runtime yet (see vlib/builtin/README.vlibc.md).
	$if windows {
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
	mut default_cc := ''
	mut default_exe := ''
	for cc in compilers {
		name := if cc == '' { 'default' } else { cc }
		reused := c_compiler_choices.matches_default(default_cc, cc)
			|| (inherited_clang && default_cc == 'clang' && cc == 'clang')
		exe := if reused {
			default_exe
		} else {
			build_freestanding(root, source, name, cc, ...asan_flags)!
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
	exe := build_freestanding(root, source, 'default', '')!
	assert_freestanding_runtime(os.exec([exe, 'first', 'second']), 'default')
}

fn build_freestanding(root string, source string, name string, cc string, flags ...string) !string {
	exe := os.join_path(root, 'main_${name}')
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
	build := os.exec(args)
	assert build.exit_code == 0, '${name}: ${build.output}'
	// A static Linux image has no ELF interpreter.
	assert !os.read_file(exe)!.contains('ld-linux'), name
	return exe
}

fn assert_freestanding_runtime(run os.Result, name string) {
	assert run.exit_code == 7, '${name}: ${run.output}'
	assert run.output == '50000 1249975000 190 -999 bare+metal+v 1 1\nfirst,second\n', '${name}: ${run.output}'
}
