import arrays.parallel
import os

const vlibc_os_file_operations = $embed_file('testdata/vlibc_os_file_operations.vv')

const vlibc_os_program = 'import os

fn main() {
	\$if linux {
		if os.args[1] == "--stdin" {
			println(input_character())
			print(os.get_raw_line())
			print(os.get_raw_line())
			return
		}
	}
	original := os.getwd()
	work_dir := os.dir(os.args[1])
	os.chdir(work_dir)!
	assert os.getwd().ends_with(os.file_name(work_dir))
	os.chdir(original)!
	assert os.getwd() == original
	check_vlibc_os_files(os.args[1..])!
}
'

const vlibc_rm_program = "import os

fn main() {
	root := os.args[1]
	file_path := os.join_path(root, 'file.txt')
	os.write_file(file_path, 'x')!
	os.chmod(file_path, 0o600)!
	assert os.stat(file_path)!.mode & 0o777 == 0o600
	assert os.is_readable(file_path) && os.is_writable(file_path) && !os.is_executable(file_path)
	os.chmod(file_path, 0o500)!
	assert os.is_readable(file_path) && !os.is_writable(file_path) && os.is_executable(file_path)
	os.chmod(file_path, 0o600)!
	// chmod follows symlinks: the target changes, not the link.
	file_link := os.join_path(root, 'file_link')
	os.symlink(file_path, file_link)!
	os.chmod(file_link, 0o640)!
	assert os.stat(file_path)!.mode & 0o777 == 0o640
	os.rm(file_link)!
	renamed := os.join_path(root, 'renamed.txt')
	os.rename(file_path, renamed)!
	assert !os.exists(file_path)
	assert 'renamed.txt' in os.ls(root)!
	mut refused := false
	os.rename(renamed, root) or { refused = true }
	assert refused && os.exists(renamed)
	os.rm(renamed)!
	assert !os.exists(renamed), 'regular file was not removed'

	empty_dir := os.join_path(root, 'empty')
	os.mkdir(empty_dir)!
	os.rmdir(empty_dir)!
	os.mkdir(empty_dir)!
	dir_to_rename := os.join_path(root, 'dir_to_rename')
	os.mkdir(dir_to_rename)!
	renamed_dir := os.join_path(root, 'renamed_dir')
	os.rename_dir(dir_to_rename, renamed_dir)!
	assert os.is_dir(renamed_dir) && !os.exists(dir_to_rename)
	os.rm(empty_dir)!
	assert !os.exists(empty_dir), 'empty directory was not removed'

	// The link is created by the test host; rm must remove the link itself.
	link := os.args[2]
	os.rm(link)!
	assert !os.exists(link), 'directory symlink was not removed'
	println('rm ok')
}
"

const vlibc_process_program = "import os

#include <pthread.h>

fn C.pthread_atfork(prepare voidptr, parent voidptr, child voidptr) int

fn atfork_child() {
	os.setenv('VLIBC_ATFORK_CHILD', '1', true)
}

fn main() {
	assert os.getgid() == os.args[1].int()
	assert os.getegid() == os.args[2].int()
	assert C.pthread_atfork(unsafe { nil }, unsafe { nil }, voidptr(atfork_child)) == 0
	pid := os.fork()
	if pid == 0 {
		// Hosted vlibc keeps libc's pthreads, so fork must run the atfork handlers.
		if os.getenv('VLIBC_ATFORK_CHILD') != '1' {
			exit(92)
		}
		os.execve('/bin/sh', ['-c', 'exit 42'], ['PATH=/usr/bin:/bin']) or { exit(90) }
		exit(91)
	}
	assert pid > 0
	mut status := 0
	waited := os.wait4(pid, &status, 0, unsafe { nil })
	assert waited == pid
	assert (status >> 8) & 0xff == 42
	println('process ok')
}
"

const vlibc_os_errors_program = "import os

fn check_error(name string, path string, err IError) {
	msg := err.msg()
	assert msg.contains(path), '\${name}: \${msg}'
	assert err.code() != 0, '\${name}: \${msg}'
	assert msg.contains(os.posix_get_error_msg(err.code())), '\${name}: \${msg}'
}

fn main() {
	missing := os.join_path(os.args[1], 'missing')
	nested := os.join_path(missing, 'nested')
	os.rm(missing) or { check_error('rm', missing, err) }
	os.rmdir(missing) or { check_error('rmdir', missing, err) }
	os.ls(missing) or { check_error('ls', missing, err) }
	os.mkdir(nested) or { check_error('mkdir', nested, err) }
	os.chdir(missing) or { check_error('chdir', missing, err) }
	println('errors ok')
}
"

fn vlibc_os_compile_args(freestanding bool, optimized bool) []string {
	mut args := [@VEXE, '-nocache', '-d', 'vlibc']
	job := os.getenv('GITHUB_JOB')
	msan_job := $if linux { job == 'sanitize-memory-clang' } $else { false }
	asan_job := $if linux { job == 'sanitize-address-clang-without-gc' } $else { false }
	if msan_job || asan_job {
		args << ['-gc', 'none']
		asan_glibc := $if glibc ? { asan_job } $else { false }
		if msan_job || asan_glibc {
			args << '-glibc'
		}
	}
	if freestanding { args << '-freestanding' }
	if optimized {
		args << '-prod'
		if msan_job || asan_job {
			// The file checks only need ordinary C optimization.
			args << ['-no-prod-options', '-cflags', '-O1']
		}
	}
	$if linux && arm64 {
		if !optimized && msan_job && os.getenv('VFLAGS') == '' {
			// TinyCC cannot assemble Vlibc's ARM64 svc instructions.
			if cc := os.find_abs_path_of_executable('cc') {
				args << ['-cc', cc]
			}
		}
	}
	return args
}

struct VlibcOsBuild {
	exe       string
	optimized bool
	result    os.Result
}

fn build_vlibc_os_variant(source string, exe string, freestanding bool, optimized bool) VlibcOsBuild {
	mut args := vlibc_os_compile_args(freestanding, optimized)
	args << ['-o', exe, source]
	return VlibcOsBuild{exe, optimized, os.exec(args)}
}

// Only the builds are independent. The executables share files and symlinks.
fn build_vlibc_os_variants(source string, root string, freestanding bool) []VlibcOsBuild {
	mut jobs := []thread VlibcOsBuild{}
	for optimized in [false, true] {
		exe := os.join_path(root, 'program_${freestanding}_${optimized}')
		jobs << spawn build_vlibc_os_variant(source, exe, freestanding, optimized)
	}
	return jobs.wait()
}

fn test_vlibc_os_file_operations() {
	$if !(linux || macos || freebsd || openbsd || netbsd || dragonfly || solaris) {
		return
	}
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vlibc_os_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, vlibc_os_program + vlibc_os_file_operations.to_string())!
	path := os.join_path(root, 'data.bin')
	missing := os.join_path(root, 'missing')
	link := os.join_path(root, 'link')
	os.symlink(path, link)!
	// The Linux freestanding builds exercise this probe in vlibc_linux_test.v.
	modes := $if linux { [false] } $else { [false, true] }
	for freestanding in modes {
		for build in build_vlibc_os_variants(source, root, freestanding) {
			exe := build.exe
			optimized := build.optimized
			assert build.result.exit_code == 0, '${exe}: ${build.result.output}'

			run := os.exec(['/bin/sh', '-c', 'umask 0; exec "$@"', 'sh', exe, path, missing, link,
				os.getwd(), os.hostname()!])
			assert run.exit_code == 0, '${freestanding}/${optimized}: ${run.output}'
			assert run.output == 'file operations ok\n', run.output
			assert os.stat(path)!.mode & 0o777 == 0o666
			os.rm(path)!
			$if linux {
				if !optimized {
					// The hosted Vlibc readers must share the raw descriptor.
					stdin := os.exec(['sh', '-c', 'printf "abc\\nde\\nrest" | "$@"', 'sh', exe,
						'--stdin'])
					assert stdin.exit_code == 0, stdin.output
					assert stdin.output == '97\nbc\nde\n', stdin.output
				}
			}
		}
	}
}

fn test_vlibc_hosted_os_errors_name_the_path() {
	$if !(linux || macos || freebsd || openbsd || netbsd || dragonfly || solaris) {
		return
	}
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vlibc_os_errors_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, vlibc_os_errors_program)!
	exe := os.join_path(root, 'errors')
	mut args := vlibc_os_compile_args(false, false)
	args << ['-o', exe, source]
	build := os.exec(args)
	assert build.exit_code == 0, build.output
	run := os.exec([exe, root])
	assert run.exit_code == 0, run.output
	assert run.output == 'errors ok\n', run.output
}

struct VlibcRejectedTarget {
	flags       []string
	msan_define string
}

fn test_vlibc_os_rm_file_dir_and_symlink() {
	$if !(linux || macos || freebsd || openbsd || netbsd || dragonfly || solaris) {
		return
	}
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vlibc_os_rm_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, vlibc_rm_program)!
	target := os.join_path(root, 'target')
	os.mkdir(target)!
	keep := os.join_path(target, 'keep')
	os.write_file(keep, 'x')!
	link := os.join_path(root, 'dirlink')
	for freestanding in [false, true] {
		for build in build_vlibc_os_variants(source, root, freestanding) {
			exe := build.exe
			optimized := build.optimized
			assert build.result.exit_code == 0, '${exe}: ${build.result.output}'
			os.symlink(target, link)!
			run := os.exec([exe, root, link])
			assert run.exit_code == 0, '${freestanding}/${optimized}: ${run.output}'
			assert run.output == 'rm ok\n', run.output
			assert !os.exists(link), '${freestanding}/${optimized}: symlink still exists'
			assert os.exists(keep), '${freestanding}/${optimized}: symlink target was removed'
		}
	}
}

fn test_vlibc_os_fork_execve() {
	$if !(linux || macos || freebsd || openbsd || netbsd || dragonfly || solaris) {
		return
	}
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vlibc_os_process_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, vlibc_process_program)!
	for build in build_vlibc_os_variants(source, root, false) {
		exe := build.exe
		optimized := build.optimized
		assert build.result.exit_code == 0, '${exe}: ${build.result.output}'

		run := os.exec([exe, os.getgid().str(), os.getegid().str()])
		assert run.exit_code == 0, '${optimized}: ${run.output}'
		assert run.output == 'process ok\n', run.output
	}
}

fn test_uname_keeps_its_doc_comment() {
	// A declaration between the doc comment and `pub fn uname` hides it from vdoc.
	source := os.read_file(os.join_path(@VEXEROOT, 'vlib', 'os', 'os_nix.c.v'))!
	lines := source.split_into_lines()
	idx := lines.index('pub fn uname() Uname {')
	assert idx > 0
	assert lines[idx - 1].starts_with('//'), lines[idx - 1]
}

fn test_vlibc_rejects_unsupported_backend_and_target() {
	root := os.join_path(os.vtmp_dir(), 'vlibc_target_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os\nfn main() { println(os.args.len) }')!
	msan := os.getenv('GITHUB_JOB') == 'sanitize-memory-clang'
	// Each rejection path sees both spellings in MemorySanitizer.
	targets := [
		VlibcRejectedTarget{['-os', 'windows'], 'vlibc'},
		VlibcRejectedTarget{['-b', 'js'], 'vlibc=1'},
		VlibcRejectedTarget{['-b', 'fastc'], 'vlibc'},
		VlibcRejectedTarget{['-os', 'solaris', '-arch', 'arm64'], 'vlibc=1'},
	]
	for target in targets {
		defines := if msan { [target.msan_define] } else { ['vlibc', 'vlibc=1'] }
		for define in defines {
			mut args := [@VEXE, '-nocache', '-d', define]
			args << target.flags
			args << ['-o', os.join_path(root, 'out.c'), source]
			result := os.exec(args)
			assert result.exit_code != 0
			assert result.output.contains('`-d vlibc` requires the C backend and a supported Unix amd64/arm64 target'), result.output
		}
	}
}

fn test_os_portable_c_drops_inactive_vlibc_branches() ! {
	root := os.join_path(os.vtmp_dir(), 'vlibc_portable_os_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os\nfn main() { println(os.getwd()) }')!
	targets := ['linux', 'macos']
	results := parallel.amap(targets, fn [root, source] (target string) os.Result {
		output := os.join_path(root, '${target}.c')
		return os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-cross', '-os', target, '-o',
			output, source])
	}, workers: 2)
	for i, result in results {
		target := targets[i]
		assert result.exit_code == 0, '${target}: ${result.output}'
		code := os.read_file(os.join_path(root, '${target}.c'))!
		assert code.contains('os__getwd(')
		assert !code.contains('vlibc_getcwd(')
		assert !code.contains('vlibc_sys_gettid(')
	}
}

fn test_vlibc_bsd_chmod_passes_fchmodat_flag() ! {
	root := os.join_path(os.vtmp_dir(), 'vlibc_bsd_chmod_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os\nfn main() { os.chmod(os.args[1], 0o600) or { panic(err) } }')!
	// fchmodat takes a 4th flag argument on these kernels; sys_call3 would leave
	// it uninitialised, so chmod could fail or act on the symlink itself.
	targets := ['freebsd', 'openbsd', 'netbsd', 'dragonfly', 'solaris']
	results := parallel.amap(targets, fn [root, source] (target string) os.Result {
		output := os.join_path(root, '${target}.c')
		return os.exec([@VEXE, '-nocache', '-d', 'vlibc', '-os', target, '-arch', 'amd64', '-o',
			output, source])
	}, workers: 3)
	for i, result in results {
		target := targets[i]
		assert result.exit_code == 0, '${target}: ${result.output}'
		code := os.read_file(os.join_path(root, '${target}.c'))!
		start := code.index('vlibc_chmod(string path, u64 mode) {') or {
			assert false, '${target}: vlibc_chmod was not generated'
			return
		}
		body := code[start..code.index_after('\n}', start) or { code.len }]
		assert body.contains('sys_call4(builtin__vlibc_nr_fchmodat,'), '${target}: ${body}'
		assert body.contains('mode, 0);'), '${target}: ${body}'
	}
}
