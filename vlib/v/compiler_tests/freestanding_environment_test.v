import os
import freestanding_environment_matrix as matrix

fn run_environment_matrix() ! {
	$if (!linux && !macos) || (!amd64 && !arm64) {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(@VMODROOT, 'vlib/os/testdata/freestanding_environment')
	work := os.join_path(os.vtmp_dir(), 'freestanding_environment_${os.getpid()}_false')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	launcher := os.join_path(work, 'launcher')
	compiled_launcher := os.exec([clang, '-Wall', '-Wextra', '-Werror', os.join_path(root, 'launch.c'),
		'-o', launcher])
	assert compiled_launcher.exit_code == 0, compiled_launcher.output
	target := $if amd64 { 'amd64' } $else { 'arm64' }
	for production in [false, true] {
		for bare in [false, true] {
			mut flags := [@VEXE, '-nocache', '-no-retry-compilation', '-arch', target, '-gc', 'none',
				'-cc', clang]
			if production { flags << '-prod' }
			if bare {
				flags << '-freestanding'
				$if linux {
					flags << ['-ldflags', '-static']
				}
			}
			binary := os.join_path(work, 'environment_${bare}_${production}')
			mut command := flags.clone()
			command << ['-o', binary, os.join_path(root, 'main.v')]
			built := os.exec(command)
			assert built.exit_code == 0, built.output
			if bare { matrix.assert_standalone_binary(binary)! }
			mut modes := ['startup', 'mutation', 'arena', 'clear']
			$if linux || amd64 {
				if bare { modes << 'threads' }
			}
			for mode in modes {
				ran := matrix.run_fixture([launcher, binary, mode])
				assert ran.exit_code == 0 && ran.output == 'environment ${mode} passed\n', ran.output
			}
			// Include the live V store when Process snapshots the child's environment.
			spawn_binary := os.join_path(work, 'spawn_${bare}_${production}')
			mut spawn_command := flags.clone()
			spawn_command << ['-o', spawn_binary, os.join_path(root, 'spawn/main.v')]
			spawn_built := os.exec(spawn_command)
			assert spawn_built.exit_code == 0, spawn_built.output
			if bare { matrix.assert_standalone_binary(spawn_binary)! }
			spawn_run := matrix.run_fixture([launcher, spawn_binary, 'check'])
			assert spawn_run.exit_code == 0 && spawn_run.output == 'environment spawn passed\n', spawn_run.output

			$if linux || amd64 {
				if bare {
					tracking := os.join_path(work, 'tracking_${production}')
					mut tracking_command := flags.clone()
					tracking_command << ['-d', 'track_heap', '-o', tracking,
						os.join_path(root, 'tracking/main.c.v')]
					tracking_built := os.exec(tracking_command)
					assert tracking_built.exit_code == 0, tracking_built.output
					matrix.assert_standalone_binary(tracking)!
					tracking_run := matrix.run_fixture([launcher, tracking, 'check'])
					assert tracking_run.exit_code == 0 && tracking_run.output == 'environment allocation checks passed\n', tracking_run.output
				}
			}
			$if linux {
				if bare {
					oom := os.join_path(work, 'oom_${production}')
					mut oom_command := flags.clone()
					oom_command << ['-o', oom, os.join_path(root, 'oom/main.c.v')]
					oom_built := os.exec(oom_command)
					assert oom_built.exit_code == 0, oom_built.output
					matrix.assert_standalone_binary(oom)!
					oom_run := matrix.run_fixture([launcher, oom, 'check'])
					assert oom_run.exit_code == 0 && oom_run.output == 'environment allocation failure passed\n', oom_run.output
				}
			}
		}
	}
}

fn test_freestanding_process_environment_ownership_and_mutation() ! {
	// The -autofree half of the matrix is freestanding_environment_autofree_test.v.
	run_environment_matrix()!
}

fn test_freestanding_embedded_environment_without_process_arguments() ! {
	$if !linux || (!amd64 && !arm64) {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(@VMODROOT, 'vlib/os/testdata/freestanding_environment')
	work := os.join_path(os.vtmp_dir(), 'embedded_environment_${os.getpid()}')
	os.mkdir_all(work)!
	defer { os.rmdir_all(work) or {} }
	launcher := os.join_path(work, 'launcher')
	compiled_launcher := os.exec([clang, '-Wall', '-Wextra', '-Werror', os.join_path(root, 'launch.c'),
		'-o', launcher])
	assert compiled_launcher.exit_code == 0, compiled_launcher.output
	for object in [false, true] {
		for autofree in [false, true] {
			library := os.join_path(work, if object { 'environment.o' } else { 'libenvironment.so' })
			mut command := [@VEXE, '-nocache', '-no-retry-compilation', '-freestanding', '-gc',
				'none', '-cc', clang, '-o', library]
			if autofree { command << '-autofree' }
			if object {
				command << ['-is_o', '-d', 'no_main']
			} else {
				command << '-shared'
			}
			command << os.join_path(root, 'embedded/library.v')
			built := os.exec(command)
			assert built.exit_code == 0, built.output
			host := os.join_path(work, 'host')
			mut host_command := [clang, '-Wall', '-Wextra', '-Werror',
				os.join_path(root, 'embedded/host.c'), '-o', host]
			if object {
				host_command << ['-DENV_OBJECT', library, '-lm', '-lpthread']
			} else {
				host_command << '-ldl'
			}
			linked := os.exec(host_command)
			assert linked.exit_code == 0, linked.output
			ran := matrix.run_fixture([launcher, host, library])
			assert ran.exit_code == 0 && ran.output == 'embedded environment passed\n', ran.output
		}
	}
}

fn test_freestanding_with_target_headers_builds_and_runs() {
	$if !linux {
		return
	}
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'freestanding_target_headers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	// The bare runtime exports qsort even when it is not called. Its callback type
	// must be declared alongside the target's libc headers, with the same C ABI.
	os.write_file(source, '#include <errno.h>
#include <stdlib.h>

fn main() {
	p := C.__errno_location()
	unsafe { *p = 22 }
	assert C.errno == 22
	C.errno = 2
	assert unsafe { *p } == 2
	println("freestanding target headers ok")
}
')!
	compiler := if @CCOMPILER in ['tinyc', 'tcc'] { 'cc' } else { @CCOMPILER }
	executable := os.join_path(root, 'main')
	build := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-freestanding',
		'-target-libc-headers', '-gc', 'none', '-cstrict', '-cc', compiler, '-o', executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output == 'freestanding target headers ok\n', run.output
}

const target_libc_errno_vexe = @VEXE

// With -target-libc-headers the target's <errno.h> owns bodyless errno bindings.
// Restating them as `&i32` conflicts where int32_t is `long`, as with newlib's
// `int *__errno(void)` on arm-none-eabi. The bare runtime's own export remains.
fn test_target_libc_headers_leave_the_errno_accessor_to_the_target() {
	root := os.join_path(os.temp_dir(), 'v3_target_libc_errno_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	input := os.join_path(root, 'main.c.v')
	os.write_file(input, 'module main

fn C.puts(s &char) int

@[export: "blob_entry"]
fn blob_entry() {
	C.puts(c"hi")
}

fn main() {}
') or {
		panic(err)
	}
	out := os.join_path(root, 'out.c')
	// -target-libc-headers refuses Windows targets, and the target OS defaults to the host's
	result := os.exec([target_libc_errno_vexe, '-no-retry-compilation', '-nocache', '-os', 'linux',
		'-freestanding', '-arch', 'arm32', '-target-libc-headers', '-gc', 'none', '-no-bounds-checking',
		'-enable-globals', '-o', out, input])
	assert result.exit_code == 0, result.output
	code := os.read_file(out) or { panic(err) }
	assert code.contains('#include <errno.h>'), code
	for name in ['__errno', '___errno', '__errno_location', '__error', '__get_errno_ptr', '_errno',
		'_errnop'] {
		// Linux's bare runtime supplies one accessor. Its declaration and body
		// must remain without a second declaration from the bodyless C binding.
		expected := if name == '__errno_location' { 1 } else { 0 }
		assert code.count(' ${name}(void);') + code.count(' (${name})(void);') == expected, name
		assert code.count(' ${name}(void) {') + code.count(' (${name})(void) {') == expected, name
	}
	gcc := os.find_abs_path_of_executable('arm-none-eabi-gcc') or { return }
	object := os.join_path(root, 'out.o')
	compiled := os.exec([gcc, '-c', '-mcpu=cortex-m7', '-mthumb', '-ffreestanding', '-o', object,
		out])
	assert compiled.exit_code == 0, compiled.output
}
