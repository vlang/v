module c

import os
import v.cmdexec
import v.flat
import v.pref
import v.types

fn test_mmap_header_ownership_is_limited_to_supported_shipped_bindings() {
	mut g := FlatGen.new()
	g.compiler_vroot = '/vroot'
	source := '/vroot/vlib/os/mmap_nix.c.v'
	for target in ['macos', 'linux', 'freebsd', 'openbsd', 'dragonfly'] {
		g.set_target(pref.target_from(target, 'amd64')!)
		assert g.core_native_header_is_redeclared(source, '<sys/mman.h>'), target
		assert !g.core_native_header_is_redeclared(source, '<custom.h>'), target
		assert !g.core_native_header_is_redeclared('/project/os/mmap_nix.c.v', '<sys/mman.h>'), target
	}
	for target in ['macos', 'linux', 'freebsd', 'openbsd', 'dragonfly'] {
		for arch in ['x86', 'arm32'] {
			g.set_target(pref.target_from(target, arch)!)
			assert !g.core_native_header_is_redeclared(source, '<sys/mman.h>'), '${target}/${arch}'
		}
	}
	for target in ['qnx', 'netbsd', 'solaris', 'haiku', 'windows'] {
		g.set_target(pref.target_from(target, 'amd64')!)
		assert !g.core_native_header_is_redeclared(source, '<sys/mman.h>'), target
	}
	g.set_target(pref.target_from('macos', 'arm64')!)
	mut a := flat.FlatAst{}
	a.cached_header_sources['/cache/os.vh'] = source
	g.a = &a
	assert g.core_native_header_is_redeclared('/cache/os.vh', '<sys/mman.h>')
	a.cached_header_sources['/cache/os.vh'] = '/vroot/vlib/os/args.v'
	a.cached_header_module_sources['/cache/os.vh'] = ['/vroot/vlib/os/args.v', source]
	assert g.core_native_header_is_redeclared('/cache/os.vh', '<sys/mman.h>')
	a.cached_header_sources['/cache/user.vh'] = '/project/os/args.v'
	a.cached_header_module_sources['/cache/user.vh'] = ['/project/os/args.v', '/project/os/mmap_nix.c.v']
	assert !g.core_native_header_is_redeclared('/cache/user.vh', '<sys/mman.h>')
	g.set_target(pref.target_from('linux', 'arm32')!)
	assert !g.core_native_header_is_redeclared('/cache/os.vh', '<sys/mman.h>')
	g.set_target(pref.target_from('macos', 'arm64')!)
	g.no_builtin = true
	assert !g.core_native_header_is_redeclared(source, '<sys/mman.h>')
	g.no_builtin = false
	g.output_cross_c = true
	assert !g.core_native_header_is_redeclared(source, '<sys/mman.h>')
	g.output_cross_c = false
	g.object_file_mode = true
	assert !g.core_native_header_is_redeclared(source, '<sys/mman.h>')
	g.object_file_mode = false
	g.target_libc_headers = true
	assert !g.core_native_header_is_redeclared(source, '<sys/mman.h>')
}

// The arm64 backend maps its tables with the declarations `os` uses. As an SDK header,
// its <sys/mman.h> made a compiler with that backend use the system libc headers, which
// the parallel C build cannot split into units: building the compiler that `-b eval`
// and the other optional backends delegate to took minutes in one unit.
fn test_arm64_backend_mmap_header_is_redeclared_like_the_os_one() {
	mut g := FlatGen.new()
	g.compiler_vroot = '/vroot'
	source := '/vroot/vlib/v/gen/arm64/gen_tables_nix.c.v'
	for target in ['macos', 'linux', 'freebsd'] {
		g.set_target(pref.target_from(target, 'amd64')!)
		assert g.core_native_header_is_redeclared(source, '<sys/mman.h>'), target
		assert !g.core_native_header_is_redeclared(source, '<custom.h>'), target
		assert !g.core_native_header_is_redeclared('/project/v/gen/arm64/gen_tables_nix.c.v',
			'<sys/mman.h>'), target
	}
	g.set_target(pref.target_from('linux', 'arm32')!)
	assert !g.core_native_header_is_redeclared(source, '<sys/mman.h>')
}

// The header of a cached module stands for all of the module's sources. A build
// that reads `os` from it has to keep <sys/mman.h> out of its C as the build that
// parsed mmap_nix.c.v did, though the header is mapped to another source of `os`:
// otherwise the two generate different C, and never find each other's objects.
fn test_mmap_header_ownership_holds_for_a_cached_header_of_the_whole_module() {
	mut g := FlatGen.new()
	g.compiler_vroot = '/vroot'
	g.set_target(pref.target_from('macos', 'arm64')!)
	mut a := flat.FlatAst{}
	a.cached_header_sources['/cache/os.vh'] = '/vroot/vlib/os/args.v'
	a.cached_header_module_sources['/cache/os.vh'] = ['/vroot/vlib/os/args.v',
		'/vroot/vlib/os/mmap_nix.c.v', '/vroot/vlib/os/os.v']
	a.cached_header_sources['/cache/other.vh'] = '/vroot/vlib/os/args.v'
	a.cached_header_module_sources['/cache/other.vh'] = ['/vroot/vlib/os/args.v', '/vroot/vlib/os/os.v']
	a.cached_header_sources['/cache/project.vh'] = '/project/os/args.v'
	a.cached_header_module_sources['/cache/project.vh'] = ['/project/os/args.v',
		'/project/os/mmap_nix.c.v']
	g.a = &a
	assert g.core_native_header_is_redeclared('/cache/os.vh', '<sys/mman.h>')
	assert !g.core_native_header_is_redeclared('/cache/os.vh', '<custom.h>')
	assert !g.core_native_header_is_redeclared('/cache/other.vh', '<sys/mman.h>')
	assert !g.core_native_header_is_redeclared('/cache/project.vh', '<sys/mman.h>')
	// v.cmdexec's header is mapped to cmdexec.v, but its cmdexec_poll.h comes from
	// cmdexec_pipe.c.v.
	poll_h := '"/vroot/vlib/v/cmdexec/cmdexec_poll.h"'
	a.cached_header_sources['/cache/cmdexec.vh'] = '/vroot/vlib/v/cmdexec/cmdexec.v'
	a.cached_header_module_sources['/cache/cmdexec.vh'] = [
		'/vroot/vlib/v/cmdexec/cmdexec.v',
		'/vroot/vlib/v/cmdexec/cmdexec_pipe.c.v',
	]
	assert g.core_native_header_is_redeclared('/cache/cmdexec.vh', poll_h)
	assert !g.core_native_header_is_redeclared('/cache/cmdexec.vh', '<poll.h>')
	os_poll_h := '"/vroot/vlib/os/fd_poll.h"'
	a.cached_header_module_sources['/cache/os.vh'] << '/vroot/vlib/os/fd.c.v'
	assert g.core_native_header_is_redeclared('/cache/os.vh', os_poll_h)
	assert !g.core_native_header_is_redeclared('/cache/other.vh', os_poll_h)
	assert !g.core_native_header_is_redeclared('/project/os/fd.c.v', os_poll_h)
	// The SDK modes keep every include of a cached header too.
	g.no_builtin = true
	assert !g.core_native_header_is_redeclared('/cache/os.vh', '<sys/mman.h>')
	assert !g.core_native_header_is_redeclared('/cache/cmdexec.vh', poll_h)
	assert !g.core_native_header_is_redeclared('/cache/os.vh', os_poll_h)
	g.no_builtin = false
	g.output_cross_c = true
	assert !g.core_native_header_is_redeclared('/cache/os.vh', '<sys/mman.h>')
	assert !g.core_native_header_is_redeclared('/cache/cmdexec.vh', poll_h)
	g.output_cross_c = false
	g.object_file_mode = true
	assert !g.core_native_header_is_redeclared('/cache/os.vh', '<sys/mman.h>')
	assert !g.core_native_header_is_redeclared('/cache/cmdexec.vh', poll_h)
	g.object_file_mode = false
	g.target_libc_headers = true
	assert !g.core_native_header_is_redeclared('/cache/os.vh', '<sys/mman.h>')
	assert !g.core_native_header_is_redeclared('/cache/cmdexec.vh', poll_h)
	g.target_libc_headers = false
	g.set_target(pref.target_from('macos', 'arm32')!)
	assert !g.core_native_header_is_redeclared('/cache/os.vh', '<sys/mman.h>')
}

fn test_mmap_sync_constants_follow_each_platform_abi() {
	$if !macos && !linux {
		return
	}
	mut g := FlatGen.new()
	g.headerless_platform_constants()
	root := os.join_path(os.vtmp_dir(), 'mmap_constants_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := {
		'__APPLE__':     '0x0010'
		'__FreeBSD__':   '0x0'
		'__OpenBSD__':   '0x2'
		'__NetBSD__':    '0x4'
		'__DragonFly__': '0x0'
		'__sun':         '0x4'
		'__linux__':     '0x4'
	}
	constants := g.sb.str()
	mut files := []string{cap: cases.len}
	for macro, _ in cases {
		source := os.join_path(root, '${macro}.c')
		// Each input has its own preprocessor state.
		os.write_file(source, '#define ${macro} 1\n' + constants +
			'\nint mmap_flags_${macro}[] = {MAP_SHARED, MS_SYNC};\n')!
		files << source
	}
	preprocessed := cmdexec.run('cc', ['-E', '-P', '-undef', ...files])
	assert preprocessed.exit_code == 0, preprocessed.output
	for macro, value in cases {
		assert preprocessed.output.contains('int mmap_flags_${macro}[] = {0x0001, ${value}};'), '${macro}: ${preprocessed.output}'
	}
}

fn test_os_mmap_runs_headerless_and_preserves_explicit_sdk_ownership() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'mmap_headerless_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	c_file := os.join_path(root, 'main.c')
	executable := os.join_path(root, 'main')
	data_file := os.join_path(root, 'mapped')
	program := 'import os
fn main() {
	mut mapping := os.mmap_create(os.args[1], 4096) or { panic(err) }
	mut view := unsafe { mapping.bytes() }
	view[0] = 77
	view[4095] = 91
	mapping.sync() or { panic(err) }
	mapping.close()
	data := os.read_bytes(os.args[1]) or { panic(err) }
	assert data.len == 4096
	assert data[0] == 77 && data[4095] == 91
	mut reopened := os.mmap_open(os.args[1], .read_only) or { panic(err) }
	read_view := unsafe { reopened.bytes() }
	assert read_view[0] == 77 && read_view[4095] == 91
	reopened.close()
	println("mapped and synced")
}
'
	for with_header in [false, true] {
		os.write_file(source, if with_header {
			'#include <sys/mman.h>\n' + program
		} else {
			program
		})!
		// Inspect the same C translation used to build each executable.
		compiled := cmdexec.run(@VEXE, ['-b', 'c', '-nocache', '-gc', 'none', '-cc', 'clang', '-cflags',
			'-Werror=implicit-function-declaration', '-o', executable, source])
		assert compiled.exit_code == 0, compiled.output
		code := os.read_file('${executable}.c')!
		if with_header {
			assert code.contains('#include <sys/mman.h>')
			assert !code.contains('i32 msync('), 'SDK owns the msync prototype'
		} else {
			assert code.split_into_lines().all(!it.starts_with('#include') || it == '#include "${os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h').replace('\\', '/')}"'), 'native mmap must preserve the standalone preamble'
			os.write_file(c_file, code + '\n_Static_assert(__builtin_types_compatible_p(__typeof__(&msync), int (*)(void*, size_t, int)), "native msync ABI");\n')!
			abi := cmdexec.run('clang', ['-fsyntax-only', '-Werror=implicit-function-declaration',
				c_file])
			assert abi.exit_code == 0, abi.output
		}
		run := cmdexec.run(executable, [data_file])
		assert run.exit_code == 0, run.output
		assert run.output == 'mapped and synced\n', run.output
	}
}

fn test_32_bit_bsd_mmap_uses_the_native_sdk_offset_type() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'mmap_bsd32_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	os.write_file(source, 'import os\nfn main() {\n mut mapping := os.mmap_create("mapped", 4096) or { panic(err) }\n mapping.sync() or { panic(err) }\n mapping.close()\n}\n')!
	for target in ['freebsd', 'openbsd', 'dragonfly'] {
		generated := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-os', target, '-arch', 'x86',
			'-o', c_file, source])
		assert generated.exit_code == 0, generated.output
		code := os.read_file(c_file)!
		assert code.contains('#include <sys/mman.h>'), '${target}: the SDK must own the 64-bit off_t argument'
		assert !code.contains('void* mmap('), '${target}: do not emit the pointer-width V fallback beside the SDK'
	}
}

fn test_headerless_32_bit_bootstrap_takes_mmap_from_the_sdk() {
	$if !macos && !linux {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'mmap_headerless32_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'sdk', 'sys'))!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	os.write_file(source, 'import os\nfn main() {\n mut mapping := os.mmap_create(os.args[1], 4096) or { panic(err) }\n mapping.close()\n}\n')!
	for arch in ['amd64', 'arm32'] {
		generated := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-os', 'linux', '-arch', arch,
			'-cross', '-d', 'v3_headerless_bootstrap', '-o', c_file, source])
		assert generated.exit_code == 0, generated.output
		code := os.read_file(c_file)!
		if arch == 'amd64' {
			assert !code.contains('#include <sys/mman.h>'), 'a 64-bit snapshot keeps its own mmap ABI'
			assert code.contains('void* mmap(')
		} else {
			assert code.contains('#include <sys/mman.h>')
			assert !code.contains('void* mmap('), 'the SDK owns the 32-bit off_t argument'
		}
	}
	// glibc spells the 32-bit offset `long`, musl always uses 64 bits. Compile each
	// variant as a separate translation unit of the same target syntax check.
	mut declarations := []string{}
	mut probes := []string{}
	for libc, off_t in {
		'glibc': 'long'
		'musl':  'long long'
	} {
		guard := if libc == 'glibc' { '__off_t_defined' } else { '__DEFINED_off_t' }
		define := 'V_TEST_MMAP_${libc.to_upper()}'
		declarations << '#ifdef ${define}
#define ${guard}
typedef ${off_t} off_t;
#endif
'
		probe := os.join_path(root, '${libc}.c')
		os.write_file(probe, '#define ${define} 1\n#include "main.c"\n')!
		probes << probe
	}
	os.write_file(os.join_path(root, 'sdk', 'sys', 'mman.h'), declarations.join('') + 'void *mmap(void *addr, __SIZE_TYPE__ len, int prot, int flags, int fd, off_t offset);
int munmap(void *addr, __SIZE_TYPE__ len);
int msync(void *addr, __SIZE_TYPE__ len, int flags);
')!
	for target in ['armv7-unknown-linux-gnueabihf', 'i686-unknown-linux-gnu'] {
		checked := cmdexec.run(clang, ['-target', target, '-std=c99', '-fsyntax-only', '-Wno-everything',
			'-Werror=implicit-function-declaration', '-I${os.join_path(root, 'sdk')}', ...probes])
		assert checked.exit_code == 0, '${target}: ${checked.output}'
	}
}

const portable_int_program = 'fn add(a int, b int) int {
	return a + b
}

fn pair(n int) (int, i64) {
	return n * 2, i64(n) * 3
}

fn maybe(n int) ?int {
	if n < 0 {
		return none
	}
	return n
}

fn main() {
	assert sizeof(uint) == sizeof(int)
	assert sizeof(uint) == sizeof(voidptr)
	maximum := ~uint(0)
	assert maximum >> (sizeof(uint) * 8 - 1) == 1
	assert maximum + uint(1) == 0
	mut unsigned_keys := map[uint]int{}
	unsigned_keys[maximum] = 17
	assert unsigned_keys[maximum] == 17
	mut m := map[int]string{}
	for i in 0 .. 100 {
		m[i * 7] = i.str()
	}
	println(m[49])
	println(m.len)
	shift := 3
	println(1 << shift)
	println(-64 >> shift)
	fixed := [3]int{init: index * 5}
	println(fixed[2])
	a, b := pair(21)
	println(a)
	println(b)
	println(maybe(9) or { -1 })
	println(min_int < 0 && max_int > 0)
	println(int(max_i32) <= max_int)
	k := 40
	f := fn [k] (x int) int {
		return add(x, k)
	}
	println(f(2))
}
'

const portable_int_program_output = '7\n100\n8\n-8\n10\n42\n63\n9\ntrue\ntrue\n42\n'

fn test_portable_int_helpers_follow_the_c_target() {
	unsigned_type, bits := unsigned_shift_parts(types.portable_int_c_type)
	assert unsigned_type == portable_uint_c_type
	assert bits == '__V_INT_BITS'
	// A constant shift below 32 is valid at either width.
	assert fixed_integer_c_type_width(types.portable_int_c_type) or { 0 } == 32
	assert map_key_has_pointer_width(types.Type(types.int_), types.portable_int_c_type)
	assert !map_key_has_pointer_width(types.Type(types.i64_), 'i64')
	mut g := FlatGen.new()
	g.set_target(pref.target_from('linux', 'amd64')!)
	g.set_output_cross_c(true)
	g.undef_target_identifier_macros()
	// TinyCC predefines `arm` and `arm_elf` only on 32-bit ARM.
	assert g.sb.str() == '#if defined(__arm__)\n#undef arm\n#undef arm_elf\n#endif\n'
}

// Portable C (`-os cross`) spells `int` as `__v_int`, which it defines from the width
// of the C compiler's target, so the same file has to be valid for 64-bit and
// 32-bit targets and agree on `int` everywhere. With V's own libc declarations it
// needs no sysroot to check.
fn test_cross_output_defines_int_from_the_c_target() {
	$if !(macos || linux) || freestanding {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'portable_int_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	os.write_file(source, portable_int_program)!
	generated := cmdexec.run(@VEXE, ['-nocache', '-os', 'linux', '-cross', '-d',
		'v3_headerless_bootstrap', '-o', c_file, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(c_file)!
	assert code.contains('#if __V_INT_BITS == 64\ntypedef i64 __v_int;\n'), code[..2000]
	assert code.contains('#else\ntypedef i32 __v_int;\n'), code[..2000]
	// `__v_uint` is V's `uint` in every mode, so it is `size_t`, not the width
	// alias the portable `int` uses.
	assert code.contains('typedef size_t __v_uint;\n')
	assert !code.contains('#error "this C was generated by')
	// The callbacks of maps with `int` keys, the limits of `int` and the closure
	// thunk are selected for the C compiler's target too.
	assert code.contains('map_hash_int_w'), 'int-keyed maps use the pointer-width callbacks'
	assert code.contains('#define map_hash_int_w map_hash_int_4')
	assert code.contains('portable_max_int()'), 'max_int follows the C target'
	assert code.contains('closure__portable_closure_thunk()'), 'the closure thunk follows the C target'
	assert code.contains('Array_fixed___v_int_3'), 'derived names spell int the same for every width'
	if clang := os.find_abs_path_of_executable('clang') {
		for target in ['x86_64-unknown-linux-gnu', 'aarch64-unknown-linux-gnu',
			'armv7-unknown-linux-gnueabihf', 'i686-unknown-linux-gnu'] {
			checked := os.exec([clang, '-target', target, '-std=c99', '-fsyntax-only', '-Wno-everything',
				'-Werror=implicit-function-declaration', '-Werror=incompatible-pointer-types',
				'-Wno-error=incompatible-pointer-types-discards-qualifiers', '-Werror=int-conversion',
				c_file])
			assert checked.exit_code == 0, '${target}: ${checked.output}'
		}
	}
	// The ordinary output keeps the native spelling of `int`, and defines the
	// target-independent names C code uses for V's platform types.
	native := cmdexec.run(@VEXE, ['-nocache', '-o', c_file, source])
	assert native.exit_code == 0, native.output
	native_code := os.read_file(c_file)!
	int_ct := if sizeof(voidptr) == 8 { 'i64' } else { 'i32' }
	assert native_code.contains('typedef ${int_ct} __v_int;\n')
	assert native_code.contains('typedef size_t __v_uint;\n')
	assert native_code.contains('${int_ct} add(${int_ct} a, ${int_ct} b)')
}

fn test_cross_output_runs_on_the_host() {
	$if !(macos || linux) || freestanding {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'portable_int_run_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	exe := os.join_path(root, 'main')
	os.write_file(source, portable_int_program)!
	generated := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cross', '-o', c_file, source])
	assert generated.exit_code == 0, generated.output
	compiled := os.exec([cc, '-std=gnu11', '-w', '-o', exe, c_file, '-lm', '-lpthread'])
	assert compiled.exit_code == 0, compiled.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output == portable_int_program_output
}

fn test_headerless_signal_runtime_does_not_require_libc_signal_set_typedef() ! {
	$if windows {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	g.portable_run_signal_helpers(true)
	root := os.join_path(os.vtmp_dir(), 'headerless_signal_set_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'signals.c')
	binary := os.join_path(root, 'signals')
	// Supply the other native declarations, but make sigset_t unavailable as in
	// the OpenBSD bootstrap. The generated runtime must own its opaque storage.
	prefix := '#include <errno.h>\n#include <fcntl.h>\n#include <signal.h>\n#include <sys/types.h>\n#include <sys/wait.h>\n#include <unistd.h>\ntypedef int i32;\ntypedef sigset_t native_signal_set;\n#define sigset_t unavailable_signal_set_typedef\n'
	body := '\n_Static_assert(sizeof(v3_run_signal_set) >= sizeof(native_signal_set), "signal set storage");\n_Static_assert(_Alignof(v3_run_signal_set) >= _Alignof(native_signal_set), "signal set alignment");\nint main(void) { return v3_run_signals_begin() || v3_run_signals_finish(); }\n'
	os.write_file(source, prefix + g.sb.str() + body)!
	compiled := cmdexec.run(cc, ['-std=gnu11', '-Werror=implicit-function-declaration', '-o', binary,
		source])
	assert compiled.exit_code == 0, compiled.output
	ran := cmdexec.run_with_timeout(binary, []string{}, 5000)
	assert ran.exit_code == 0, ran.output
}

fn test_allocation_runtime_prototypes_match_legacy_and_modern_sizes() {
	for size in [types.Type(types.int_), types.Type(types.isize_)] {
		mut ast := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&ast)
		tc.fn_param_types['malloc_noscan'] = [size]
		tc.fn_param_types['memdup'] = [types.Type(types.voidptr_), size]
		tc.fn_param_types['memdup_align'] = [types.Type(types.voidptr_), size, size]
		mut g := FlatGen.new()
		g.a = &ast
		g.tc = &tc
		g.has_builtins = true
		g.builtin_abi_decls()
		code := g.sb.str()
		ct := tc.c_type(size)
		assert code.contains('u8* malloc_noscan(${ct} n);'), code
		assert code.contains('void* memdup(void* src, ${ct} sz);'), code
		assert code.contains('void* memdup_align(void* src, ${ct} sz, ${ct} alignment);'), code
	}
}

fn test_partial_c_closure_view_keeps_the_v_runtime_layout() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	tc.structs[flat.source_type_id('closure.Closure')] = [types.StructField{
		name: 'closure_ptr'
		typ:  types.Pointer{ base_type: types.Type(types.void_) }
	}, types.StructField{
		name: 'closure_cap'
		typ:  types.Type(types.int_)
	}]
	tc.structs[flat.source_type_id('C.builtin__closure__Closure')] = [types.StructField{
		name: 'closure_cap'
		typ:  types.Type(types.int_)
	}]
	mut g := FlatGen.new()
	g.a = &ast
	g.tc = &tc
	g.struct_decls()
	code := g.sb.str()
	assert code.count('struct closure__Closure {') == 1
	assert code.contains('void* closure_ptr;'), code
	assert code.contains('closure_cap;'), code
}

fn test_cross_snapshot_runs_after_relocation_without_native_helper_objects() ! {
	$if windows || freestanding || vinix {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'portable_cross_runtime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	payload := os.join_path(root, 'payload.txt')
	c_source := os.join_path(root, 'snapshot.c')
	os.write_file(payload, 'portable payload')!
	os.write_file(source, r'import runtime
import sync
const payload = $embed_file("payload.txt")
fn read_payload() string { return payload.to_string() }
fn main() {
 $if macos { assert runtime.free_memory() or { panic(err) } > 0 }
 mut wg := sync.new_waitgroup()
 wg.go(fn () { assert read_payload() == "portable payload" })
 wg.wait()
 mut workers := []thread string{}
 for _ in 0 .. 4 { workers << spawn read_payload() }
 for value in workers.wait() { assert value == "portable payload" }
 println("portable")
}

')!
	// Cached cross builds also link native helper objects; the embedded installer
	// must not export a second copy of the native signal-handler symbol.
	cache := os.join_path(root, 'cache')
	for _ in 0 .. 2 {
		cached := cmdexec.run_in_merged_with_env(@VEXE, ['-cc', cc, '-gc', 'none', '-prealloc',
			'-os', 'cross', 'run', source], '', {
			'V3CACHE': cache
		})
		assert cached.exit_code == 0, cached.output
		assert cached.output.trim_space() == 'portable', cached.output
	}
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-prealloc', '-nocache', '-os', 'cross', '-o',
		c_source, source])
	assert generated.exit_code == 0, generated.output
	moved := os.join_path(root, 'relocated')
	os.mkdir_all(moved)!
	relocated := os.join_path(moved, 'snapshot.c')
	os.mv(c_source, relocated)!
	os.rm(source)!
	os.rm(payload)!
	executable := os.join_path(moved, 'program')
	built := cmdexec.run(cc, ['-std=gnu11', '-w', '-o', executable, relocated, '-lm', '-lpthread'])
	assert built.exit_code == 0, built.output
	ran := cmdexec.run(executable, [])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'portable', ran.output
}

fn test_portable_native_helpers_precede_gc_runtime_redirects() {
	mut g := FlatGen.new()
	// The gc pthread redirects are emitted only for non-Windows targets, so pin one
	// rather than inheriting the host's target.
	g.set_target(pref.target_from('linux', 'amd64') or { panic(err) })
	g.set_output_cross_c(true)
	g.compile_defines << 'gcboehm'
	g.portable_native_runtime_helpers()
	g.thread_allocation_helpers()
	code := g.sb.str()
	definition := code.index('static int v_gc_pthread_create(') or { -1 }
	redirect := code.index('#define pthread_create v_gc_pthread_create') or { -1 }
	assert definition >= 0 && redirect > definition
	assert code.count('#include <gc.h>') == 1
	assert code.contains('static int v_runtime_free_memory_darwin(')
	assert code.contains('V_SYNC_THREAD_SCOPE int v_sync_thread_create_detached_with_stack(')
	assert g.inlined_c_declared_fns['v3_modulecache_file_metadata']
	assert g.inlined_c_declared_fns['v_os_exec_capture_start']
}

fn test_portable_peak_rss_helper_returns_the_type_of_its_generated_prototype() ! {
	$if windows || freestanding || vinix {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or {
		os.find_abs_path_of_executable('cc') or { return }
	}
	mut g := FlatGen.new()
	g.set_output_cross_c(true)
	g.portable_native_runtime_helpers()
	code := g.sb.str()
	result_type := code.index('#define V_PEAK_RSS_INT i64') or { -1 }
	definition := code.index('V_PEAK_RSS_SCOPE V_PEAK_RSS_INT v3_bench_peak_rss_kb(void)') or { -1 }
	assert result_type >= 0 && definition > result_type
	// `i64` is `int64_t` in portable C: `long` on Linux and Android, `long long` on
	// macOS. A C compiler takes the two for different types whatever their sizes, so
	// the helper is checked against a prototype with each spelling.
	header := $embed_file('@VEXEROOT/vlib/v/bench/peak_rss.h').to_string()
	root := os.join_path(os.vtmp_dir(), 'portable_peak_rss_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut sources := []string{cap: 2}
	for index, spelling in ['long', 'long long'] {
		source := os.join_path(root, 'peak_rss_${index}.c')
		os.write_file(source, 'typedef ${spelling} i64;\n#define V_PEAK_RSS_INT i64\n${header}i64 v3_bench_peak_rss_kb(void);\nint main(void) { return v3_bench_peak_rss_kb() < 0; }\n')!
		sources << source
	}
	checked := cmdexec.run(cc, ['-std=gnu11', '-fsyntax-only', ...sources])
	assert checked.exit_code == 0, checked.output
}

fn test_boehm_object_runs_spawn_and_join_after_relocation() ! {
	$if !macos && !linux {
		return
	}
	collector := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'lib', 'libgc.a')
	if !os.exists(collector) {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'portable_boehm_object_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'library.v')
	object := os.join_path(root, 'library.o')
	os.write_file(source, r"module portable
fn worker() int {
 data := []u8{len: 4096, init: u8(index % 251)}
 gc_collect()
 for index, value in data { if value != u8(index % 251) { panic('lost allocation') } }
 return 42
}
@[export: 'portable_spawn']
pub fn start() int {
 child := spawn worker()
 return child.wait()
}
")!
	generated := cmdexec.run(@VEXE, ['-gc', 'boehm', '-d', 'use_bundled_libgc', '-nocache', '-cc',
		cc, '-is_o', '-o', object, source])
	assert generated.exit_code == 0, generated.output
	moved := os.join_path(root, 'relocated')
	os.mkdir_all(moved)!
	relocated := os.join_path(moved, 'library.o')
	os.mv(object, relocated)!
	os.rm(source)!
	main_c := os.join_path(moved, 'main.c')
	os.write_file(main_c, '#include <unistd.h>\nextern int portable_spawn(void);\nint main(void) { alarm(30); return portable_spawn() == 42 ? 0 : 1; }\n')!
	executable := os.join_path(moved, 'program')
	built := cmdexec.run(cc, ['-o', executable, relocated, main_c, collector, '-lm', '-lpthread',
		'-ldl'])
	assert built.exit_code == 0, built.output
	ran := cmdexec.run(executable, [])
	assert ran.exit_code == 0, ran.output
}

fn test_object_output_links_from_a_relocated_directory_without_native_helpers() ! {
	$if windows || freestanding || vinix {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'portable_object_runtime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'library.v')
	object := os.join_path(root, 'library.o')
	os.write_file(source, "module portable\n@[export: 'portable_add']\npub fn add(left i32, right i32) i32 { return left + right }\n")!
	generated := cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', '-cc', cc, '-is_o', '-o', object,
		source])
	assert generated.exit_code == 0, generated.output
	moved := os.join_path(root, 'relocated')
	os.mkdir_all(moved)!
	relocated := os.join_path(moved, 'library.o')
	os.mv(object, relocated)!
	os.rm(source)!
	main_c := os.join_path(moved, 'main.c')
	os.write_file(main_c, 'extern int portable_add(int, int);\nint main(void) { return portable_add(10, 20) == 30 ? 0 : 1; }\n')!
	executable := os.join_path(moved, 'program')
	built := cmdexec.run(cc, ['-o', executable, relocated, main_c, '-lm', '-lpthread'])
	assert built.exit_code == 0, built.output
	ran := cmdexec.run(executable, [])
	assert ran.exit_code == 0, ran.output
}

fn test_directory_test_runner_declares_hidden_string_comparisons() ! {
	$if windows || freestanding || vinix {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'portable_directory_test_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'sample_test.v'), 'fn test_sample() { assert 6 * 7 == 42 }\n')!
	mut args := ['-cc', cc, '-nocache', '-stats']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
	}
	// The generated directory has its own test file and function names.
	ran := cmdexec.run_in_merged_with_env(@VEXE, [...args, 'test', root], '', {
		'VTEST_ONLY':    ''
		'VTEST_ONLY_FN': ''
	})
	assert ran.exit_code == 0, ran.output
	assert ran.output.contains('1 passed'), ran.output
	assert ran.output.contains('1 assert | main.test_sample()'), ran.output
}

fn test_portable_gc_helper_preserves_linux_header_linkage() ! {
	$if windows || freestanding || vinix {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	mut g := FlatGen.new()
	g.set_output_cross_c(true)
	g.compile_defines << 'gcboehm'
	g.portable_native_runtime_helpers()
	code := g.sb.str()
	linux_header := $embed_file('@VEXEROOT/vlib/builtin/gc_debugger_linux.h').to_string()
	assert code.contains(linux_header)
	assert !code.contains('static inline static')
	root := os.join_path(os.vtmp_dir(), 'portable_linux_gc_guard_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'helpers.c')
	output := os.join_path(root, 'preprocessed.c')
	// Load the host collector SDK before enabling the guarded Linux helper text.
	os.write_file(source, '#include <gc.h>\n#ifndef __linux__\n#define __linux__ 1\n#endif\n' + code)!
	// Enable the Linux helper branch with the host SDK; this checks preprocessing,
	// not execution of Linux-specific root registration on another platform.
	mut args := ['-E', '-P', '-I', os.join_path(@VEXEROOT, 'thirdparty', 'libgc', 'include')]
	$if !linux {
		// The portable text also contains the Linux syscall facade. Supply its
		// unavailable SDK include for preprocessing; this fixture does not compile
		// or execute that facade, and Linux hosts keep using their real SDK.
		sdk := os.join_path(root, 'linux_sdk')
		os.mkdir_all(os.join_path(sdk, 'sys'))!
		os.write_file(os.join_path(sdk, 'sys', 'prctl.h'), '#pragma once\nint prctl(int, ...);\n')!
		args << ['-I', sdk]
	}
	args << ['-o', output, source]
	preprocessed := cmdexec.run(cc, args)
	assert preprocessed.exit_code == 0, preprocessed.output
	text := os.read_file(output)!
	assert text.contains('v_gc_can_register_main_data_roots_impl'), text
	assert !text.contains('static inline static')
}

fn test_linux_gettid_respects_header_and_headerless_syscall_declarations() ! {
	cc := os.find_abs_path_of_executable('clang') or { return }
	mut g := FlatGen.new()
	g.libc_compat_fns['gettid'] = true
	g.libc_compat_decls()
	code := g.sb.str()
	root := os.join_path(os.vtmp_dir(), 'linux_gettid_declarations_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut sources := []string{cap: 2}
	for system_headers in [false, true] {
		source := os.join_path(root, '${system_headers}.c')
		// Model the declaration supplied by unistd.h before object output applies
		// internal_linkage. No Linux SDK or Linux runtime is needed for this check.
		prefix := if system_headers {
			'#define V_MANUAL_STDLIB_HEADERS 1\nlong syscall(long number, ...);\n#pragma clang attribute push (__attribute__((internal_linkage)), apply_to = function)\n'
		} else {
			''
		}
		suffix := if system_headers { '\n#pragma clang attribute pop\n' } else { '' }
		os.write_file(source, 'typedef int gettid_begin_${system_headers};\n#define __linux__ 1\n#define SYS_gettid 178\ntypedef unsigned int u32;\n' +
			prefix + code + suffix + '\ntypedef int gettid_end_${system_headers};\n')!
		sources << source
	}
	preprocessed := cmdexec.run(cc, ['-E', '-P', ...sources])
	assert preprocessed.exit_code == 0, preprocessed.output
	for system_headers in [false, true] {
		begin := 'typedef int gettid_begin_${system_headers};'
		end := 'typedef int gettid_end_${system_headers};'
		assert preprocessed.output.contains(begin), preprocessed.output
		output := preprocessed.output.all_after(begin)
		assert output.contains(end), preprocessed.output
		text := output.all_before(end)
		assert text.count('long syscall(long number, ...);') == 1, text
		assert text.contains('return (u32)syscall(178);'), text
	}
	checked := cmdexec.run(cc, ['-fsyntax-only', '-Werror=implicit-function-declaration', ...sources])
	assert checked.exit_code == 0, checked.output
}
