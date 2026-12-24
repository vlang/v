module c

import arrays.parallel
import os
import strings
import v.cmdexec
import v.flat
import v.markused
import v.parser
import v.pref
import v.transform
import v.types
import v.util.cache_refresh
import v.workers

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
	headerless := os.join_path(root, 'headerless')
	sdk := os.join_path(root, 'sdk')
	os.write_file(headerless + '.c.v', program)!
	os.write_file(sdk + '.c.v', '#include <sys/mman.h>\n' + program)!
	programs := [headerless, sdk]
	builds := parallel.amap(programs, fn (executable string) os.Result {
		return cmdexec.run(@VEXE, ['-b', 'c', '-nocache', '-gc', 'none', '-cc', 'clang', '-cflags',
			'-Werror=implicit-function-declaration', '-o', executable, executable + '.c.v'])
	}, workers: 2)
	for i, executable in programs {
		// Inspect the same C translation used to build each executable.
		compiled := builds[i]
		c_file := executable + '.c'
		assert compiled.exit_code == 0, compiled.output
		code := os.read_file(c_file)!
		if executable == sdk {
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
	os.write_file(source, 'import os\nfn main() {\n mut mapping := os.mmap_create("mapped", 4096) or { panic(err) }\n mapping.sync() or { panic(err) }\n mapping.close()\n}\n')!
	targets := ['freebsd', 'openbsd', 'dragonfly']
	results := parallel.amap(targets, fn [root, source] (target string) os.Result {
		c_file := os.join_path(root, '${target}.c')
		return cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-os', target, '-arch', 'x86', '-o',
			c_file, source])
	}, workers: 3)
	for i, target in targets {
		generated := results[i]
		assert generated.exit_code == 0, '${target}: ${generated.output}'
		code := os.read_file(os.join_path(root, '${target}.c'))!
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
	os.write_file(source, 'import os\nfn main() {\n mut mapping := os.mmap_create(os.args[1], 4096) or { panic(err) }\n mapping.close()\n}\n')!
	arches := ['amd64', 'arm32']
	results := parallel.amap(arches, fn [root, source] (arch string) os.Result {
		c_file := os.join_path(root, '${arch}.c')
		return cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-os', 'linux', '-arch', arch, '-cross',
			'-d', 'v3_headerless_bootstrap', '-o', c_file, source])
	}, workers: 2)
	for i, arch in arches {
		generated := results[i]
		assert generated.exit_code == 0, '${arch}: ${generated.output}'
		code := os.read_file(os.join_path(root, '${arch}.c'))!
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
		os.write_file(probe, '#define ${define} 1\n#include "arm32.c"\n')!
		probes << probe
	}
	os.write_file(os.join_path(root, 'sdk', 'sys', 'mman.h'), declarations.join('') + 'void *mmap(void *addr, __SIZE_TYPE__ len, int prot, int flags, int fd, off_t offset);
int munmap(void *addr, __SIZE_TYPE__ len);
int msync(void *addr, __SIZE_TYPE__ len, int flags);
')!
	check_clang_targets(clang, ['armv7-unknown-linux-gnueabihf', 'i686-unknown-linux-gnu'],
		['-I${os.join_path(root, 'sdk')}', ...probes])
}

fn check_clang_targets(clang string, targets []string, args []string) {
	results := parallel.amap(targets, fn [clang, args] (target string) os.Result {
		return cmdexec.run(clang, ['-target', target, '-std=c99', '-fsyntax-only', '-Wno-everything',
			'-Werror=implicit-function-declaration', ...args])
	}, workers: 4)
	for i, checked in results {
		assert checked.exit_code == 0, '${targets[i]}: ${checked.output}'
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
	native_file := os.join_path(root, 'native.c')
	native_job := spawn cmdexec.run(@VEXE, ['-nocache', '-o', native_file, source])
	generated := cmdexec.run(@VEXE, ['-nocache', '-os', 'linux', '-cross', '-d',
		'v3_headerless_bootstrap', '-o', c_file, source])
	native := native_job.wait()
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
	assert code.count('#define __internal_symbol_ms() map_hash_string, map_eq_string, map_clone_string, map_free_string') == 1
	assert code.count('#define __internal_symbol_mi(N) map_hash_int_##N, map_eq_int_##N, map_clone_int_##N, map_free_nop') == 1
	assert code.contains('__internal_symbol_mi(w)'), 'int-keyed maps use the pointer-width callbacks'
	assert code.contains('#define map_hash_int_w map_hash_int_4')
	assert code.contains('portable_max_int()'), 'max_int follows the C target'
	assert code.contains('closure__portable_closure_thunk()'), 'the closure thunk follows the C target'
	assert code.contains('Array_fixed___v_int_3'), 'derived names spell int the same for every width'
	if clang := os.find_abs_path_of_executable('clang') {
		check_clang_targets(clang, ['x86_64-unknown-linux-gnu', 'aarch64-unknown-linux-gnu',
			'armv7-unknown-linux-gnueabihf', 'i686-unknown-linux-gnu'], [
			'-Werror=incompatible-pointer-types',
			'-Wno-error=incompatible-pointer-types-discards-qualifiers',
			'-Werror=int-conversion',
			c_file,
		])
	}
	// The ordinary output keeps the native spelling of `int`, and defines the
	// target-independent names C code uses for V's platform types.
	assert native.exit_code == 0, native.output
	native_code := os.read_file(native_file)!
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
	body := '\n_Static_assert(sizeof(v_run_signal_set) >= sizeof(native_signal_set), "signal set storage");\n_Static_assert(_Alignof(v_run_signal_set) >= _Alignof(native_signal_set), "signal set alignment");\nint main(void) { return v_run_signals_begin() || v_run_signals_finish(); }\n'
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
	snapshot := spawn cmdexec.run(@VEXE, ['-gc', 'none', '-prealloc', '-nocache', '-os', 'cross',
		'-o', c_source, source])
	// Cached cross builds also link native helper objects; the embedded installer
	// must not export a second copy of the native signal-handler symbol.
	cache := os.join_path(root, 'cache')
	// Keep the cold and warm cache runs in order while the uncached snapshot builds.
	mut runs := []os.Result{cap: 2}
	for _ in 0 .. 2 {
		runs << cmdexec.run_in_merged_with_env(@VEXE, ['-cc', cc, '-gc', 'none', '-prealloc', '-os',
			'cross', 'run', source], '', {
			'V3CACHE': cache
		})
	}
	generated := snapshot.wait()
	for cached in runs {
		assert cached.exit_code == 0, cached.output
		assert cached.output.trim_space() == 'portable', cached.output
	}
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
	assert g.inlined_c_declared_fns['v_modulecache_file_metadata']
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
	definition := code.index('V_PEAK_RSS_SCOPE V_PEAK_RSS_INT v_bench_peak_rss_kb(void)') or { -1 }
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
		os.write_file(source, 'typedef ${spelling} i64;\n#define V_PEAK_RSS_INT i64\n${header}i64 v_bench_peak_rss_kb(void);\nint main(void) { return v_bench_peak_rss_kb() < 0; }\n')!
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
	// Skip optimizing the nested test runner for this single sample.
	mut args := ['-cc', cc, '-no-prod-options', '-nocache', '-stats']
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

fn test_refresh_keeps_updated_module_flags_and_project_group_order() {
	mut a := flat.FlatAst.new()
	a.add_node(flat.Node{ kind: .file, value: os.join_path(@VEXEROOT, 'vlib', 'sample', 'sample.v') })
	a.add_node(flat.Node{ kind: .module_decl, value: 'sample' })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-DMODULE=new') })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-DADDED') })
	project := [
		cache_refresh.FlagGroup{ flags: ['-DSTART'], at_start: true, in_main: true },
		cache_refresh.FlagGroup{ flags: ['-DPROJECT', '-include', 'config.h'], in_main: true },
	]
	flags := cache_directive_flags_with_project(&a, @VEXEROOT, pref.target_from('linux', 'amd64') or { panic(err) }, map[string]string{}, project)
	assert flags == ['-DSTART', '-DMODULE=new', '-DADDED', '-DPROJECT', '-include', 'config.h']
}

fn test_refresh_deduplicates_project_groups_before_linker_filtering() {
	fresh := CFlagDirectiveGroup{ flags: ['-DDUP', '-L', 'library'], in_main: false }
	recorded := CFlagDirectiveGroup{ flags: ['-DDUP'], in_main: true, identity: fresh.flags.join('\x00') }
	assert ordered_c_flag_directive_groups([fresh, recorded]) == fresh.flags
}

fn test_project_flag_inventory_excludes_vlib_and_keeps_vlib_entry_files() {
	mut a := flat.FlatAst.new()
	module_file := os.join_path(@VEXEROOT, 'vlib', 'sample', 'sample.v')
	entry_file := os.join_path(@VEXEROOT, 'vlib', 'sample', 'sample_test.v')
	project_file := os.join_path(os.vtmp_dir(), 'project', 'main.v')
	for file in [module_file, entry_file, project_file] {
		a.add_node(flat.Node{ kind: .file, value: file })
		a.add_node(flat.Node{
			kind:  .module_decl
			value: if file == module_file {
				'sample'
			} else {
				'main'
			}
		})
		a.add_node(flat.Node{
			kind:  .directive
			value: 'flag'
			typ:   flat.source_type_id(if file == module_file {
				'-DMODULE'
			} else {
				'-DPROJECT'
			})
		})
	}
	groups := cache_project_flag_groups(&a, @VEXEROOT, pref.target_from('linux', 'amd64') or { panic(err) }, map[string]string{}, {
		entry_file: true
	})
	assert groups.len == 2
	assert groups.all(it.flags == ['-DPROJECT'] && it.in_main)
}

fn generate_import_cache_reuse_source(mut g FlatGen) string {
	source_path := os.join_path(os.temp_dir(), 'v_import_cache_reuse_${os.getpid()}.v')
	os.write_file(source_path, 'fn main() {
	println(1)
}
') or {
		panic(err)
	}
	defer {
		os.rm(source_path) or {}
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(source_path)
	defer { a.free_parents() }
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	// Serial generation: it has no function dispatch that resets lookup caches.
	return g.gen_with_used_options(a, used_fns, &tc, true)
}

// One FlatGen may generate more than one program. The import front caches keep
// answers, including misses, from the previous program's checker; a new
// generation must not resolve imports through them.
fn test_import_caches_do_not_survive_into_the_next_generation() {
	mut first_a := flat.FlatAst.new()
	mut first_tc := types.TypeChecker.new(&first_a)
	first_tc.file_imports['shared.v\nmodel'] = 'first.model'
	mut g := FlatGen.new()
	g.a = &first_a
	g.tc = &first_tc
	assert g.cached_file_import('shared.v', 'model')? == 'first.model'
	assert g.tc.file_selective_import_ids_by_name('shared.v', 'Item') == none

	c_source := generate_import_cache_reuse_source(mut g)
	// A Windows target has a wide entry point, see windows_entry_point_test.v.
	entry_point := if g.target.os == 'windows' { 'int wmain(' } else { 'int main(' }
	assert c_source.contains(entry_point), c_source
	// The same file/alias keys now resolve through the new program's checker.
	g.tc.file_imports['shared.v\nmodel'] = 'second.model'
	item_id := flat.source_type_id('second.Item')
	g.tc.selective_import_files['shared.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('Item'): [item_id]
		}
	}
	assert g.cached_file_import('shared.v', 'model')? == 'second.model'
	assert g.tc.file_selective_import_ids_by_name('shared.v', 'Item')? == [item_id]
}

fn test_normalize_call_key_cache_follows_alternating_file_and_module_contexts() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.fn_param_types['first.target'] = []types.Type{}
	tc.fn_param_types['second.target'] = []types.Type{}
	tc.selective_import_files['first.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('target'): [flat.source_type_id('first.target')]
		}
	}
	tc.selective_import_files['second.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('target'): [flat.source_type_id('second.target')]
		}
	}
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	for _ in 0 .. 3 {
		tc.cur_module = 'main'
		tc.cur_file = 'first.v'
		assert g.normalize_call_key('target') == 'first.target'
		assert g.normalize_call_key('target') == 'first.target'
		tc.cur_file = 'second.v'
		assert g.normalize_call_key('target') == 'second.target'
		tc.cur_file = 'shared.v'
		tc.cur_module = 'first'
		assert g.normalize_call_key('target') == 'first.target'
		tc.cur_module = 'second'
		assert g.normalize_call_key('target') == 'second.target'
	}
}

fn test_normalize_call_key_worker_cache_has_independent_context() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.fn_param_types['first.target'] = []types.Type{}
	tc.fn_param_types['second.target'] = []types.Type{}
	tc.cur_module = 'first'
	tc.cur_file = 'shared.v'
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	assert g.normalize_call_key('target') == 'first.target'
	mut worker := g.new_parallel_worker(1)
	assert worker.normalize_call_cache != g.normalize_call_cache
	worker.tc.cur_module = 'second'
	assert worker.normalize_call_key('target') == 'second.target'
	assert g.normalize_call_key('target') == 'first.target'
	assert g.normalize_call_cache.module == 'first'
}

fn test_source_type_recent_cache_preserves_zero_keys_and_cached_misses() {
	mut cache := ContextSourceTypeLookupCache{}
	assert cache.get(0) == none
	assert cache.get(1) == none
	cache.put(0, 0)
	cache.put(1, 42)
	assert cache.get(0)? == 0
	assert cache.get(1)? == 42
	cache.put(1, 0)
	cache.put(2, 3)
	assert cache.get(1)? == 0
	assert cache.get(3) == none
	cache.put(0, 19)
	cache.put(2, 3)
	assert cache.get(0)? == 19
}

fn test_source_type_recent_cache_collisions_repopulate_from_the_full_map() {
	mut cache := ContextSourceTypeLookupCache{}
	for i in 0 .. 512 {
		cache.put(u32(i), u32(i * 3))
	}
	for i in 0 .. 512 {
		assert cache.get(u32(i))? == u32(i * 3)
		slot := int(u32(i) & 63)
		assert cache.recent[slot].valid
		assert cache.recent[slot].name == u32(i)
	}
	for _ in 0 .. 4 {
		for name in [u32(0), 64, 128, 192, 256, 320, 384, 448] {
			assert cache.get(name)? == name * 3
		}
	}
	cache.put(64, 0)
	assert cache.get(0)? == 0
	assert cache.get(64)? == 0
	assert cache.get(512) == none
}

fn test_source_type_recent_cache_context_changes_clear_all_cache_layers() {
	mut cache := ContextSourceTypeLookupCache{}
	cache.select_context('first.v', 'first')
	cache.put(0, 0)
	cache.put(1, 42)
	cache.select_context('first.v'.clone(), 'first'.clone())
	assert cache.get(0)? == 0
	assert cache.get(1)? == 42
	for context in [['second.v', 'first'], ['second.v', 'second'], ['first.v', 'first']] {
		cache.select_context(context[0], context[1])
		assert !cache.last_valid
		assert cache.entries.len == 0
		for entry in cache.recent {
			assert !entry.valid
		}
		assert cache.get(0) == none
		assert cache.get(1) == none
		cache.put(0, 0)
		cache.put(1, 43)
	}
}

fn test_source_type_recent_cache_workers_and_scratch_batches_are_private() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.enum_selector_cache.select_context('same.v', 'main')
	g.enum_selector_cache.put(1, 2)
	mut worker := g.new_parallel_worker(1)
	assert worker.enum_selector_cache != g.enum_selector_cache
	assert worker.enum_selector_cache.get(1) == none
	worker.enum_selector_cache.select_context('same.v', 'main')
	worker.enum_selector_cache.put(1, 3)
	assert g.enum_selector_cache.get(1)? == 2
	assert worker.enum_selector_cache.get(1)? == 3
	own := g.enum_selector_cache
	saved := g.begin_scratch_lookup_caches()
	assert g.enum_selector_cache != own
	assert g.enum_selector_cache.get(1) == none
	g.enum_selector_cache.select_context('same.v', 'main')
	g.enum_selector_cache.put(1, 4)
	g.restore_scratch_lookup_caches(saved)
	assert g.enum_selector_cache == own
	assert g.enum_selector_cache.get(1)? == 2
	g.reset_context_lookup_caches()
	assert g.enum_selector_cache != own
	assert g.enum_selector_cache.get(1) == none
}

enum CgenModePool {
	lazy
	empty
	available
	failed
}

struct CgenModeOutput {
	code                string
	literals            []string
	fn_names            []string
	scoped              bool
	parallel            bool
	pool_present        bool
	pool_size           int
	pool_tasks          u64
	type_names_present  bool
	field_index_present bool
mut:
	launches      u64
	launch_errors u64
}

fn cgen_mode_restore_env(name string, previous ?string) {
	if value := previous {
		os.setenv(name, value, true)
	} else {
		os.unsetenv(name)
	}
}

fn cgen_mode_source() string {
	mut source := strings.new_builder(20_000)
	source.writeln('module main

const source_label = "constant literal"

__global runtime_label = initial_label()

struct Holder {
	label string = "field default literal"
}

type LabelFn = fn () string

fn initial_label() string { return "global initializer literal" }
fn fixed_row() [2]int { return [1, 2]! }
fn pair() (int, string) { return 3, "tuple literal" }
fn optional_value() ?int { return 4 }
')
	// Exceed the scoped-body threshold so this compares the serial preparation
	// path with the default dispatcher, including chunk publication and remapping.
	for i in 0 .. 130 {
		source.writeln('fn helper_${i}() string { return "body literal ${i}" }')
	}
	source.writeln('fn main() {
	holder := Holder{}
	row := fixed_row()
	value, label := pair()
	optional := optional_value() or { 0 }
	callback := LabelFn(helper_0)
	_ = callback()
	_ = holder.label
	_ = row[0] + value + optional
	_ = label
	_ = source_label
	_ = runtime_label
')
	for i in 0 .. 130 {
		source.writeln('\t_ = helper_${i}()')
	}
	source.writeln('}')
	return source.str()
}

fn cgen_mode_generate(source string, pool_mode CgenModePool, no_parallel bool) CgenModeOutput {
	mut prefs := pref.new_preferences()
	prefs.enable_globals = true
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_text('cgen_mode.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.enable_globals = true
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used, _ := markused.mark_all_used_with_generic_usage(a, tc, [])
	match pool_mode {
		.lazy {}
		.empty { a.worker_pool = workers.new(0) }
		.available { a.worker_pool = workers.new(2) }
		.failed {
			previous := os.getenv_opt('V3_TEST_PTHREAD_CREATE_FAIL')
			os.setenv('V3_TEST_PTHREAD_CREATE_FAIL', 'pool:all', true)
			a.worker_pool = workers.new(2)
			cgen_mode_restore_env('V3_TEST_PTHREAD_CREATE_FAIL', previous)
		}
	}
	defer { a.close_workers() }
	mut g := FlatGen.new()
	g.set_skip_generics(true)
	g.set_scope_parallel_workers(true)
	code := g.gen_with_used_options(a, used, &tc, no_parallel)
	mut result := CgenModeOutput{
		code:                code
		literals:            g.str_lits.clone()
		fn_names:            g.used_fn_names.clone()
		scoped:              g.scope_parallel_workers
		parallel:            g.parallel_used
		pool_present:        !isnil(a.worker_pool)
		pool_size:           a.worker_count()
		pool_tasks:          a.worker_tasks_run()
		type_names_present:  !isnil(g.type_name_short_index)
		field_index_present: !isnil(g.struct_field_index_base)
	}
	if !isnil(a.worker_pool) {
		stats := a.worker_pool.stats()
		result.launches = stats.launch_attempts
		result.launch_errors = stats.launch_failures
	}
	return result
}

fn test_codegen_pool_states_match_serial_literals_and_scoped_bodies() {
	previous_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '4', true)
	defer { cgen_mode_restore_env('VJOBS', previous_jobs) }
	source := cgen_mode_source()
	serial := cgen_mode_generate(source, .empty, true)
	check_codegen_with_empty_pool(source, serial)
	check_codegen_after_pool_launch_failure(source, serial)
	check_codegen_with_available_workers(source, serial)
}

fn check_codegen_with_empty_pool(source string, serial CgenModeOutput) {
	default_mode := cgen_mode_generate(source, .empty, false)
	assert default_mode.code == serial.code
	assert default_mode.literals == serial.literals
	assert default_mode.fn_names == serial.fn_names
	assert default_mode.scoped
	assert !default_mode.parallel
	assert default_mode.pool_present
	assert default_mode.pool_size == 0
	assert default_mode.pool_tasks == 0
	$if !v3_no_parallel ? {
		// Runtime serial preparation interns the complete AST literal table.
		assert default_mode.literals.contains('constant literal')
	}
	// Constants use inline storage even when complete-AST interning is compiled out.
	assert default_mode.code.contains('source_label = (string){(u8*)"constant literal", 16, 1};')
	field_literal_id := default_mode.literals.index('field default literal')
	assert field_literal_id >= 0
	assert default_mode.code.contains('.label = _s${field_literal_id}')
	assert default_mode.literals.contains('field default literal')
	assert default_mode.literals.contains('body literal 129')
	assert default_mode.code.contains(' fixed_row(')
	assert default_mode.code.contains(' optional_value(')
	// Completed generation drains the scratch segments into the returned C.
	// Check that every published body still refers to its owned literal table.
	for i in 0 .. 130 {
		header := 'string helper_${i}(void) {'
		assert default_mode.code.contains(header), header
		body := default_mode.code.all_after_last(header).all_before('\n}')
		literal_id := default_mode.literals.index('body literal ${i}')
		assert literal_id >= 0
		assert body.contains('return _s${literal_id};'), body
	}
}

fn check_codegen_after_pool_launch_failure(source string, serial CgenModeOutput) {
	failed := cgen_mode_generate(source, .failed, false)
	assert failed.code == serial.code
	assert failed.literals == serial.literals
	assert failed.fn_names == serial.fn_names
	assert failed.launches == 2
	assert failed.launch_errors == 2
	assert failed.pool_size == 0
	assert failed.pool_tasks == 0
	assert failed.scoped
	assert !failed.parallel
}

fn test_one_job_codegen_keeps_a_lazy_pool_and_matches_explicit_serial() {
	previous_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '1', true)
	defer { cgen_mode_restore_env('VJOBS', previous_jobs) }
	source := cgen_mode_source()
	serial := cgen_mode_generate(source, .lazy, true)
	default_mode := cgen_mode_generate(source, .lazy, false)
	assert serial.type_names_present
	assert default_mode.type_names_present
	assert serial.field_index_present
	assert default_mode.field_index_present
	assert default_mode.code == serial.code
	assert default_mode.literals == serial.literals
	assert default_mode.fn_names == serial.fn_names
	assert !default_mode.pool_present
	assert !default_mode.parallel
	assert default_mode.scoped
}

fn check_codegen_with_available_workers(source string, serial CgenModeOutput) {
	available := cgen_mode_generate(source, .available, false)
	assert available.code == serial.code
	assert available.literals == serial.literals
	assert available.fn_names == serial.fn_names
	assert available.scoped
	$if v3_no_parallel ? {
		assert !available.parallel
		assert available.pool_tasks == 0
	} $else {
		if available.pool_size > 0 {
			assert available.parallel
			assert available.pool_tasks > 0
		}
	}
}

fn test_multijob_codegen_preserves_lazy_pool_creation() {
	previous_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '4', true)
	defer { cgen_mode_restore_env('VJOBS', previous_jobs) }
	source := cgen_mode_source()
	serial := cgen_mode_generate(source, .lazy, true)
	default_mode := cgen_mode_generate(source, .lazy, false)
	assert default_mode.code == serial.code
	assert default_mode.literals == serial.literals
	assert !serial.pool_present
	assert default_mode.scoped
	$if v3_no_parallel ? {
		assert !default_mode.pool_present
		assert !default_mode.parallel
	} $else {
		assert default_mode.pool_present
		if default_mode.pool_size > 0 {
			assert default_mode.parallel
		}
	}
}

// The generated C must not depend on how many jobs the compiler uses. Later
// stages append synthesized nodes, here the `typeof(x).name` literals of the
// `name_of[T]` instances, in the order their parallel workers finish; only
// function bodies use the closures' `fn (i64) i64` type, which a declaration
// task running beside the body workers cannot see; and the serial transform
// reaches the `Shape` equality helper with a temporary counter that the
// consts advanced.
fn test_generated_c_does_not_depend_on_the_job_count() {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_job_count_independent_${os.getpid()}')
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	// Enough functions for the parallel transform and the parallel cgen dispatch.
	fn_count := 160
	mut source := strings.new_builder(60_000)
	source.writeln('module main

struct Point {
	x int
	y string
}

type Shape = Point | int

const points = [Point{
	x: 1
	y: "a"
}]
const lookup = {
	"a": 1
}

fn name_of[T](x T) string {
	return typeof(x).name
}

fn same(a Shape, b Shape) bool {
	return a == b
}
')
	for i in 0 .. fn_count {
		source.writeln('struct Left${i} {
	x int
}

struct Right${i} {
	y string
}

type Pick${i} = Left${i} | Right${i}

fn work_${i}(n i64) string {
	p := if n > ${i} { Pick${i}(Left${i}{ x: int(n) }) } else { Pick${i}(Right${i}{ y: "r" }) }
	add := fn [n] (x i64) i64 {
		return x + n + ${i}
	}
	return name_of(p) + "\${add(1)}"
}
')
	}
	source.writeln('fn main() {\n\tmut total := lookup["a"]')
	for i in 0 .. fn_count {
		source.writeln('\ttotal += work_${i}(${i % 7}).len')
	}
	source.writeln('\tprintln(same(Shape(points[0]), Shape(total)))\n\tprintln(total)\n}')
	v_file := os.join_path(test_dir, 'main.v')
	os.write_file(v_file, source.str()) or { panic(err) }
	job_counts := ['1', '2', '8']
	results := parallel.amap(job_counts, fn [test_dir, v_file] (jobs string) os.Result {
		c_file := os.join_path(test_dir, 'main_${jobs}.c')
		return cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-o', c_file, v_file],
			test_dir, {
				'VJOBS': jobs
			})
	}, workers: 3)
	mut first := ''
	for i, jobs in job_counts {
		generated := results[i]
		c_file := os.join_path(test_dir, 'main_${jobs}.c')
		assert generated.exit_code == 0, 'VJOBS=${jobs}: ${generated.output}'
		code := os.read_file(c_file) or { panic(err) }
		assert code.contains('"Pick${fn_count - 1}"'), 'VJOBS=${jobs}'
		assert code.contains('(*_fn_ptr_'), 'VJOBS=${jobs}'
		assert code.contains('__sum_eq_res_'), 'VJOBS=${jobs}'
		if first.len == 0 {
			first = code
			continue
		}
		assert code == first, 'VJOBS=${jobs} generated different C than VJOBS=1'
	}
}

fn test_parallel_codegen_preserves_c_function_names_shadowed_by_locals() ! {
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_c_function_shadow_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer { os.rmdir_all(test_dir) or {} }
	os.write_file(os.join_path(test_dir, 'native.h'),
		'static int backend_probe(int value) { return value + 1; }\n')!
	source := os.join_path(test_dir, 'main.c.v')
	os.write_file(source, '#include "@DIR/native.h"\nfn C.backend_probe(value i32) i32\nfn main() {\n backend_probe := C.backend_probe(41)\n callback := C.backend_probe\n if backend_probe != 42 || callback(7) != 8 { panic("C function was shadowed") }\n println(backend_probe)\n}\n')!
	program := os.join_path(test_dir, 'program')
	exe := program + $if windows { '.exe' } $else { '' }
	c_file := '${program}.c'
	// The explicit C backend keeps the input used by the native compiler.
	mut args := ['-nocache', '-no-retry-compilation', '-b', 'c']
	// Linux native builds infer libc, while C-only builds need it spelled out.
	$if linux && glibc ? {
		args << '-glibc'
	} $else $if linux && musl ? {
		args << '-musl'
	}
	// vtest-self removes VFLAGS before executing tests. Keep the Ubuntu musl
	// toolchain and GC mode explicit for these nested native builds.
	if os.getenv('V_CI_UBUNTU_MUSL') != '' {
		args << ['-cc', 'musl-gcc', '-gc', 'none', '-d', 'use_bundled_libgc']
	} else if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
		// C-only output does not select bundled TinyCC the way a native build does.
		args << ['-cc', @CCOMPILER, '-gc', 'none']
	}
	args << '-o'
	// Run one job-count group at a time, with independent outputs for each preparation mode.
	mut checked_sources := map[string]bool{}
	for jobs in ['1', '2', '4'] {
		mut builds := []thread os.Result{}
		mut environments := []map[string]string{}
		targets := [if checked_sources.len == 0 { program } else { c_file }, program + '_unfused.c']
		for i, no_fused_prep in ['', '1'] {
			environment := {
				'VJOBS':               jobs
				'V3_NO_PAR_CGEN_PREP': no_fused_prep
			}
			environments << environment
			builds << spawn cmdexec.run_in_merged_with_env(@VEXE, [...args, targets[i], source], test_dir, environment)
		}
		for i, result in builds.wait() {
			environment := environments[i]
			label := 'VJOBS=${jobs}, no fused prep=${environment['V3_NO_PAR_CGEN_PREP']}'
			assert result.exit_code == 0, '${label}: ${result.output}'
			if targets[i] != program {
				code := os.read_file(targets[i])!
				// Every setting exercises code generation. Identical C shares a runtime check.
				if code in checked_sources {
					continue
				}
				build := cmdexec.run_in_merged_with_env(@VEXE, [...args, program, source], test_dir, environment)
				assert build.exit_code == 0, '${label}: ${build.output}'
			}
			run := cmdexec.run(exe, [])
			assert run.exit_code == 0, '${label}: ${run.output}'
			assert run.output.trim_space() == '42', '${label}: ${run.output}'
			checked_sources[os.read_file(c_file)!] = true
		}
	}
}
