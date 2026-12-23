module c

import os
import time
import v.cmdexec

const native_sdk_abi_root = os.join_path(os.vtmp_dir(),
	'native_sdk_abi_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(native_sdk_abi_root) or {}
}

fn check_linux_native_abi() ! {
	$if musl ? {
		// Use musl-gcc for comparisons against musl's headers, independently of host cc.
		cc := os.find_abs_path_of_executable('musl-gcc') or { 'cc' }
		check_native_sdk_sources('musl', cc, {
			'open_flags': linux_open_flags_sdk_source()
			'rusage':     linux_rusage_sdk_source()
		})!
	} $else {
		check_ordinary_native_sdk()!
	}
}

fn check_ordinary_native_sdk() ! {
	mut sources := {
		'mmap':         mmap_sdk_probe_source()
		'openbsd_stat': openbsd_stat_sdk_probe_source()
		'statvfs':      statvfs_sdk_probe_source()
	}
	$if linux && !freestanding && !musl ? {
		sources['open_flags'] = linux_open_flags_sdk_source()
		sources['rusage'] = linux_rusage_sdk_source()
	}
	check_native_sdk_sources('native', 'cc', sources)!
}

fn check_native_sdk_sources(group string, cc string, sources map[string]string) ! {
	root := os.join_path(native_sdk_abi_root, group)
	checked := os.join_path(root, 'passed')
	if os.is_file(checked) {
		return
	}
	os.mkdir_all(root)!
	mut paths := []string{cap: sources.len}
	for name, source in sources {
		path := os.join_path(root, '${name}.c')
		os.write_file(path, source)!
		paths << path
	}
	// Separate source files keep each test's feature macros and declarations local.
	result := cmdexec.run(cc, ['-std=c11', '-Werror', '-fsyntax-only', ...paths])
	assert result.exit_code == 0, result.output
	os.write_file(checked, '')!
}

fn linux_open_flags_sdk_source() string {
	mut g := FlatGen.new()
	g.headerless_linux_constants()
	constants := ['O_DIRECTORY', 'O_NOFOLLOW', 'O_RDONLY', 'O_WRONLY', 'O_RDWR', 'O_CREAT', 'O_EXCL',
		'O_NOCTTY', 'O_TRUNC', 'O_APPEND', 'O_NONBLOCK', 'O_SYNC', 'O_CLOEXEC', 'AT_FDCWD',
		'AT_REMOVEDIR', 'F_GETFD', 'F_SETFD', 'F_GETFL', 'F_SETFL', 'F_SETLK', 'F_SETLKW', 'FD_CLOEXEC',
		'MADV_DONTNEED']
	mut code := '#define _GNU_SOURCE 1\n#include <fcntl.h>\n#include <sys/mman.h>\n'
	for name in constants {
		code += 'enum { SDK_${name} = ${name} };\n'
	}
	for name in constants {
		code += '#undef ${name}\n'
	}
	for line in g.sb.str().split_into_lines() {
		if line.starts_with('#define ') {
			name := line.all_after('#define ').all_before(' ')
			if name in constants {
				code += '${line}\n'
			}
		} else if line.starts_with('#') {
			code += '${line}\n'
		}
	}
	for name in constants {
		code += '_Static_assert(${name} == SDK_${name}, "${name} value");\n'
	}
	return code
}

fn linux_rusage_sdk_source() string {
	mut g := FlatGen.new()
	g.headerless_rusage_struct()
	mut defines := ''
	$if musl ? {
		defines = '#define CUSTOM_DEFINE_musl 1\n'
	}
	fields := ['ru_utime', 'ru_stime', 'ru_maxrss', 'ru_ixrss', 'ru_idrss', 'ru_isrss', 'ru_minflt',
		'ru_majflt', 'ru_nswap', 'ru_inblock', 'ru_oublock', 'ru_msgsnd', 'ru_msgrcv', 'ru_nsignals',
		'ru_nvcsw', 'ru_nivcsw']
	mut code := defines + '#define rusage SDK_rusage\n#include <sys/resource.h>\n#include <stddef.h>\n#undef rusage\n' + g.sb.str()
	code += '_Static_assert(sizeof(struct rusage) == sizeof(struct SDK_rusage), "rusage size");\n'
	code += '_Static_assert(_Alignof(struct rusage) == _Alignof(struct SDK_rusage), "rusage alignment");\n'
	for field in fields {
		code += '_Static_assert(offsetof(struct rusage, ${field}) == offsetof(struct SDK_rusage, ${field}), "${field} offset");\n'
		code += '_Static_assert(sizeof(((struct rusage*)0)->${field}) == sizeof(((struct SDK_rusage*)0)->${field}), "${field} width");\n'
	}
	return code
}

fn test_linux_open_flags_match_native_libc() {
	$if !linux || freestanding {
		return
	}
	check_linux_native_abi()!
}

fn test_linux_rusage_storage_matches_native_libc() {
	$if !linux || freestanding {
		return
	}
	check_linux_native_abi()!
}

fn statvfs_sdk_probe_source() string {
	mut g := FlatGen.new()
	g.headerless_statvfs_struct()
	fields := ['f_bsize', 'f_frsize', 'f_blocks', 'f_bfree', 'f_bavail', 'f_files', 'f_ffree',
		'f_favail', 'f_fsid', 'f_flag', 'f_namemax']
	mut code := '#define statvfs SDK_statvfs\n#include <sys/statvfs.h>\n#include <stddef.h>\n#undef statvfs\ntypedef unsigned int u32;\n' + g.sb.str()
	code += '_Static_assert(sizeof(struct statvfs) == sizeof(struct SDK_statvfs), "statvfs size");\n'
	code += '_Static_assert(_Alignof(struct statvfs) == _Alignof(struct SDK_statvfs), "statvfs alignment");\n'
	for field in fields {
		code += '_Static_assert(offsetof(struct statvfs, ${field}) == offsetof(struct SDK_statvfs, ${field}), "${field} offset");\n'
		code += '_Static_assert(sizeof(((struct statvfs*)0)->${field}) == sizeof(((struct SDK_statvfs*)0)->${field}), "${field} width");\n'
	}
	return code
}

fn test_headerless_statvfs_matches_native_sdk() {
	$if !macos && !linux {
		return
	}
	check_ordinary_native_sdk()!
}

fn openbsd_stat_sdk_probe_source() string {
	mut g := FlatGen.new()
	g.headerless_openbsd_stat_struct()
	mut code := '#include <stddef.h>\ntypedef unsigned int u32;\ntypedef int i32;\ntypedef unsigned long long u64;\ntypedef long long i64;\n' +
		g.sb.str()
	// Offsets of the OpenBSD amd64/arm64 `struct stat` from <sys/stat.h>.
	code += '#if __SIZEOF_POINTER__ == 8\n'
	for field, offset in {
		'st_mode':        0
		'st_dev':         4
		'st_ino':         8
		'st_nlink':       16
		'st_uid':         20
		'st_gid':         24
		'st_rdev':        28
		'st_atime':       32
		'st_mtime':       48
		'st_ctime':       64
		'st_size':        80
		'st_blocks':      88
		'st_blksize':     96
		'st_flags':       100
		'st_gen':         104
		'__st_birthtime': 112
	} {
		code += '_Static_assert(offsetof(struct stat, ${field}) == ${offset}, "${field} offset");\n'
	}
	code += '_Static_assert(sizeof(struct stat) == 128, "stat size");\n#endif\n'
	return code
}

fn test_headerless_openbsd_stat_matches_lp64_offsets() {
	$if !macos && !linux {
		return
	}
	check_ordinary_native_sdk()!
}

fn mmap_sdk_probe_source() string {
	mut g := FlatGen.new()
	g.headerless_mmap_constants($if macos { '0x1000' } $else { '0x20' }, $if macos { '0x0010' } $else { '0x4' })
	mut code := '#define _GNU_SOURCE 1\n#include <sys/mman.h>\nenum { sdk_shared = MAP_SHARED, sdk_sync = MS_SYNC, sdk_anon = MAP_ANONYMOUS };\n'
	for name in ['PROT_READ', 'PROT_WRITE', 'PROT_EXEC', 'MAP_SHARED', 'MAP_PRIVATE', 'MAP_FIXED',
		'MAP_ANONYMOUS', 'MAP_ANON', 'MAP_FAILED', 'MS_SYNC'] {
		code += '#undef ${name}\n'
	}
	code += g.sb.str()
	code += '_Static_assert(MAP_SHARED == sdk_shared, "MAP_SHARED");\n_Static_assert(MS_SYNC == sdk_sync, "MS_SYNC");\n_Static_assert(MAP_ANONYMOUS == sdk_anon, "MAP_ANONYMOUS");\n'
	code += '_Static_assert(__builtin_types_compatible_p(__typeof__(&msync), int (*)(void*, size_t, int)), "msync prototype");\n'
	return code
}

fn test_mmap_constants_match_the_native_sdk() {
	$if !macos && !linux {
		return
	}
	check_ordinary_native_sdk()!
}
