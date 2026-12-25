// vtest batch: allowed
module c

import os
import v.cmdexec
import v.flat
import v.types

// Use the same libc as the V test executable. On a glibc host with musl-gcc,
// plain cc would compare a musl declaration against the glibc SDK instead.
fn linux_native_probe_cc() string {
	$if musl ? {
		return os.find_abs_path_of_executable('musl-gcc') or { 'cc' }
	}
	return 'cc'
}

fn test_linux_headerless_rwmutex_uses_native_libc_support() {
	$if !linux || freestanding {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'linux_rwmutex_libc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'import sync
fn main() {
	mut mutex := sync.new_rwmutex()
	mutex.rlock()
	mutex.runlock()
	mutex.lock()
	mutex.unlock()
	mutex.destroy()
	println("OK")
}
')!
	// This native libc probe does not need a collector or a musl libgc installation.
	result := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cc', linux_native_probe_cc(),
		'-no-retry-compilation', 'run', source])
	assert result.exit_code == 0, result.output
	assert result.output == 'OK\n', result.output
}

// rwlock_kind_decls returns the generated `#if` block that decides how
// pthread_rwlockattr_setkind_np is called.
fn rwlock_kind_decls(mut g FlatGen) string {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	g.a = &ast
	g.tc = &tc
	g.has_builtins = true
	g.builtin_abi_decls()
	lines := g.sb.str().split_into_lines()
	start := lines.index(lines.filter(it.starts_with('#if !defined(PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP)'))[0])
	mut end := start
	for end < lines.len && lines[end] != '#endif' {
		end++
	}
	return lines[start..end + 1].join('\n')
}

// Headerless C that does not know its Linux libc (vc/v.c, `-o file.c`) defines
// PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP itself. musl has no
// pthread_rwlockattr_setkind_np, so a plain call failed to link there.
fn test_unknown_linux_libc_binds_rwlock_kind_weakly() {
	mut g := FlatGen.new()
	decls := rwlock_kind_decls(mut g)
	assert decls.contains('#elif defined(__linux__) && !defined(__ANDROID__) && !defined(CUSTOM_DEFINE_glibc)'), decls
	assert decls.contains('V_WEAK int pthread_rwlockattr_setkind_np(void* attr, int kind);'), decls
	$if !linux || freestanding {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'linux_rwlock_kind_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.c')
	exe := os.join_path(dir, 'main')
	// Like the headerless output, declare the pthread API without <pthread.h>,
	// whose glibc version has its own prototypes for both functions.
	// The generated declarations use the preamble's weak-symbol macro (GNU C branch).
	os.write_file(source, '#include <stdio.h>
#if !defined(V_WEAK)
#define V_WEAK __attribute__((weak))
#endif
typedef union { unsigned char _opaque[64]; long long _align; } pthread_rwlockattr_t;
int pthread_rwlockattr_init(void* attr);
int pthread_rwlockattr_destroy(void* attr);
#define PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP 2
${decls}
V_WEAK int pthread_rwlockattr_getkind_np(const void* attr, int* kind);
int main(void) {
	pthread_rwlockattr_t attr;
	if (pthread_rwlockattr_init(&attr) != 0) return 1;
	if (pthread_rwlockattr_setkind_np(&attr, PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP) != 0) return 2;
	int (*getkind)(const void*, int*) = pthread_rwlockattr_getkind_np;
	int kind = -1;
	if (getkind == 0) {
		puts("no kind");
	} else if (getkind(&attr, &kind) == 0 && kind == PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP) {
		puts("writer");
	}
	return pthread_rwlockattr_destroy(&attr);
}
')!
	compiled := cmdexec.run(linux_native_probe_cc(), ['-std=c99', '-o', exe, source, '-lpthread'])
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	$if musl ? {
		assert run.output == 'no kind\n', run.output
	} $else {
		assert run.output == 'writer\n', run.output
	}
}

fn test_linux_rwmutex_c_output_links_without_a_libc_define() {
	$if !linux || freestanding {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'linux_rwmutex_c_output_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	c_file := os.join_path(dir, 'main.c')
	exe := os.join_path(dir, 'main')
	os.write_file(source, 'import sync
fn main() {
	mut mutex := sync.new_rwmutex()
	mutex.rlock()
	mutex.runlock()
	mutex.lock()
	mutex.unlock()
	mutex.destroy()
	println("OK")
}
')!
	// `-o file.c` leaves the libc unknown. The segfault handler lives in a separate
	// object that a plain `cc main.c` does not link.
	// Do not inherit the outer test's explicit libc selection for this probe.
	generated := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-d',
		'no_segfault_handler', '-o', c_file, source], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert generated.exit_code == 0, generated.output
	code := os.read_file(c_file)!
	assert code.split_into_lines().all(!it.starts_with('#include') || it == '#include "${os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h').replace('\\', '/')}"'), 'expected headerless C'
	assert !code.contains('#define CUSTOM_DEFINE_glibc') && !code.contains('#define CUSTOM_DEFINE_musl')
	compiled := cmdexec.run(linux_native_probe_cc(), ['-std=c99', '-w', '-o', exe, c_file, '-lm',
		'-lpthread'])
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'OK\n', run.output
}
