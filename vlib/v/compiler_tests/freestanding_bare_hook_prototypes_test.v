import arrays
import os

const bare_hook_vexe = @VEXE

// builtin's `-freestanding` branches call hooks that only a bare builtin
// implementation defines. The generated C must declare each one before its
// first call, or clang 16+ and gcc 14 reject it as an implicit declaration.
fn test_freestanding_output_declares_bare_hooks_before_use() {
	root := os.join_path(os.vtmp_dir(), 'v_freestanding_bare_hooks_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'main.v')
	os.write_file(src, 'module main

fn main() {
	eprintln("bare")
	buf := unsafe { malloc(16) }
	if buf == unsafe { nil } {
		panic("no memory")
	}
}
') or {
		panic(err)
	}
	c_file := os.join_path(root, 'main.c')
	// The assertion inspects generated Linux C, even on a Windows MSVC runner.
	// Do not inherit `-cc msvc` from VFLAGS: MSVC rejects a Linux target before Cgen.
	res := os.exec([bare_hook_vexe, '-cc', 'gcc', '-gc', 'none', '-freestanding', '-no-std', '-os',
		'linux', '-o', c_file, '${src}'])
	assert res.exit_code == 0, res.output
	c_source := os.read_file(c_file) or { panic(err) }
	assert_hooks_declared_before_use(c_source, {
		'bare_eprint': 'void bare_eprint(u8* buf, u64 len);'
		'bare_panic':  'void bare_panic(string msg);'
		'__malloc':    'void* __malloc(size_t n);'
	})
}

// A bare builtin directory may leave the allocator and exit hooks to C code linked into the
// image, or out entirely when the image never reaches them; then no V source defines them.
fn test_freestanding_output_declares_hooks_that_no_v_source_defines() {
	root := os.join_path(os.vtmp_dir(), 'v_freestanding_empty_bare_${os.getpid()}')
	os.rmdir_all(root) or {}
	bare_dir := os.join_path(root, 'bare')
	os.mkdir_all(bare_dir) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'main.v')
	os.write_file(src, 'module main

fn main() {
	eprintln("bare")
	buf := unsafe { malloc(16) }
	if buf == unsafe { nil } {
		panic("no memory")
	}
}
') or {
		panic(err)
	}
	c_file := os.join_path(root, 'main.c')
	res := os.exec([bare_hook_vexe, '-cc', 'gcc', '-gc', 'none', '-freestanding', '-bare-builtin-dir',
		bare_dir, '-os', 'linux', '-arch', 'arm32', '-o', c_file, '${src}'])
	assert res.exit_code == 0, res.output
	c_source := os.read_file(c_file) or { panic(err) }
	assert_hooks_declared_before_use(c_source, {
		'__malloc_align': 'void* __malloc_align(size_t n, size_t align);'
		'__calloc':       'void* __calloc(size_t nmemb, size_t size);'
		'__free':         'void __free(void* ptr);'
		'__exit':         'void __exit(i32 code);'
	})
}

fn assert_hooks_declared_before_use(c_source string, prototypes map[string]string) {
	for hook, prototype in prototypes {
		decl_pos := c_source.index(prototype) or {
			assert false, 'missing prototype `${prototype}`'
			return
		}
		call_pos := first_mention(c_source, '${hook}(') or {
			assert false, 'expected a call to `${hook}`'
			return
		}
		assert decl_pos <= call_pos, '`${hook}` is called before its prototype'
	}
}

// first_mention finds `text` where an identifier can start, so that `__free(` does not
// match inside `string__free(`.
fn first_mention(c_source string, text string) ?int {
	mut start := 0
	for {
		idx := c_source.index_after(text, start) or { return none }
		if idx == 0 || !(c_source[idx - 1].is_letter() || c_source[idx - 1].is_digit()
			|| c_source[idx - 1] == `_`) {
			return idx
		}
		start = idx + 1
	}
	return none
}

fn test_hosted_output_does_not_declare_bare_hooks() {
	root := os.join_path(os.vtmp_dir(), 'v_hosted_bare_hooks_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'main.v')
	os.write_file(src, 'fn main() {\n\teprintln("hosted")\n}\n') or { panic(err) }
	c_file := os.join_path(root, 'main.c')
	res := os.exec([bare_hook_vexe, '-o', c_file, '${src}'])
	assert res.exit_code == 0, res.output
	c_source := os.read_file(c_file) or { panic(err) }
	assert !c_source.contains('bare_eprint')
}

fn test_syscalls_uses_target_write_without_exporting_standalone_allocators() ! {
	root := os.join_path(os.vtmp_dir(), 'syscalls_target_hooks_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, "fn say(s string) { eprintln(s) }\nfn main() { say('hello') }")!
	targets := ['freebsd', 'netbsd', 'dragonfly', 'solaris', 'macos']
	for batch in arrays.chunk(targets, 3) {
		outputs := batch.map(os.join_path(root, it + '.c'))
		mut jobs := []thread os.Result{}
		for i, target in batch {
			jobs << spawn os.exec([bare_hook_vexe, '-syscalls', '-gc', 'none', '-os', target, '-arch',
				'amd64', '-o', outputs[i], src])
		}
		for i, result in jobs.wait() {
			target := batch[i]
			assert result.exit_code == 0, result.output
			source := os.read_file(outputs[i])!
			if target == 'macos' {
				// Darwin uses the hosted stderr path with libSystem startup.
				assert source.contains('_writeln_to_fd(2, s)'), target
			} else {
				assert source.contains('bf_write(2, buffer'), target
			}
			assert !source.contains('sys_write(2, buffer'), target
			assert !source.contains('init_global_allocator();'), target
			assert !source.contains('.globl _start'), target
		}
	}
}

fn test_freebsd_syscalls_links_with_system_startup_and_allocator() ! {
	$if freebsd && (amd64 || arm64) {
		root := os.join_path(os.vtmp_dir(), 'freebsd_syscalls_startup_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		src := os.join_path(root, 'main.c.v')
		os.write_file(src, "module main

#include <stdlib.h>

fn C.posix_memalign(&voidptr, uint, uint) i32

fn main() {
	mut block := voidptr(0)
	if C.posix_memalign(&block, 64, 129) != 0 || block == unsafe { nil } || uint(block) % 64 != 0 {
		exit(1)
	}
	unsafe { C.free(block) }
	println('aligned allocation ok')
}
")!
		for mode in ['-syscalls', '-bare'] {
			exe := os.join_path(root, 'probe')
			result := os.exec([bare_hook_vexe, '-no-retry-compilation', '-cc', 'cc', '-gc', 'none',
				mode, '-o', exe, src])
			assert result.exit_code == 0, result.output
			run := os.exec([exe])
			assert run.exit_code == 0 && run.output.trim_space() == 'aligned allocation ok', run.output
		}
	}
}
