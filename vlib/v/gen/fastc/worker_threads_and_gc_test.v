import os
import time
import v.cmdexec

const native_flags_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_fastc_prealloc_arena_is_separate_for_worker_threads() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_native_tls_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), r'module main
fn arena_root() uint {
	values := []int{len: 64}
	assert values.len == 64
	return uint(g_memory_block)
}

fn main() {
	main_root := arena_root()
	first := spawn arena_root()
	second := spawn arena_root()
	assert main_root != 0
	first_root := first.wait()
	second_root := second.wait()
	assert first_root != 0 && first_root != main_root
	assert second_root != 0 && second_root != main_root
	println("separate arenas")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-prealloc',
		'-o', program, root], '', native_flags_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'separate arenas', run.output
}

fn test_fastc_backtrace_symbols_accept_erased_frames() {
	$if !macos && !(linux && glibc) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_backtrace_headers_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.c.v'), r'module main
fn main() {
	mut frames := [8]voidptr{}
	count := C.backtrace(&frames[0], 8)
	assert count > 0
	symbols := C.backtrace_symbols(voidptr(&frames[0]), count)
	assert symbols != unsafe { nil }
	C.free(symbols)
	println("backtrace preserved")
}
') or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-gc', 'none',
		'-no-prealloc', '-nocache', '-o', program, root], '', native_flags_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'backtrace preserved'
}

// `v.workers` holds a `C.pthread_t` by value. With the real builtin, the Boehm GC
// bindings declare `C.pthread_t` too; every declaration must say `@[typedef]`, or
// FastC spells the field `struct pthread_t` and the C compiler refuses the
// incomplete type. The program starts no pool, so it checks the declarations only.
// The outer VFLAGS are cleared and the Boehm GC is named: `-cc gcc` stops FastC,
// and `-gc none` leaves out the file the test is about.
fn test_fastc_real_builtin_builds_a_program_that_imports_v_workers() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_pthread_typedef_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import v.workers\n\nfn main() {\n\tworkers.limit_pool_size(2)\n\tprintln('pool limit set')\n}\n") or {
		panic(err)
	}
	program := os.join_path(root, 'main')
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-gc', 'boehm', '-nocache', '-o', program, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'pool limit set\n', run.output
}

const workers_pool_gc_source = "import v.workers

struct Arg {
mut:
	value int
}

fn task(arg voidptr) voidptr {
	mut a := unsafe { &Arg(arg) }
	a.value++
	return unsafe { nil }
}

fn main() {
	mut p := workers.new(2)
	mut first := &Arg{}
	mut second := &Arg{}
	ok := p.run([workers.Task{
		run: task
		arg: first
	}, workers.Task{
		run: task
		arg: second
	}])
	p.close()
	println('pool ran ok=\${ok} first=\${first.value} second=\${second.value}')
}
"

// `v.workers` starts its threads in the static inline `v3_pthread_create` of
// vlib/v/pthread_helper.h, which FastC includes into its C output, and joins them
// through the Boehm GC's redirected `pthread_join`. The GC redirects must come before
// that header's include, or the header starts threads the collector never registered,
// and joining them through `GC_pthread_join` fails (signal 11 on macOS, exit 255 on
// Linux arm64). The test checks the order of every redirect in the generated C; the
// next test builds and runs the program. The outer VFLAGS are cleared and the Boehm GC
// is named: `-gc none` has no redirects at all.
fn test_fastc_gc_thread_redirects_precede_the_pthread_helper_header() {
	$if !macos && !linux {
		return
	}
	c_source := fastc_shared_boehm_header_c()
	helper := c_source.index('vlib/v/pthread_helper.h"') or { -1 }
	assert helper >= 0, 'the FastC output does not include vlib/v/pthread_helper.h'
	// Every redirect precedes the include, so a header's own calls to these names reach
	// the collector too, as under the C backend, which writes the same redirects before
	// its `#include` headers.
	for name in ['pthread_create', 'pthread_join', 'pthread_detach', 'pthread_sigmask', 'pthread_exit',
		'dlopen', 'pthread_cancel'] {
		redirect := c_source.index('#define ${name} v_gc_${name}') or { -1 }
		assert redirect >= 0, 'no ${name} redirect in the FastC output'
		assert redirect < helper, 'the ${name} redirect follows vlib/v/pthread_helper.h'
	}
}

// The pool program builds only when every `C.pthread_t` declaration says `@[typedef]`
// (`field 'id' has incomplete type` otherwise). With the GC redirects after
// vlib/v/pthread_helper.h it crashes, as the test above describes;
// that test, not this one, fails when the redirects are missing.
// Each task has its own counter, so the output does not depend on how the two run.
fn test_fastc_runs_a_workers_pool_with_the_boehm_gc() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_workers_pool_run_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, workers_pool_gc_source) or { panic(err) }
	assert fastc_preinclude_build(root, source, 'boehm', true) == 'pool ran ok=true first=1 second=1'
}

// The C backend writes `#preinclude` headers at the top of its output, before its GC
// redirects, and the other source includes after them. FastC writes a top-level preinclude
// after its preamble, so it comes before the redirects and before the other source
// includes, even one written earlier in the V file. One inside a C conditional, or of an
// Objective-C file, keeps its place.
fn test_fastc_preinclude_headers_precede_the_gc_thread_redirects() {
	$if !macos && !linux {
		return
	}
	for gc in ['boehm', 'none'] {
		c_source := if gc == 'boehm' {
			fastc_shared_boehm_header_c()
		} else {
			fastc_no_gc_preinclude_c()
		}
		pre := c_source.index('early_pre.h"') or { -1 }
		inc := c_source.index('plain_inc.h"') or { -1 }
		assert pre >= 0, 'no early_pre.h include in the -gc ${gc} output'
		assert inc >= 0, 'no plain_inc.h include in the -gc ${gc} output'
		assert pre < inc, 'the #preinclude header follows the #include header with -gc ${gc}'
		assert c_source.count('early_pre.h"') == 1, 'the #preinclude header is included twice with -gc ${gc}'
		redirect := c_source.index('#define pthread_create v_gc_pthread_create') or { -1 }
		if gc == 'none' {
			assert redirect == -1, 'a GC redirect in the -gc none output'
			continue
		}
		assert redirect >= 0, 'no pthread_create redirect in the -gc ${gc} output'
		assert pre < redirect, 'the #preinclude header follows the GC redirects'
		assert redirect < inc, 'the #include header precedes the GC redirects'
		cond := c_source.index('cond_pre.h"') or { -1 }
		assert cond > redirect, 'the conditional #preinclude moved before the GC redirects'
		cond_block := c_source[..cond].last_index('#ifdef V_PREINCLUDE_PROBE') or { -1 }
		assert cond_block > redirect, 'the conditional #preinclude left its #ifdef block'
		$if macos {
			objc := c_source.index('native_pre.m"') or { -1 }
			assert objc > redirect, 'the Objective-C #preinclude moved before the GC redirects'
		}
	}
}

// fastc_preinclude_build generates the C of `source` (or builds and runs it when `run` is set)
// with FastC, the outer VFLAGS cleared, and returns the C text or the program's output.
fn fastc_preinclude_build(root string, source string, gc string, run bool) string {
	out := os.join_path(root, if run { 'prog_${gc}' } else { 'prog_${gc}.c' })
	built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-gc', gc, '-nocache', '-o', out, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert built.exit_code == 0, built.output
	if !run {
		return os.read_file(out) or { panic(err) }
	}
	ran := cmdexec.run_in_merged(out, [], root)
	assert ran.exit_code == 0, ran.output
	return ran.output.trim_space()
}

// A `#preinclude` reaches the output with no mark on its line, in source order, also from a
// module the program imports and after a closed C conditional; FastC hands the lines over in a
// list of their own, not by a mark that other readers of `#include` lines would see.
fn test_fastc_preincludes_keep_their_order_and_carry_no_mark() {
	$if !macos && !linux {
		return
	}
	c_source := fastc_shared_boehm_header_c()
	assert !c_source.contains('v:preinclude'), 'a #preinclude line carries a mark in the C output'
	a := c_source.index('a_pre.h"') or { -1 }
	b := c_source.index('b_pre.h"') or { -1 }
	sub := c_source.index('sub_pre.h"') or { -1 }
	inc := c_source.index('order_inc.h"') or { -1 }
	redirect := c_source.index('#define pthread_create v_gc_pthread_create') or { -1 }
	assert a >= 0 && b >= 0 && sub >= 0 && inc >= 0 && redirect >= 0
	assert a < b, 'two #preinclude headers of one file lost their order'
	assert b < redirect, 'a #preinclude after a closed #ifdef block follows the GC redirects'
	assert sub < redirect, 'the #preinclude of an imported module follows the GC redirects'
	assert redirect < inc, 'the #include header precedes the GC redirects'
	$if macos {
		root := os.join_path(fastc_boehm_header_root, 'order_only')
		os.mkdir_all(os.join_path(root, 'sub')) or { panic(err) }
		source := os.join_path(root, 'main.v')
		write_fastc_preinclude_order_source(root, source, 'main')
		assert fastc_preinclude_build(root, source, 'none', true) == '10'
	} $else {
		program := fastc_shared_no_gc_header_program()
		ran := cmdexec.run_in_merged(program, [], os.dir(program))
		assert ran.exit_code == 0, ran.output
		assert ran.output.trim_space() == '3\n10', ran.output
	}
}

// An Objective-C file named by `#preinclude` is compiled apart by the TinyCC bridge, as on base,
// in a C conditional too: its include line is not changed, so the bridge still finds its path.
fn test_fastc_objective_c_preinclude_builds_and_runs() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_preinclude_objc_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'objm.m'), '#import <Foundation/Foundation.h>\nint objm_val(void) { @autoreleasepool { NSString *s = @"abcd"; return (int)[s length]; } }\n') or {
		panic(err)
	}
	for name, directive in {
		'plain.v':       '#preinclude "@DIR/objm.m"'
		'conditional.v': '#ifdef __APPLE__\n#preinclude "@DIR/objm.m"\n#endif'
	} {
		source := os.join_path(root, name)
		os.write_file(source, '#flag -framework Foundation\n${directive}\n\nfn C.objm_val() int\n\nfn main() {\n\tprintln(C.objm_val())\n}\n') or {
			panic(err)
		}
		for gc in ['none', 'boehm'] {
			assert fastc_preinclude_build(root, source, gc, true) == '4', '${name} with -gc ${gc}'
		}
	}
}

// For TinyCC on arm64, FastC writes `#define inline ...` and `#undef inline` around an include
// of thirdparty/stdatomic/nix/atomic.h; a `#preinclude` of it moves with both lines.
fn test_fastc_atomic_preinclude_keeps_its_inline_pair() {
	$if !arm64 || (!macos && !linux) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_preinclude_atomic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, '#preinclude "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"\n\nfn main() {\n\tprintln(\'atomic ok\')\n}\n') or {
		panic(err)
	}
	c_lines := fastc_preinclude_build(root, source, 'none', false).split_into_lines()
	includes := c_lines.filter(it.contains('thirdparty/stdatomic/nix/atomic.h"'))
	assert includes.len == 1, 'the atomic.h include is missing or written twice'
	at := c_lines.index(includes[0])
	assert at > 0 && at + 1 < c_lines.len
	assert c_lines[at - 1] == '#define inline __attribute((weak)) inline'
	assert c_lines[at + 1] == '#undef inline'
	assert fastc_preinclude_build(root, source, 'none', true) == 'atomic ok'
}

// An ordinary include of atomic.h keeps the same two lines around it, in place, and another
// C compiler gets neither.
fn test_fastc_atomic_include_keeps_its_inline_pair_in_place() {
	$if !arm64 || (!macos && !linux) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_include_atomic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, '#include "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"\n\nfn main() {\n\tprintln(\'atomic ok\')\n}\n') or {
		panic(err)
	}
	c_lines := fastc_preinclude_build(root, source, 'none', false).split_into_lines()
	includes := c_lines.filter(it.contains('thirdparty/stdatomic/nix/atomic.h"'))
	assert includes.len == 1, 'the atomic.h include is missing or written twice'
	at := c_lines.index(includes[0])
	assert at > 0 && at + 1 < c_lines.len
	assert c_lines[at - 1] == '#define inline __attribute((weak)) inline'
	assert c_lines[at + 1] == '#undef inline'
	clang_c := os.join_path(root, 'clang.c')
	generated := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-gc', 'none', '-cc', 'clang', '-nocache', '-o', clang_c, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert generated.exit_code == 0, generated.output
	assert !(os.read_file(clang_c) or { panic(err) }).contains('#define inline __attribute((weak)) inline')
}

const fastc_boehm_header_root = os.join_path(os.vtmp_dir(),
	'fastc_boehm_headers_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_boehm_header_root) or {}
}

fn fastc_shared_boehm_header_c() string {
	root := fastc_boehm_header_root
	c_file := os.join_path(root, 'program.c')
	if !os.is_file(c_file) {
		os.mkdir_all(os.join_path(root, 'sub')) or { panic(err) }
		workers_source := 'module main\n' +
			workers_pool_gc_source.replace_once('fn main()', 'fn check_workers_redirects()')
		os.write_file(os.join_path(root, 'pool.v'), workers_source) or { panic(err) }
		write_fastc_gc_preinclude_source(root, os.join_path(root, 'gc_preinclude.v'), 'check_gc_preinclude')
		write_fastc_preinclude_order_source(root, os.join_path(root, 'preinclude_order.v'), 'check_preinclude_order')
		os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() {\n\tcheck_workers_redirects()\n\tcheck_gc_preinclude()\n\tcheck_preinclude_order()\n}\n') or {
			panic(err)
		}
		built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
			'-gc', 'boehm', '-nocache', '-o', c_file, root], root, {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert built.exit_code == 0, built.output
	}
	return os.read_file(c_file) or { panic(err) }
}

fn fastc_no_gc_preinclude_c() string {
	$if macos {
		// Keep C emission separate from the runtime probe that TinyCC links.
		root := os.join_path(fastc_boehm_header_root, 'gc_order_only')
		os.mkdir_all(root) or { panic(err) }
		source := os.join_path(root, 'main.v')
		write_fastc_gc_preinclude_source(root, source, 'main')
		return fastc_preinclude_build(root, source, 'none', false)
	} $else {
		program := fastc_shared_no_gc_header_program()
		return os.read_file(program + '.c') or { panic(err) }
	}
}

fn fastc_shared_no_gc_header_program() string {
	root := os.join_path(fastc_boehm_header_root, 'no_gc')
	program := os.join_path(root, 'program')
	if !os.is_executable(program) {
		os.mkdir_all(os.join_path(root, 'sub')) or { panic(err) }
		write_fastc_gc_preinclude_source(root, os.join_path(root, 'gc_preinclude.v'), 'check_gc_preinclude')
		write_fastc_preinclude_order_source(root, os.join_path(root, 'preinclude_order.v'),
			'check_preinclude_order')
		os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() {\n\tcheck_gc_preinclude()\n\tcheck_preinclude_order()\n}\n') or {
			panic(err)
		}
		built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
			'-gc', 'none', '-nocache', '-keepc', '-o', program, root], root, {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert built.exit_code == 0, built.output
	}
	return program
}

fn write_fastc_gc_preinclude_source(root string, source string, entry string) {
	os.write_file(os.join_path(root, 'early_pre.h'), 'static inline int early_pre(void) { return 1; }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'plain_inc.h'), 'static inline int plain_inc(void) { return 2; }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'cond_pre.h'), 'static inline int cond_pre(void) { return 3; }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native_pre.m'), 'static inline int native_pre(void) { return 4; }\n') or {
		panic(err)
	}
	// A preinclude inside a C conditional, and one of an Objective-C file, keep their place.
	mut native := ''
	$if macos {
		native = '#preinclude "@DIR/native_pre.m"\n'
	}
	os.write_file(source, '#include "@DIR/plain_inc.h"\n#preinclude "@DIR/early_pre.h"\n#ifdef V_PREINCLUDE_PROBE\n#preinclude "@DIR/cond_pre.h"\n#endif\n${native}\nfn C.early_pre() int\nfn C.plain_inc() int\n\nfn ENTRY() {\n\tprintln(C.early_pre() + C.plain_inc())\n}\n'.replace_once('ENTRY', entry)) or {
		panic(err)
	}
}

fn write_fastc_preinclude_order_source(root string, source string, entry string) {
	for name, value in {
		'a_pre.h':     1
		'b_pre.h':     2
		'sub_pre.h':   3
		'order_inc.h': 4
	} {
		fname := name.all_before('.')
		os.write_file(os.join_path(root, if name == 'sub_pre.h' { 'sub/${name}' } else { name }),
			'static inline int ${fname}(void) { return ${value}; }\n') or { panic(err) }
	}
	os.write_file(os.join_path(root, 'sub', 'sub.v'), 'module sub\n\n#preinclude "@DIR/sub_pre.h"\n\nfn C.sub_pre() int\n\npub fn value() int {\n\treturn C.sub_pre()\n}\n') or {
		panic(err)
	}
	os.write_file(source, 'import sub\n\n#include "@DIR/order_inc.h"\n#ifdef V_PREINCLUDE_ORDER_PROBE\n#else\n#endif\n#preinclude "@DIR/a_pre.h"\n#preinclude "@DIR/b_pre.h"\n\nfn C.a_pre() int\nfn C.b_pre() int\nfn C.order_inc() int\n\nfn ENTRY() {\n\tprintln(C.a_pre() + C.b_pre() + C.order_inc() + sub.value())\n}\n'.replace_once('ENTRY', entry)) or {
		panic(err)
	}
}
