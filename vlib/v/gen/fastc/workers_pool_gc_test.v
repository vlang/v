module fastc

import os
import v.cmdexec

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
// Linux arm64). The test checks the order of every redirect in the generated C; it
// does not build the program, which also needs `C.pthread_t` declared as a typedef in
// the GC bindings. The outer VFLAGS are cleared and the Boehm GC is named: `-gc none`
// has no redirects at all.
fn test_fastc_gc_thread_redirects_precede_the_pthread_helper_header() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_workers_pool_gc_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, workers_pool_gc_source) or { panic(err) }
	c_file := os.join_path(root, 'main.c')
	generated := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
		'-gc', 'boehm', '-nocache', '-o', c_file, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert generated.exit_code == 0, generated.output
	c_source := os.read_file(c_file) or { panic(err) }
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

// The C backend writes `#preinclude` headers at the top of its output, before its GC
// redirects, and the other source includes after them. FastC writes the preincludes
// after its preamble, so they come before the redirects and before every other source
// include, even one written earlier in the V file.
fn test_fastc_preinclude_headers_precede_the_gc_thread_redirects() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_preinclude_gc_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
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
	source := os.join_path(root, 'main.v')
	os.write_file(source, '#include "@DIR/plain_inc.h"\n#preinclude "@DIR/early_pre.h"\n#ifdef V_PREINCLUDE_PROBE\n#preinclude "@DIR/cond_pre.h"\n#endif\n${native}\nfn C.early_pre() int\nfn C.plain_inc() int\n\nfn main() {\n\tprintln(C.early_pre() + C.plain_inc())\n}\n') or {
		panic(err)
	}
	for gc in ['boehm', 'none'] {
		c_file := os.join_path(root, 'main_${gc}.c')
		generated := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-d', 'fastc_real_builtin',
			'-gc', gc, '-nocache', '-o', c_file, source], root, {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert generated.exit_code == 0, generated.output
		c_source := os.read_file(c_file) or { panic(err) }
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
