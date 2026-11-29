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
	mut a := &Arg{}
	ok := p.run([workers.Task{
		run: task
		arg: a
	}, workers.Task{
		run: task
		arg: a
	}])
	p.close()
	println('pool ran ok=\${ok} value=\${a.value}')
}
"

// `v.workers` starts its threads in the static inline `v3_pthread_create` of
// vlib/v/pthread_helper.h, which FastC includes into its C output, and joins them
// through the Boehm GC's redirected `pthread_join`. The GC redirects must come before
// the source includes, or the header starts threads the collector never registered,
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
	// Every redirect precedes the source includes, so a header's own calls to these
	// names reach the collector too, as under the C backend, which writes the same
	// redirects before its source includes.
	for name in ['pthread_create', 'pthread_join', 'pthread_detach', 'pthread_sigmask', 'pthread_exit',
		'dlopen', 'pthread_cancel'] {
		redirect := c_source.index('#define ${name} v_gc_${name}') or { -1 }
		assert redirect >= 0, 'no ${name} redirect in the FastC output'
		assert redirect < helper, 'the ${name} redirect follows vlib/v/pthread_helper.h'
	}
}
