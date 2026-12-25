module main

import os
import v.cmdexec

// wasm32 can not execute machine code written at run time, so closures there are
// trampolines from pools the C backend emits per function type (vlang/v#33306).

const closure_wasm_probe = "import builtin.closure

struct Counter {
mut:
	n int
}

fn (mut c Counter) add(k int) int {
	c.n += k
	return c.n
}

struct Acc {
mut:
	total int
	round int
}

fn apply(f fn (int) int, v int) int {
	return f(v)
}

fn make_adder(y int) fn (int) int {
	return fn [y] (a int) int {
		return a + y
	}
}

fn main() {
	x := 1
	f := fn [x] () int {
		return x
	}
	println(f())
	println(apply(make_adder(10), 5))
	mut c := &Counter{}
	apply(c.add, 2)
	println(apply(c.add, 3))
	s := 'ab'
	g := fn [s] (n int) string {
		return s.repeat(n)
	}
	println(g(2))
	// Freed closures give their trampolines back: far more closures than the pool
	// holds are created, eight at a time.
	mut lifetime := closure.new_lifetime()
	mut acc := &Acc{}
	work := fn [mut acc] () {
		for i in 0 .. 8 {
			acc.total += make_adder(acc.round)(i)
		}
	}
	for acc.round < 100 {
		lifetime.frame(work) or { panic(err) }
		lifetime.reclaim_all() or { panic(err) }
		acc.round++
	}
	println(acc.total)
}
"

fn closure_wasm_build_c(root string, extra []string) string {
	source := os.join_path(root, 'probe.v')
	os.write_file(source, closure_wasm_probe) or { panic(err) }
	c_file := os.join_path(root, 'probe.c')
	mut args := ['-os', 'wasm32_emscripten', '-gc', 'none']
	args << extra
	args << ['-o', c_file, source]
	res := cmdexec.run(@VEXE, args)
	assert res.exit_code == 0, res.output
	return os.read_file(c_file) or { panic(err) }
}

fn closure_wasm_tmp_dir(name string) string {
	root := os.join_path(os.vtmp_dir(), 'cgen_closure_wasm_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	return root
}

fn test_wasm32_closures_are_created_from_trampoline_pools() {
	root := closure_wasm_tmp_dir('pools')
	defer {
		os.rmdir_all(root) or {}
	}
	c_code := closure_wasm_build_c(root, [])
	// Closure literals and the method value all come from pools; nothing creates a
	// machine-code thunk.
	assert c_code.count('closure__closure_create_in_pool(&_v_cpool_') >= 4
	assert !c_code.contains('closure__closure_create_with_data((void*)')
	assert !c_code.contains('closure__closure_create_with_data_and_drop((void*)')
	assert c_code.contains('_slots[256];')
	assert c_code.contains('_Thread_local void* closure__g_closure_wasm_data;')
	// `fn (int) int` is used by the literal and by the method value: one pool.
	assert c_code.count('.signature = "i32 (i32)"') == 1
}

fn test_wasm32_recursive_closure_reads_slot_under_lock() ! {
	root := closure_wasm_tmp_dir('recursive')
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(@VMODROOT, 'vlib', 'v', 'tests', 'fns', 'recursive_closure_assignment_test.v')
	c_file := os.join_path(root, 'recursive.c')
	res := cmdexec.run(@VEXE, ['-os', 'wasm32_emscripten', '-gc', 'none', '-o', c_file, source])
	assert res.exit_code == 0, res.output
	code := os.read_file(c_file)!
	// Inspect the body only, excluding the declaration and the call at the assignment.
	mut found := false
	for part in code.split('closure__closure_data(')[1..] {
		body := part.all_before('\n}')
		if !body.all_before('\n').contains('{') {
			continue
		}
		lock_pos := body.index('closure__closure_mtx_lock_platform(') or { continue }
		read := body.index('closure__closure_slot_data(') or { continue }
		unlock_pos := body.index('closure__closure_mtx_unlock_platform(') or { continue }
		assert lock_pos < read && read < unlock_pos, body
		found = true
	}
	assert found
}

fn test_wasm32_closure_pool_size_can_be_set() {
	root := closure_wasm_tmp_dir('size')
	defer {
		os.rmdir_all(root) or {}
	}
	c_code := closure_wasm_build_c(root, ['-d', 'closure_pool_size=8'])
	assert c_code.contains('_slots[8];')
	assert !c_code.contains('_slots[256];')
}

// The program runs only where emscripten and node are installed.
fn test_wasm32_closures_run_under_emscripten() {
	emcc := os.find_abs_path_of_executable('emcc') or {
		eprintln('skipping: emcc not found')
		return
	}
	node := os.find_abs_path_of_executable('node') or {
		eprintln('skipping: node not found')
		return
	}
	root := closure_wasm_tmp_dir('run')
	defer {
		os.rmdir_all(root) or {}
	}
	closure_wasm_build_c(root, ['-d', 'closure_pool_size=8'])
	stub := os.join_path(root, 'stub.c')
	os.write_file(stub, 'void v_install_segfault_handler(void* fallback, void* main_argv) {}\nvoid v_segfault_set_printing_backtrace(int active) {}\n') or {
		panic(err)
	}
	js := os.join_path(root, 'probe.js')
	vroot := os.dir(@VEXE)
	// `-sGLOBAL_BASE=65536` keeps static data and the stack above the low addresses that
	// builtin's memory wrappers treat as nil on wasm32 (vlang/v#33307); the closure
	// runtime's maps need it until that is fixed.
	build := cmdexec.run(emcc, ['-sALLOW_MEMORY_GROWTH', '-sGLOBAL_BASE=65536', '-I' +
		os.join_path(vroot, 'thirdparty', 'stdatomic', 'nix'), os.join_path(root, 'probe.c'), stub,
		'-o', js])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(node, [js])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['1', '15', '5', 'abab', '42400']
}
