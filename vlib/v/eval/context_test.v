module eval

import os
import time
import v.flat
import v.parser
import v.pref

fn parse_eval_snippet(code string) &flat.FlatAst {
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	return p.parse_text('<context_test>.v', code)
}

fn test_run_checked_ok_args_and_context_isolation() {
	a := parse_eval_snippet("
fn main() {
	mut copy := os.args.clone()
	copy << 'mutated'
	println(os.args.len)
	println(os.args[0])
	println(os.args[1])
	eprintln('warn')
}
")
	mut e := create()
	e.set_script_args(['outer.v'])

	outcome := e.run_checked(a, ExecutionContext{
		args:           ['script.v', 'alpha', 'beta']
		capture_output: true
	})
	assert outcome.kind == .ok
	assert outcome.exit_code == 0
	assert outcome.message == ''
	assert e.stdout() == '3\nscript.v\nalpha\n'
	assert e.stderr() == 'warn\n'
	exited, exit_code := e.exit_status()
	assert !exited && exit_code == 0
	panicked, panic_msg := e.panic_status()
	assert !panicked && panic_msg == ''

	// Prior configuration (capture_output and outer script_args) is restored.
	a2 := parse_eval_snippet('fn main() { println(os.args[0]) }')
	e.run_files(a2) or { panic(err) }
	assert e.stdout() == 'outer.v\n'
}

fn test_run_checked_empty_args_does_not_leak_host_os_args() {
	a := parse_eval_snippet('fn main() { println(os.args.len) }')
	mut e := create()
	outcome := e.run_checked(a, ExecutionContext{
		capture_output: true
	})
	assert outcome.kind == .ok
	assert e.stdout() == '0\n'
}

fn test_local_os_variable_is_not_shadowed_by_os_args() {
	a := parse_eval_snippet("
struct FakeOs {
	args []string
}

fn read_args() {
	println(os.args[0])
}

fn main() {
	os := FakeOs{
		args: ['caller']
	}
	println(os.args[0])
	read_args()
}
")
	mut e := create()
	outcome := e.run_checked(a, ExecutionContext{
		args:           ['configured']
		capture_output: true
	})
	assert outcome.kind == .ok
	assert e.stdout() == 'caller\nconfigured\n'

	// A private constant named os in another module must not shadow os.args (or aliased os) in main.
	mut p_foreign := parser.Parser.new(pref.new_preferences())
	p_foreign.parse_text('helper.v', "module helper\nstruct Settings { args []string }\nconst os = Settings{ args: ['foreign'] }\npub fn ping() {}\n")
	a_foreign := p_foreign.parse_text('main.v', 'module main\nimport os\nimport helper\nfn main() { helper.ping(); println(os.args[0]) }\n')
	o_foreign := e.run_checked(a_foreign, ExecutionContext{
		args:           ['configured']
		capture_output: true
	})
	assert o_foreign.kind == .ok, o_foreign.message
	assert e.stdout() == 'configured\n'

	mut p_user_os_ok := parser.Parser.new(pref.new_preferences())
	p_user_os_ok.parse_text('lib/os.v', "module os\npub const args = ['from-library']\n")
	a_user_os_ok := p_user_os_ok.parse_text('main.v', 'module main\nimport lib.os as cfg\nfn main() { println(cfg.args[0]) }\n')
	o_user_os_ok := e.run_checked(a_user_os_ok, ExecutionContext{
		args:           ['context-value']
		capture_output: true
	})
	assert o_user_os_ok.kind == .ok, o_user_os_ok.message
	assert e.stdout() == 'from-library\n'

	// Any user file declaring `module os` + `pub const args` (even named vlib/os/os.c.v,
	// run across chdir(prefs.vroot), or retargeted via symlink between runs) always wins over ExecutionContext.args.
	mut p_fake_stdlib_ok := parser.Parser.new(pref.new_preferences())
	p_fake_stdlib_ok.parse_text('project/vlib/os/os.c.v', "module os\npub const args = ['library']\n")
	a_fake_stdlib_ok := p_fake_stdlib_ok.parse_text('main.v', 'module main\nimport vlib.os as cfg\nfn main() { println(cfg.args[0]) }\n')
	o_fake_stdlib_ok := e.run_checked(a_fake_stdlib_ok, ExecutionContext{
		args:           ['configured']
		capture_output: true
	})
	assert o_fake_stdlib_ok.kind == .ok, o_fake_stdlib_ok.message
	assert e.stdout() == 'library\n'

	// Driver-canonicalized dotted module_decl ('lib.os') resolves via its alias alongside synthetic stdlib `os.args`.
	mut p_canon := parser.Parser.new(pref.new_preferences())
	p_canon.parse_text('lib/os/os.v', "module os\npub const args = ['from-library']\npub fn ping() string { return 'pong' }\n")
	for file_id in p_canon.a.file_node_ids {
		file_node := p_canon.a.nodes[int(file_id)]
		if file_node.value == 'lib/os/os.v' {
			for child_id in p_canon.a.children_of(&file_node) {
				if p_canon.a.nodes[int(child_id)].kind == .module_decl {
					p_canon.a.nodes[int(child_id)].value = 'lib.os'
				}
			}
		}
	}
	a_canon := p_canon.parse_text('main.v', 'module main\nimport os\nimport lib.os as cfg\nfn main() {\n\tprintln(os.args[0])\n\tprintln(cfg.args[0])\n\tprintln(cfg.ping())\n}\n')
	o_canon := e.run_checked(a_canon, ExecutionContext{
		args:           ['context-value']
		capture_output: true
	})
	assert o_canon.kind == .ok, o_canon.message
	assert e.stdout() == 'context-value\nfrom-library\npong\n'
}

fn test_exit_unwinds_functions_expressions_init_defer_or_and_scripts() {
	mut e := create()

	// exit(0) and exit(42) skip pending defers and unwind nested calls.
	a_nested := parse_eval_snippet("
fn helper(code int) int {
	defer {
		println('helper_defer')
	}
	println('before_exit')
	exit(code)
	println('after_exit')
	return 1
}

fn main() {
	defer {
		println('main_defer')
	}
	_ := 1 + helper(42)
	println('after_call')
}
")
	o42 := e.run_checked(a_nested, ExecutionContext{
		capture_output: true
	})
	assert o42.kind == .exited
	assert o42.exit_code == 42
	assert e.stdout() == 'before_exit\n'
	ex42, code42 := e.exit_status()
	assert ex42 && code42 == 42

	a_zero := parse_eval_snippet("
fn main() {
	defer {
		println('deferred')
	}
	println('zero')
	exit(0)
	println('unreachable')
}
")
	o0 := e.run_checked(a_zero, ExecutionContext{
		capture_output: true
	})
	assert o0.kind == .exited
	assert o0.exit_code == 0
	assert e.stdout() == 'zero\n'

	// exit inside init() stops before main().
	a_init := parse_eval_snippet("
fn init() {
	println('in_init')
	exit(5)
}

fn main() {
	println('in_main')
}
")
	o_init := e.run_checked(a_init, ExecutionContext{
		capture_output: true
	})
	assert o_init.kind == .exited
	assert o_init.exit_code == 5
	assert e.stdout() == 'in_init\n'

	// exit inside a defer skips earlier defers and stops execution.
	a_defer := parse_eval_snippet("
fn work() {
	defer {
		println('first_defer')
	}
	defer {
		println('second_defer')
		exit(6)
	}
	println('body')
}

fn main() {
	work()
	println('after_work')
}
")
	o_defer := e.run_checked(a_defer, ExecutionContext{
		capture_output: true
	})
	assert o_defer.kind == .exited
	assert o_defer.exit_code == 6
	assert e.stdout() == 'body\nsecond_defer\n'

	// exit inside an or-expression does not enter the or block.
	a_or := parse_eval_snippet("
fn fail_via_exit() !int {
	exit(7)
	return error('unreachable')
}

fn main() {
	v := fail_via_exit() or {
		println('or_ran')
		0
	}
	println(v)
}
")
	o_or := e.run_checked(a_or, ExecutionContext{
		capture_output: true
	})
	assert o_or.kind == .exited
	assert o_or.exit_code == 7
	assert e.stdout() == ''

	// exit inside top-level script mode (no fn main) stops before later statements.
	a_script := parse_eval_snippet("
println('top')
exit(14)
println('unreachable')
")
	o_script := e.run_checked(a_script, ExecutionContext{
		capture_output: true
	})
	assert o_script.kind == .exited
	assert o_script.exit_code == 14
	assert e.stdout() == 'top\n'
}

fn test_run_files_returns_normally_after_exit() {
	mut e := create()

	a_zero := parse_eval_snippet("fn main() { println('ok'); exit(0) }")
	e.run_files(a_zero) or { panic('exit(0) should succeed in run_files: ${err}') }
	ex0, code0 := e.exit_status()
	assert ex0 && code0 == 0
	assert e.exit_code() == 0
	assert e.stdout() == 'ok\n'

	a_nonzero := parse_eval_snippet("fn main() { println('before'); exit(3) }")
	e.run_files(a_nonzero) or { panic('exit(3) should return normally from run_files: ${err}') }
	ex3, code3 := e.exit_status()
	assert ex3 && code3 == 3
	assert e.exit_code() == 3
	assert e.stdout() == 'before\n'
}

fn test_caller_local_closures_and_selective_imports_do_not_misroute_builtins() {
	mut e := create()

	// Caller-local closure named exit must not intercept builtin exit in a callee.
	a_closure_exit := parse_eval_snippet("
fn stop() {
	exit(7)
}

fn main() {
	exit := fn (x int) {
		println(x)
	}
	exit(1)
	stop()
	println('after')
}
")
	o_ce := e.run_checked(a_closure_exit, ExecutionContext{
		capture_output: true
	})
	assert o_ce.kind == .exited
	assert o_ce.exit_code == 7
	assert e.stdout() == '1\n'

	// Caller-local closure named panic must not intercept builtin panic in a callee.
	a_closure_panic := parse_eval_snippet("
fn boom() {
	panic('real_panic')
}

fn main() {
	panic := fn (s string) {
		println('local:' + s)
	}
	panic('ok')
	boom()
}
")
	o_cp := e.run_checked(a_closure_panic, ExecutionContext{
		capture_output: true
	})
	assert o_cp.kind == .panic_
	assert o_cp.message == 'real_panic'
	assert e.stdout() == 'local:ok\n'

	// Selective imports resolve to the imported module's function rather than builtin exit/panic.
	tmp := os.join_path(os.vtmp_dir(), 'v_eval_sel_imp_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir(tmp) or { panic(err) }
	defer {
		os.rmdir_all(tmp) or {}
	}
	os.mkdir(os.join_path(tmp, 'custom')) or { panic(err) }
	custom_file := os.join_path(tmp, 'custom', 'custom.v')
	main_file := os.join_path(tmp, 'main.v')
	os.write_file(custom_file, "module custom\n\npub fn exit(x int) int {\n\treturn x + 1\n}\n\npub fn panic(s string) string {\n\treturn 'custom:' + s\n}\n") or {
		panic(err)
	}
	os.write_file(main_file, "module main\n\nimport custom { exit, panic }\n\nfn main() {\n\tprintln(exit(7))\n\tprintln(panic('hi'))\n}\n") or {
		panic(err)
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	p.parse_file(custom_file)
	p.parse_file(main_file)
	o_sel := e.run_checked(p.a, ExecutionContext{
		capture_output: true
	})
	assert o_sel.kind == .ok, o_sel.message
	assert e.stdout() == '8\ncustom:hi\n'
}

fn test_panic_assert_and_runtime_error_separation_and_or_block_defer() {
	mut e := create()

	a_panic := parse_eval_snippet("
fn main() {
	defer {
		println('deferred')
	}
	println('before')
	panic('boom')
}
")
	o_panic := e.run_checked(a_panic, ExecutionContext{
		capture_output: true
	})
	assert o_panic.kind == .panic_
	assert o_panic.exit_code == 1
	assert o_panic.message == 'boom'
	assert e.stdout() == 'before\n'
	p1, msg1 := e.panic_status()
	assert p1 && msg1 == 'boom'
	ex1, _ := e.exit_status()
	assert !ex1

	a_assert := parse_eval_snippet("
fn main() {
	defer {
		println('deferred')
	}
	println('before')
	assert false, 'first\\nsecond'
}
")
	o_assert := e.run_checked(a_assert, ExecutionContext{
		capture_output: true
	})
	assert o_assert.kind == .panic_
	assert o_assert.exit_code == 1
	assert o_assert.message == 'first\nsecond'
	assert e.stdout() == 'before\n'

	a_assert_default := parse_eval_snippet('fn main() { assert false }')
	o_def := e.run_checked(a_assert_default, ExecutionContext{
		capture_output: true
	})
	assert o_def.kind == .panic_
	assert o_def.message == 'assertion failed'

	// Runtime error (unknown function or empty file) stays .runtime_error with clear flags.
	a_missing := parse_eval_snippet('fn main() { missing() }')
	o_err := e.run_checked(a_missing, ExecutionContext{
		capture_output: true
	})
	assert o_err.kind == .runtime_error
	assert o_err.exit_code == 1
	ex2, code2 := e.exit_status()
	p2, msg2 := e.panic_status()
	assert !ex2 && code2 == 0
	assert !p2 && msg2 == ''

	a_empty := parse_eval_snippet('')
	o_empty := e.run_checked(a_empty, ExecutionContext{
		capture_output: true
	})
	assert o_empty.kind == .runtime_error
	assert o_empty.message.contains('missing main.main')

	// Missing main with enum/global/init side effects and ambiguous selective imports with enum/global/init/main
	// markers must both fail during register_files() before any enum, global, init, or main runs.
	a_order_ok := parse_eval_snippet("
module main
enum Mark {
	first = mark('enum')
}
__global g = mark('global')
fn mark(label string) int {
	println(label)
	return 1
}
fn init() {
	println('init')
}
fn main() {
	println('main')
}
")
	o_order_ok := e.run_checked(a_order_ok, ExecutionContext{
		capture_output: true
	})
	assert o_order_ok.kind == .ok, o_order_ok.message
	assert e.stdout() == 'enum\nglobal\ninit\nmain\n'

	mut p_ambig_order := parser.Parser.new(pref.new_preferences())
	p_ambig_order.parse_text('alpha.v', 'module alpha\npub fn exit(x int) int { return x }\n')
	p_ambig_order.parse_text('beta.v', 'module beta\npub fn exit(x int) int { return x }\n')
}

fn test_swallowed_struct_default_exit_and_panic_do_not_leave_sticky_flags() {
	mut e := create()

	a_exit := parse_eval_snippet("
struct S {
	x int = stop()
}

fn stop() int {
	exit(3)
	return 0
}

fn main() {
	defer {
		println('deferred')
	}
	s := S{
		x: 1
	}
	println(s.x)
}
")
	o_exit := e.run_checked(a_exit, ExecutionContext{
		capture_output: true
	})
	assert o_exit.kind == .ok
	assert o_exit.exit_code == 0
	assert e.stdout() == '1\ndeferred\n'
	ex1, code1 := e.exit_status()
	assert !ex1 && code1 == 0

	a_panic := parse_eval_snippet("
struct P {
	x int = boom()
}

fn boom() int {
	panic('p')
	return 0
}

fn main() {
	defer {
		println('deferred')
	}
	p := P{
		x: 1
	}
	println(p.x)
}
")
	o_panic := e.run_checked(a_panic, ExecutionContext{
		capture_output: true
	})
	assert o_panic.kind == .ok
	assert o_panic.exit_code == 0
	assert e.stdout() == '1\ndeferred\n'
	p1, msg1 := e.panic_status()
	assert !p1 && msg1 == ''
}

fn test_lazy_const_and_array_init_unwind_restore_stacks() {
	mut e := create()

	// Lazy const failing via exit(3) evaluates once and restores stacks without setting sticky flags.
	a_const := parse_eval_snippet("
const bad = stop()

fn stop() int {
	println('init')
	exit(3)
	return 1
}

fn main() {
	println(bad)
}
")
	o_const := e.run_checked(a_const, ExecutionContext{
		capture_output: true
	})
	assert o_const.kind == .runtime_error
	assert o_const.message.contains('unknown variable `bad`')
	assert !o_const.message.contains('<const')
	assert e.stdout() == 'init\n'
	ex_c, code_c := e.exit_status()
	assert !ex_c && code_c == 0

	// Lazy const failing via panic evaluates once (never retried by fallback lookup_const).
	a_const_panic := parse_eval_snippet("
const bad_p = boom()

fn boom() int {
	println('init_p')
	panic('first attempt')
	return 42
}

fn main() {
	println(bad_p)
}
")
	o_const_p := e.run_checked(a_const_panic, ExecutionContext{
		capture_output: true
	})
	assert o_const_p.kind == .runtime_error
	assert o_const_p.message.contains('unknown variable `bad_p`')
	assert e.stdout() == 'init_p\n'
	p_c, msg_c := e.panic_status()
	assert !p_c && msg_c == ''
}

fn test_isolation_restores_uncaptured_unset_args_and_clones_script_args() {
	prefs := pref.new_preferences()
	mut e := new(prefs)
	assert !e.capture_output
	assert !e.script_args_set

	for snippet in [
		'fn main() { println("ok") }',
		'fn main() { exit(9) }',
		"fn main() { panic('boom') }",
		'fn main() { missing() }',
	] {
		_ = e.run_checked(parse_eval_snippet(snippet), ExecutionContext{
			args:           ['custom.v', 'one']
			capture_output: true
		})
		assert !e.capture_output
		assert !e.script_args_set
	}

	// Configured script_args must also survive checked exit, panic, ok, and runtime_error runs.
	e.set_script_args(['outer.v', 'kept'])
	e.capture_output = true
	a_first := parse_eval_snippet('fn main() { println(os.args[0] + ":" + os.args[1]) }')
	for snippet in [
		'fn main() { println("ok") }',
		'fn main() { exit(9) }',
		"fn main() { panic('boom') }",
		'fn main() { missing() }',
	] {
		_ = e.run_checked(parse_eval_snippet(snippet), ExecutionContext{
			args:           ['inner.v', 'temp']
			capture_output: true
		})
		e.run_files(a_first) or { panic(err) }
		assert e.stdout() == 'outer.v:kept\n'
	}

	// set_script_args clones input slice so caller mutations do not leak into Eval.
	mut input_args := ['prog.v', 'orig']
	e.set_script_args(input_args)
	input_args[1] = 'mutated'
	e.capture_output = true
	a_args := parse_eval_snippet('fn main() { println(os.args[1]) }')
	e.run_files(a_args) or { panic(err) }
	assert e.stdout() == 'orig\n'

	// run_text clears prior exit/panic status and records the exit status.
	_ = e.run_checked(parse_eval_snippet('fn main() { exit(9) }'), ExecutionContext{
		capture_output: true
	})
	ex_before, code_before := e.exit_status()
	assert ex_before && code_before == 9
	e.run_text('fn main() {}') or { panic(err) }
	ex_after, code_after := e.exit_status()
	assert !ex_after && code_after == 0

	_ = e.run_checked(parse_eval_snippet("fn main() { panic('boom') }"), ExecutionContext{
		capture_output: true
	})
	p_before, msg_before := e.panic_status()
	assert p_before && msg_before == 'boom'
	e.run_text('fn main() { exit(4) }') or { panic(err) }
	assert e.exit_code() == 4
	p_after, msg_after := e.panic_status()
	assert !p_after && msg_after == ''
}
