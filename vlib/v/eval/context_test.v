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

	// An enum member named os must not shadow configured os.args or overwrite a real const os.
	a_enum_os := parse_eval_snippet('
enum Source {
	os
}

fn main() {
	println(os.args[0])
	println(Source.os)
}
')
	o_enum_os := e.run_checked(a_enum_os, ExecutionContext{
		args:           ['configured']
		capture_output: true
	})
	assert o_enum_os.kind == .ok, o_enum_os.message
	assert e.stdout() == 'configured\nos\n'

	a_const_and_enum_os := parse_eval_snippet("
struct Settings {
	args []string
}

const os = Settings{
	args: ['local']
}

enum Source {
	os
}

fn main() {
	println(os.args[0])
	println(Source.os)
}
")
	o_const_and_enum_os := e.run_checked(a_const_and_enum_os, ExecutionContext{
		args:           ['configured']
		capture_output: true
	})
	assert o_const_and_enum_os.kind == .ok, o_const_and_enum_os.message
	assert e.stdout() == 'local\nos\n'

	// Self-referencing enum shorthand (.os + 1) must read the enum member rather than same-named const os.
	a_enum_self_ref := parse_eval_snippet('
const os = 10

enum Source {
	os = 2
	next = .os + 1
}

fn main() {
	println(os)
	println(int(Source.next))
}
')
	o_enum_self_ref := e.run_checked(a_enum_self_ref, ExecutionContext{
		args:           ['configured']
		capture_output: true
	})
	assert o_enum_self_ref.kind == .ok, o_enum_self_ref.message
	assert e.stdout() == '10\n3\n'

	// A failing current-module const os initializer must not fall through to ModuleValue('os') and expose context args.
	a_const_os_fail := parse_eval_snippet("
struct Settings {
	args []string
}

const os = stop()

fn stop() Settings {
	println('init')
	panic('bad')
	return Settings{}
}

fn main() {
	println(os.args[0])
}
")
	o_const_os_fail := e.run_checked(a_const_os_fail, ExecutionContext{
		args:           ['context-sentinel']
		capture_output: true
	})
	assert o_const_os_fail.kind == .runtime_error
	assert o_const_os_fail.message.contains('unknown variable `os`')
	assert e.stdout() == 'init\n'
	p_os_fail, msg_os_fail := e.panic_status()
	assert !p_os_fail && msg_os_fail == ''

	// A qualified const alias to a failing constant must fail instead of caching TypeValue('main.source').
	a_const_qual_fail := parse_eval_snippet("
struct Settings {
	args []string
}

const source = stop()
const os = main.source

fn stop() Settings {
	println('init')
	panic('bad')
	return Settings{}
}

fn main() {
	println(os.args[0])
}
")
	o_const_qual_fail := e.run_checked(a_const_qual_fail, ExecutionContext{
		args:           ['configured']
		capture_output: true
	})
	assert o_const_qual_fail.kind == .runtime_error
	assert o_const_qual_fail.message.contains('unknown variable `os`')
	assert e.stdout() == 'init\n'
	p_qual_fail, msg_qual_fail := e.panic_status()
	assert !p_qual_fail && msg_qual_fail == ''

	// A user module named `os` declaring `pub const args` must take precedence over the stdlib os.args adapter
	// both when its initializer succeeds and when it fails (never leaking ExecutionContext.args).
	mut p_user_os_fail := parser.Parser.new(pref.new_preferences())
	p_user_os_fail.parse_text('lib/os.v', "module os\npub const args = stop()\nfn stop() []string { println('init'); panic('bad'); return []string{} }\n")
	a_user_os_fail := p_user_os_fail.parse_text('main.v', 'module main\nimport lib.os as cfg\nconst os = cfg.args\nfn main() { println(os[0]) }\n')
	o_user_os_fail := e.run_checked(a_user_os_fail, ExecutionContext{
		args:           ['context-value']
		capture_output: true
	})
	assert o_user_os_fail.kind == .runtime_error
	assert o_user_os_fail.message.contains('unknown variable `os`')
	assert e.stdout() == 'init\n'
	p_uof, msg_uof := e.panic_status()
	assert !p_uof && msg_uof == ''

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

	mut p_fake_stdlib_fail := parser.Parser.new(pref.new_preferences())
	p_fake_stdlib_fail.parse_text('project/vlib/os/os.c.v', "module os\npub const args = stop()\nfn stop() []string { println('init'); panic('bad'); return []string{} }\n")
	a_fake_stdlib_fail := p_fake_stdlib_fail.parse_text('main.v', 'module main\nimport vlib.os as cfg\nfn main() { println(cfg.args[0]) }\n')
	o_fake_stdlib_fail := e.run_checked(a_fake_stdlib_fail, ExecutionContext{
		args:           ['configured']
		capture_output: true
	})
	assert o_fake_stdlib_fail.kind == .runtime_error
	assert o_fake_stdlib_fail.message.contains('unknown variable `args`')
	assert e.stdout() == 'init\n'

	// Reusing a parsed AST across chdir(prefs.vroot) or a filesystem symlink retarget never overrides declared const args.
	orig_wd := os.getwd()
	rel_tmp := os.join_path(os.vtmp_dir(), 'v_eval_rel_os_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(os.join_path(rel_tmp, 'vlib', 'os')) or { panic(err) }
	defer {
		os.chdir(orig_wd) or {}
		os.rmdir_all(rel_tmp) or {}
	}
	rel_file := os.join_path(rel_tmp, 'vlib', 'os', 'os.c.v')
	os.write_file(rel_file, "module os\npub const args = ['library']\n") or { panic(err) }
	os.chdir(rel_tmp) or { panic(err) }
	mut p_rel := parser.Parser.new(pref.new_preferences())
	p_rel.parse_file('vlib/os/os.c.v')
	a_rel := p_rel.parse_text('main.v', 'module main\nimport vlib.os as cfg\nfn main() { println(cfg.args[0]) }\n')
	for dir in [rel_tmp, e.prefs.vroot] {
		os.chdir(dir) or { panic(err) }
		o_rel := e.run_checked(a_rel, ExecutionContext{
			args:           ['context']
			capture_output: true
		})
		assert o_rel.kind == .ok, o_rel.message
		assert e.stdout() == 'library\n'
	}
	os.chdir(orig_wd) or { panic(err) }

	$if !windows {
		mut p_sym := parser.Parser.new(pref.new_preferences())
		p_sym.parse_file(rel_file)
		a_sym := p_sym.parse_text('main.v', 'module main\nimport os\nfn main() { println(os.args[0]) }\n')
		o_sym1 := e.run_checked(a_sym, ExecutionContext{
			args:           ['configured']
			capture_output: true
		})
		assert o_sym1.kind == .ok, o_sym1.message
		assert e.stdout() == 'library\n'
		os.rm(rel_file) or { panic(err) }
		os.symlink(os.join_path(e.prefs.vroot, 'vlib', 'os', 'os.c.v'), rel_file) or { panic(err) }
		o_sym2 := e.run_checked(a_sym, ExecutionContext{
			args:           ['configured']
			capture_output: true
		})
		assert o_sym2.kind == .ok, o_sym2.message
		assert e.stdout() == 'library\n'
	}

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

fn test_run_files_propagates_nonzero_exit_error_and_allows_exit_zero() {
	mut e := create()

	a_zero := parse_eval_snippet("fn main() { println('ok'); exit(0) }")
	vals := e.run_files(a_zero) or { panic('exit(0) should succeed in run_files: ${err}') }
	assert vals.len == 1 && vals[0] is VoidValue
	ex0, code0 := e.exit_status()
	assert ex0 && code0 == 0
	assert e.stdout() == 'ok\n'

	a_nonzero := parse_eval_snippet("fn main() { println('before'); exit(3) }")
	mut got_err := ''
	mut got_code := -1
	mut is_exit_signal := false
	e.run_files(a_nonzero) or {
		got_err = err.msg()
		got_code = err.code()
		is_exit_signal = err is ExitSignalError
	}
	assert is_exit_signal
	assert got_err == 'v.eval: exit(3)'
	assert got_code == 3
	ex3, code3 := e.exit_status()
	assert ex3 && code3 == 3
	assert e.stdout() == 'before\n'
}

fn test_user_defined_exit_and_panic_not_shadowed_and_wrong_arity_refused() {
	mut e := create()

	a_user := parse_eval_snippet("
fn exit(code int) int {
	println('user_exit')
	return code + 10
}

fn panic(msg string) string {
	println('user_panic')
	return 'handled:' + msg
}

fn main() {
	println(exit(5))
	println(panic('x'))
}
")
	o_user := e.run_checked(a_user, ExecutionContext{
		capture_output: true
	})
	assert o_user.kind == .ok
	assert e.stdout() == 'user_exit\n15\nuser_panic\nhandled:x\n'

	// Wrong-arity exit() refuses before evaluating arguments.
	a_two := parse_eval_snippet('
fn stop() int {
	exit(7)
	return 0
}

fn main() {
	exit(stop(), 0)
}
')
	o_two := e.run_checked(a_two, ExecutionContext{
		capture_output: true
	})
	assert o_two.kind == .runtime_error
	assert o_two.exit_code == 1
	assert o_two.message.contains('exit expects 1 argument, got 2')
	ex_t, code_t := e.exit_status()
	p_t, msg_t := e.panic_status()
	assert !ex_t && code_t == 0
	assert !p_t && msg_t == ''

	a_zero_arg := parse_eval_snippet('fn main() { exit() }')
	o_zero := e.run_checked(a_zero_arg, ExecutionContext{
		capture_output: true
	})
	assert o_zero.kind == .runtime_error
	assert o_zero.message.contains('exit expects 1 argument, got 0')

	// Qualified wrong-arity main.exit(...) also refuses before evaluating arguments.
	a_qual := parse_eval_snippet("
module main

fn side() int {
	println('side')
	exit(7)
	return 0
}

fn main() {
	main.exit(side(), 0)
}
")
	o_qual := e.run_checked(a_qual, ExecutionContext{
		capture_output: true
	})
	assert o_qual.kind == .runtime_error
	assert o_qual.message.contains('exit expects 1 argument, got 2')
	assert e.stdout() == ''
	ex_q, code_q := e.exit_status()
	p_q, msg_q := e.panic_status()
	assert !ex_q && code_q == 0
	assert !p_q && msg_q == ''

	// Non-i64 runtime Value arguments (string, bool, float, struct, array) refuse with .runtime_error.
	for bad_exit in [
		"fn main() { exit('oops') }",
		'fn main() { exit(true) }',
		'fn main() { exit(1.5) }',
		'struct S { x int }\nfn main() { exit(S{}) }',
		'fn main() { exit([1]) }',
	] {
		o_bad := e.run_checked(parse_eval_snippet(bad_exit), ExecutionContext{
			capture_output: true
		})
		assert o_bad.kind == .runtime_error, bad_exit
		assert o_bad.message.contains('exit expects an integer argument'), o_bad.message
		ex_b, code_b := e.exit_status()
		assert !ex_b && code_b == 0
	}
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

	// Caller-local 2-arg closure named exit must not bypass pre-arg arity refusal in a callee.
	a_closure_arity := parse_eval_snippet("
fn side() int {
	println('side')
	return 0
}

fn stop() {
	exit(side(), 0)
}

fn main() {
	exit := fn (a int, b int) {
		println(a + b)
	}
	exit(1, 2)
	stop()
}
")
	o_ca := e.run_checked(a_closure_arity, ExecutionContext{
		capture_output: true
	})
	assert o_ca.kind == .runtime_error
	assert o_ca.message.contains('exit expects 1 argument, got 2')
	assert e.stdout() == '3\n'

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

	// Ambiguous selective imports across distinct modules fail during registration before init() or main().
	for amb_main in [
		'module main\nimport alpha { exit }\nimport beta { exit }\nfn main() { exit(7) }\n',
		"module main\nimport alpha { exit }\nimport beta { exit }\nfn main() { println('ran') }\n",
		"module main\nimport alpha { exit }\nimport beta { exit }\nfn init() { println('ran') }\nfn main() { exit(7) }\n",
	] {
		mut p_amb := parser.Parser.new(pref.new_preferences())
		p_amb.parse_text('alpha.v', "module alpha\npub fn exit(x int) int { println('alpha'); return x }\n")
		p_amb.parse_text('beta.v', "module beta\npub fn exit(x int) int { println('beta'); return x }\n")
		a_amb := p_amb.parse_text('main.v', amb_main)
		o_amb := e.run_checked(a_amb, ExecutionContext{
			capture_output: true
		})
		assert o_amb.kind == .runtime_error
		assert o_amb.message.contains('ambiguous selective import `exit`')
		assert e.stdout() == ''
		ex_a, code_a := e.exit_status()
		assert !ex_a && code_a == 0
	}

	// Distinct dotted import paths sharing a final module segment still fail ambiguity checks before init()/main().
	mut p_same_leaf := parser.Parser.new(pref.new_preferences())
	p_same_leaf.parse_text('north/shared/m.v', 'module shared\npub fn exit(n int) int { return n + 1 }\n')
	p_same_leaf.parse_text('south/shared/m.v', 'module shared\npub fn exit(n int) int { return n + 2 }\n')
	a_same_leaf := p_same_leaf.parse_text('main.v', "module main\nimport north.shared as north { exit }\nimport south.shared as south { exit }\nfn init() { println('init') }\nfn main() { println(exit(7)) }\n")
	o_same_leaf := e.run_checked(a_same_leaf, ExecutionContext{
		capture_output: true
	})
	assert o_same_leaf.kind == .runtime_error
	assert o_same_leaf.message.contains('ambiguous selective import `exit`')
	assert e.stdout() == ''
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

	for global_init_src in [
		"module main\nenum Mark { first = stop('enum') }\n__global x = stop('global')\nfn stop(tag string) int { println(tag); exit(0); return 1 }\nfn init() { println('init') }",
		"module main\nenum Mark { first = stop('enum') }\n__global x = stop('global')\nfn stop(tag string) int { println(tag); panic('early'); return 1 }\nfn init() { println('init') }",
	] {
		o_no_main := e.run_checked(parse_eval_snippet(global_init_src), ExecutionContext{
			capture_output: true
		})
		assert o_no_main.kind == .runtime_error
		assert o_no_main.message.contains('missing main.main')
		assert e.stdout() == ''
		ex_nm, code_nm := e.exit_status()
		p_nm, msg_nm := e.panic_status()
		assert !ex_nm && code_nm == 0
		assert !p_nm && msg_nm == ''
	}

	mut p_ambig_order := parser.Parser.new(pref.new_preferences())
	p_ambig_order.parse_text('alpha.v', 'module alpha\npub fn exit(x int) int { return x }\n')
	p_ambig_order.parse_text('beta.v', 'module beta\npub fn exit(x int) int { return x }\n')
	a_ambig_order := p_ambig_order.parse_text('main.v', "
module main
import alpha { exit }
import beta { exit }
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
	o_ambig_order := e.run_checked(a_ambig_order, ExecutionContext{
		capture_output: true
	})
	assert o_ambig_order.kind == .runtime_error
	assert o_ambig_order.message.contains('ambiguous selective import `exit`')
	assert e.stdout() == ''

	// Pending defer inside an or block must not run or mask wrong-arity exit() or runtime errors.
	a_or_defer := parse_eval_snippet("
fn main() {
	m := map[string]int{}
	_ = m['missing'] or {
		defer {
			println('cleanup')
			panic('cleanup')
		}
		exit()
		0
	}
}
")
	o_or_defer := e.run_checked(a_or_defer, ExecutionContext{
		capture_output: true
	})
	assert o_or_defer.kind == .runtime_error
	assert o_or_defer.message.contains('exit expects 1 argument, got 0')
	assert e.stdout() == ''
	ex3, code3 := e.exit_status()
	p3, msg3 := e.panic_status()
	assert !ex3 && code3 == 0
	assert !p3 && msg3 == ''
}

fn test_or_block_runtime_error_skips_defer() {
	mut e := create()

	// Ordinary runtime error inside an or block also skips pending defers.
	a_or_missing := parse_eval_snippet("
fn main() {
	m := map[string]int{}
	_ = m['missing'] or {
		defer {
			println('cleanup')
			panic('cleanup')
		}
		missing()
		0
	}
}
")
	o_or_missing := e.run_checked(a_or_missing, ExecutionContext{
		capture_output: true
	})
	assert o_or_missing.kind == .runtime_error
	assert o_or_missing.message.contains('main.missing')
	assert e.stdout() == ''
	ex4, code4 := e.exit_status()
	p4, msg4 := e.panic_status()
	assert !ex4 && code4 == 0
	assert !p4 && msg4 == ''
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

	// Array init exiting propagates exit(3) and skips pending defers cleanly.
	a_arr := parse_eval_snippet("
fn stop() int {
	defer {
		println('stop_defer')
	}
	exit(3)
	return 1
}

fn main() {
	defer {
		println('main_defer')
	}
	_ := []int{len: 1, init: stop()}
	println('after')
}
")
	o_arr := e.run_checked(a_arr, ExecutionContext{
		capture_output: true
	})
	assert o_arr.kind == .exited
	assert o_arr.exit_code == 3
	assert e.stdout() == ''

	// Ordinary runtime error inside array init also unwinds cleanly without running pending defers.
	a_arr_err := parse_eval_snippet("
fn fail_elem() int {
	defer {
		println('elem_defer')
	}
	missing()
	return 1
}

fn main() {
	defer {
		println('main_defer')
	}
	_ := []int{len: 1, init: fail_elem()}
}
")
	o_arr_err := e.run_checked(a_arr_err, ExecutionContext{
		capture_output: true
	})
	assert o_arr_err.kind == .runtime_error
	assert o_arr_err.message.contains('main.missing')
	assert e.stdout() == ''
	ex_ae, code_ae := e.exit_status()
	p_ae, msg_ae := e.panic_status()
	assert !ex_ae && code_ae == 0
	assert !p_ae && msg_ae == ''

	// Directly verify eval_or_failure and eval_array_init_values trim both e.scopes and e.call_stack
	// on error before run_files()'s top-level defer clears them.
	a_direct := parse_eval_snippet("
fn stop() int {
	exit(3)
	return 0
}

fn check_or() {
	m := map[string]int{}
	_ = m['k'] or {
		_ = stop()
		0
	}
}

fn check_arr() {
	_ := []int{len: 1, init: stop()}
}

fn main() {}
")
	e.reset(a_direct)
	e.register_files() or { panic(err) }
	for fn_name in ['check_or', 'check_arr'] {
		e.scopes.clear()
		e.call_stack.clear()
		e.open_scope()
		e.call_stack << CallFrame{
			module_name: 'main'
			fn_name:     fn_name
			scope_idx:   0
		}
		def := e.functions['main'][fn_name]
		mut failed := false
		for stmt_id in e.children(e.node(def.node)) {
			e.exec_stmt(stmt_id) or {
				failed = true
				break
			}
		}
		assert failed
		assert e.scopes.len == 1, '${fn_name} leaked scopes: ${e.scopes.len}'
		assert e.call_stack.len == 1, '${fn_name} leaked call_stack: ${e.call_stack.len}'
	}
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

	// Subsequent unchecked run sees host os.args.
	expected_host_len := os.args.len
	a_host := parse_eval_snippet('fn main() { assert os.args.len == ${expected_host_len} }')
	e.run_files(a_host) or { panic('expected host os.args after restore: ${err}') }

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

	// run_text clears prior exit/panic status and propagates non-zero exit with err.code().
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
	mut rt_code := -1
	e.run_text('fn main() { exit(4) }') or { rt_code = err.code() }
	assert rt_code == 4
	p_after, msg_after := e.panic_status()
	assert !p_after && msg_after == ''
}
