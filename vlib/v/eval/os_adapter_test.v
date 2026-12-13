module eval

import os
import rand
import v.flat
import v.parser
import v.pref

fn parse_os_adapter_snippet(code string) &flat.FlatAst {
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	return p.parse_text('<os_adapter_test>.v', code)
}

fn make_os_adapter_temp_dir(prefix string) string {
	dir := os.join_path(os.vtmp_dir(), '${prefix}_${os.getpid()}_${rand.ulid()}')
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

fn test_os_env_cwd_and_path_helpers() {
	orig_cwd := os.getwd()
	tmp := make_os_adapter_temp_dir('v3_eval_os_env')
	defer {
		os.chdir(orig_cwd) or {}
		os.rmdir_all(tmp) or {}
		os.unsetenv('V3_EVAL_TEST_KEY')
	}
	tmp_lit := tmp.replace('\\', '\\\\')
	a := parse_os_adapter_snippet("
fn main() {
	println(os.setenv('V3_EVAL_TEST_KEY', 'hello', true))
	if v := os.getenv_opt('V3_EVAL_TEST_KEY') {
		println('opt:' + v)
	}
	env := os.environ()
	println('env:' + env['V3_EVAL_TEST_KEY'])
	println(os.unsetenv('V3_EVAL_TEST_KEY'))
	if _ := os.getenv_opt('V3_EVAL_TEST_KEY') {
		println('still_set')
	} else {
		println('unset_ok')
	}
	os.chdir('${tmp_lit}') or { panic(err.msg()) }
	println(os.real_path(os.getwd()) == os.real_path('${tmp_lit}'))
	println(os.is_abs_path('${tmp_lit}'))
	println(os.base('/a/b/file.txt'))
	println(os.file_name('/a/b/file.txt'))
	println(os.file_ext('/a/b/file.txt'))
	println(os.norm_path('a/./b/../c'))
	println(os.home_dir().len > 0)
	println(os.vtmp_dir().len > 0)
	println(os.executable().len > 0)
	println(os.getppid() > 0)
	println(os.expand_tilde_to_home('~/sub').starts_with(os.home_dir()))
	os.flush()
}
")
	mut e := create()
	outcome := e.run_checked(a, ExecutionContext{
		capture_output: true
	})
	assert outcome.kind == .ok, outcome.message
	assert e.stdout() == '0\nopt:hello\nenv:hello\n0\nunset_ok\ntrue\ntrue\nfile.txt\nfile.txt\n.txt\na/c\ntrue\ntrue\ntrue\ntrue\ntrue\n'
}

fn test_os_filesystem_read_write_stat_mv_cp_rm_ls_glob_and_walk() {
	tmp := make_os_adapter_temp_dir('v3_eval_os_fs')
	defer {
		os.rmdir_all(tmp) or {}
	}
	tmp_lit := tmp.replace('\\', '\\\\')
	a := parse_os_adapter_snippet("
fn main() {
	root := '${tmp_lit}'
	sub := os.join_path(root, 'sub')
	os.mkdir(sub) or { panic(err.msg()) }
	nested := os.join_path(sub, 'a', 'b')
	os.mkdir_all(nested) or { panic(err.msg()) }

	f1 := os.join_path(sub, 'one.txt')
	os.write_file(f1, 'hello\\nworld') or { panic(err.msg()) }
	println(os.is_file(f1))
	println(os.is_readable(f1))
	println(os.is_writable(f1))
	println(os.file_size(f1))
	println(os.file_last_mod_unix(f1) > 0)
	st := os.stat(f1) or { panic(err.msg()) }
	println(st.size)
	lst := os.lstat(f1) or { panic(err.msg()) }
	println(lst.size)
	content := os.read_file(f1) or { panic(err.msg()) }
	println(content == 'hello\\nworld')
	bytes := os.read_bytes(f1) or { panic(err.msg()) }
	println(bytes.len)

	f2 := os.join_path(sub, 'lines.txt')
	os.write_lines(f2, ['alpha', 'beta']) or { panic(err.msg()) }
	lines := os.read_lines(f2) or { panic(err.msg()) }
	println(lines.len)
	println(lines[0] + ':' + lines[1])

	f3 := os.join_path(sub, 'copied.txt')
	os.cp(f1, f3) or { panic(err.msg()) }
	os.cp(f1, f3, fail_if_exists: true) or { println('cp_blocked') }
	f4 := os.join_path(sub, 'moved.txt')
	os.mv(f3, f4) or { panic(err.msg()) }
	os.mv(f1, f4, overwrite: false) or { println('mv_blocked') }
	println(os.exists(f3))
	println(os.exists(f4))

	entries := os.ls(sub) or { panic(err.msg()) }
	println(entries.len)

	exts := os.walk_ext(sub, '.txt')
	println(exts.len)

	mut walked_count := 0
	os.walk(sub, fn [mut walked_count] (p string) {
		if p.ends_with('.txt') {
			walked_count++
			println('walk:\${walked_count}')
		}
	})

	matched := os.glob(os.join_path(sub, '*.txt')) or { panic(err.msg()) }
	println(matched.len)

	os.chmod(f4, 0o644) or { panic(err.msg()) }
	os.rm(f4) or { panic(err.msg()) }
	println(os.exists(f4))

	cp_dst := os.join_path(root, 'sub_copy')
	os.cp_all(sub, cp_dst, true) or { panic(err.msg()) }
	println(os.is_file(os.join_path(cp_dst, 'one.txt')))
	os.rmdir_all(cp_dst) or { panic(err.msg()) }
	println(os.exists(cp_dst))

	empty_dir := os.join_path(root, 'empty')
	os.mkdir(empty_dir) or { panic(err.msg()) }
	os.rmdir(empty_dir) or { panic(err.msg()) }
	println(os.exists(empty_dir))

	// Error propagation through IError.msg() inside or {}
	_ := os.read_file(os.join_path(root, 'does_not_exist.txt')) or {
		println(err.msg().len > 0)
		''
	}
}
")
	mut e := create()
	outcome := e.run_checked(a, ExecutionContext{
		capture_output: true
	})
	assert outcome.kind == .ok, outcome.message
	assert e.stdout() == 'true\ntrue\ntrue\n11\ntrue\n11\n11\ntrue\n11\n2\nalpha:beta\ncp_blocked\nmv_blocked\nfalse\ntrue\n4\n3\nwalk:1\nwalk:2\nwalk:3\n3\nfalse\ntrue\nfalse\nfalse\ntrue\n'
}

fn test_os_symlink_readlink_and_walk_does_not_descend_dir_symlink() {
	$if windows {
		return
	}
	tmp := make_os_adapter_temp_dir('v3_eval_os_sym')
	defer {
		os.rmdir_all(tmp) or {}
	}
	tmp_lit := tmp.replace('\\', '\\\\')
	a := parse_os_adapter_snippet("
fn main() {
	root := '${tmp_lit}'
	target_dir := os.join_path(root, 'target')
	os.mkdir(target_dir) or { panic(err.msg()) }
	os.write_file(os.join_path(target_dir, 'inside.txt'), 'x') or { panic(err.msg()) }

	walk_root := os.join_path(root, 'walk')
	os.mkdir(walk_root) or { panic(err.msg()) }
	os.write_file(os.join_path(walk_root, 'real.txt'), 'y') or { panic(err.msg()) }
	link_path := os.join_path(walk_root, 'dir_link')
	os.symlink(target_dir, link_path) or { panic(err.msg()) }
	println(os.is_link(link_path))
	resolved := os.readlink(link_path) or { panic(err.msg()) }
	println(resolved == target_dir)

	mut count := 0
	os.walk(walk_root, fn [mut count] (p string) {
		count++
		if p.ends_with('inside.txt') {
			println('BAD_INSIDE')
		}
		println('symwalk:\${count}')
	})
}
")
	mut e := create()
	outcome := e.run_checked(a, ExecutionContext{
		capture_output: true
	})
	assert outcome.kind == .ok, outcome.message
	assert e.stdout() == 'true\ntrue\nsymwalk:1\nsymwalk:2\n'
}

fn test_os_exec_helpers_and_exit_panic_and_error_refusals() {
	// exec_opt / execute_opt / raw_execute / exists_in_system_path / find_abs_path_of_executable
	sh_name := if os.user_os() == 'windows' { 'cmd.exe' } else { 'sh' }
	ok_cmd := if os.user_os() == 'windows' {
		"['cmd.exe', '/c', 'echo ok']"
	} else {
		"['/bin/sh', '-c', 'printf ok']"
	}
	fail_cmd := if os.user_os() == 'windows' {
		"['cmd.exe', '/c', 'echo fail && exit 3']"
	} else {
		"['/bin/sh', '-c', 'printf fail; exit 3']"
	}

	a_ok := parse_os_adapter_snippet("
fn main() {
	println(os.exists_in_system_path('${sh_name}'))
	p := os.find_abs_path_of_executable('${sh_name}') or { panic(err.msg()) }
	println(p.len > 0)
	r1 := os.exec_opt(${ok_cmd}) or { panic(err.msg()) }
	println(r1.exit_code)
	println(r1.output.trim_space())
	_ := os.exec_opt(${fail_cmd}) or {
		println('err:' + err.msg().trim_space())
		os.Result{}
	}
	r2 := os.raw_execute('echo raw')
	println(r2.exit_code)
	println(r2.output.trim_space())
}
")
	mut e := create()
	o_ok := e.run_checked(a_ok, ExecutionContext{
		capture_output: true
	})
	assert o_ok.kind == .ok, o_ok.message
	assert e.stdout() == 'true\ntrue\n0\nok\nerr:fail\n0\nraw\n'

	// exec_or_exit unwinds immediately with exit code 1 and skips defers
	a_exit := parse_os_adapter_snippet("
fn main() {
	defer {
		println('defer_ran')
	}
	_ := os.exec_or_exit(${fail_cmd})
	println('after_exit')
}
")
	o_exit := e.run_checked(a_exit, ExecutionContext{
		capture_output: true
	})
	assert o_exit.kind == .exited
	assert o_exit.exit_code == 1
	assert e.stdout() == ''
	assert e.stderr().contains('failed   code: 3')

	// exec_or_panic records script panic with command output and skips defers
	a_panic := parse_os_adapter_snippet("
fn main() {
	defer {
		println('defer_ran')
	}
	_ := os.exec_or_panic(${fail_cmd})
	println('after_panic')
}
")
	o_panic := e.run_checked(a_panic, ExecutionContext{
		capture_output: true
	})
	assert o_panic.kind == .panic_
	assert o_panic.exit_code == 1
	assert o_panic.message.trim_space() == 'fail'
	assert e.stdout() == ''
	assert e.stderr().contains('failed   code: 3')

	// Wrong argument type refused cleanly
	a_bad := parse_os_adapter_snippet("
fn main() {
	os.walk('.', 123)
}
")
	o_bad := e.run_checked(a_bad, ExecutionContext{
		capture_output: true
	})
	assert o_bad.kind == .runtime_error
	assert o_bad.message.contains('callback must be a function')

	// os.walk stops immediately when callback calls exit()
	tmp := make_os_adapter_temp_dir('v3_eval_os_walk_exit')
	defer {
		os.rmdir_all(tmp) or {}
	}
	os.write_file(os.join_path(tmp, 'a.txt'), 'a') or { panic(err) }
	os.write_file(os.join_path(tmp, 'b.txt'), 'b') or { panic(err) }
	tmp_lit := tmp.replace('\\', '\\\\')
	a_walk_exit := parse_os_adapter_snippet("
fn main() {
	mut n := 0
	os.walk('${tmp_lit}', fn [mut n] (p string) {
		n++
		println('step:\${n}')
		exit(9)
	})
	println('after_walk')
}
")
	o_we := e.run_checked(a_walk_exit, ExecutionContext{
		capture_output: true
	})
	assert o_we.kind == .exited
	assert o_we.exit_code == 9
	assert e.stdout() == 'step:1\n'

	// Wrong argument types, counts, and unknown params refused with explicit v.eval: errors
	refusal_cases := [
		['fn main() { os.read_file(123) or {} }', 'v.eval: os.read_file expects string'],
		['fn main() { os.getwd("extra") }', 'v.eval: os.getwd expects 0 argument'],
		['fn main() { os.setenv("K", "V") }', 'v.eval: os.setenv expects 3 argument'],
		['fn main() { os.exec_opt([1, 2]) or {} }', 'v.eval: os.exec_opt expects []string'],
		['fn main() { os.glob(123) or {} }', 'v.eval: os.glob expects string'],
		['fn main() { os.chmod(".", "bad") or {} }', 'v.eval: os.chmod expects integer'],
		['fn main() { os.mv("a", "b", overwrite: 123) or {} }',
			'v.eval: os.mv param `overwrite` expects bool'],
		['fn main() { os.mv("a", "b", nope: true) or {} }', 'v.eval: os.mv unknown param `nope`'],
		['fn main() { os.read_file("/nonexistent_v_eval_test_12345") or { _ = err.msg(1) } }',
			'v.eval: IError.msg expects 0 arguments'],
	]
	for rc_case in refusal_cases {
		o := e.run_checked(parse_os_adapter_snippet(rc_case[0]), ExecutionContext{
			capture_output: true
		})
		assert o.kind == .runtime_error, 'expected runtime_error for: ${rc_case[0]}'
		assert o.message.contains(rc_case[1]), 'expected `${rc_case[1]}` in `${o.message}`'
	}

	// IError.str() and string interpolation match V builtin IError.str() for both code == 0 and code > 0
	a_ierr := parse_os_adapter_snippet("
fn main() {
	_ := os.read_file('/nonexistent_v_eval_ierr_test_12345') or {
		expected := if err.code() > 0 { err.msg() + '; code: ' + err.code().str() } else { err.msg() }
		println((err.str() == expected).str())
		println(('\${err}' == expected).str())
		''
	}
	_ := os.stat('/nonexistent_v_eval_ierr_test_12345') or {
		println((err.code() > 0).str())
		expected := err.msg() + '; code: ' + err.code().str()
		println((err.str() == expected).str())
		println(('\${err}' == expected).str())
		return
	}
}
")
	o_ierr := e.run_checked(a_ierr, ExecutionContext{
		capture_output: true
	})
	assert o_ierr.kind == .ok, o_ierr.message
	assert e.stdout() == 'true\ntrue\ntrue\ntrue\ntrue\n'

	// Trailing @[params] kwargs populate omitted fields from struct defaults without evaluating overridden defaults
	a_params := parse_os_adapter_snippet("
fn bad_default() int {
	println('SHOULD_NOT_RUN')
	return 99
}

@[params]
struct Cfg {
	a int = 42
	b string = 'def'
	c int = bad_default()
}

fn describe(prefix string, cfg Cfg) string {
	return prefix + ':' + cfg.a.str() + ':' + cfg.b + ':' + cfg.c.str()
}

fn main() {
	println(describe('p', b: 'hi', c: 1))
	println(describe('q', a: 7, c: 2))
	println(os.path_separator + '|' + os.path_delimiter)
}
")
	o_params := e.run_checked(a_params, ExecutionContext{
		capture_output: true
	})
	assert o_params.kind == .ok, o_params.message
	assert e.stdout() == 'p:42:hi:1\nq:7:def:2\n${os.path_separator}|${os.path_delimiter}\n'

	// Empty path is a no-op; root-only separator matches vlib/os (calls cb('') once on Unix, no-op on Windows)
	a_root := parse_os_adapter_snippet("
fn main() {
	os.walk('', fn (p string) {
		println('EMPTY:' + p)
	})
	os.walk('/', fn (p string) {
		println('ROOT:' + p + '|')
	})
}
")
	o_root := e.run_checked(a_root, ExecutionContext{
		capture_output: true
	})
	assert o_root.kind == .ok, o_root.message
	$if windows {
		assert e.stdout() == ''
	} $else {
		assert e.stdout() == 'ROOT:|\n'
	}
}

fn test_os_result_option_propagation_and_if_guard_unwrapping() {
	tmp := make_os_adapter_temp_dir('v3_eval_os_prop')
	defer {
		os.rmdir_all(tmp) or {}
	}
	good := os.join_path(tmp, 'good.txt')
	os.write_file(good, 'payload') or { panic(err) }
	good_lit := good.replace('\\', '\\\\')
	miss_lit := os.join_path(tmp, 'missing.txt').replace('\\', '\\\\')
	a := parse_os_adapter_snippet("
fn load_bang(p string) !string {
	return os.read_file(p)!
}

fn load_direct(p string) !string {
	return os.read_file(p)
}

fn env_q(k string) ?string {
	return os.getenv_opt(k)?
}

fn env_direct(k string) ?string {
	return os.getenv_opt(k)
}

fn main() {
	if content := load_bang('${good_lit}') {
		println('hit:' + content)
	} else {
		println('bad_hit')
	}
	if _ := load_bang('${miss_lit}') {
		println('bad_miss_bang')
	} else {
		println('miss_bang_ok')
	}
	_ := load_direct('${miss_lit}') or {
		println('miss_direct:' + (err.msg().len > 0).str())
		''
	}
	v1 := env_q('V3_EVAL_MISSING_ENV_XYZ_987') or { 'none_q' }
	v2 := env_direct('V3_EVAL_MISSING_ENV_XYZ_987') or { 'none_direct' }
	println(v1 + '|' + v2)
}
")
	mut e := create()
	outcome := e.run_checked(a, ExecutionContext{
		capture_output: true
	})
	assert outcome.kind == .ok, outcome.message
	assert e.stdout() == 'hit:payload\nmiss_bang_ok\nmiss_direct:true\nnone_q|none_direct\n'

	// User module constants named like stdlib os constants take precedence over eval_os_const.
	mut p_uconst := parser.Parser.new(pref.new_preferences())
	p_uconst.parse_text('lib/os.v', "module os\npub const path_separator = ':'\n")
	a_uconst := p_uconst.parse_text('main.v', 'module main\nimport lib.os as cfg\nfn main() { println(cfg.path_separator) }\n')
	o_uconst := e.run_checked(a_uconst, ExecutionContext{
		capture_output: true
	})
	assert o_uconst.kind == .ok, o_uconst.message
	assert e.stdout() == ':\n'
}

fn test_execute_adapters_preserve_shell_results() {
	mut e := create()
	ctx := ExecutionContext{ capture_output: true }
	success := parse_os_adapter_snippet("
fn main() {
	r := os.execute_opt('echo ok') or { panic(err.msg()) }
	println(r.output.trim_space())
}
")
	assert e.run_checked(success, ctx).kind == .ok
	assert e.stdout() == 'ok\n'
	cmd := if os.user_os() == 'windows' { 'echo one && echo two' } else { 'echo failure; exit 7' }
	code := if os.user_os() == 'windows' { -1 } else { 7 }
	opt := parse_os_adapter_snippet("
fn main() {
	println(os.execute('${cmd}').exit_code)
	_ := os.execute_opt('${cmd}') or {
		println('rejected')
		return
	}
}
")
	assert e.run_checked(opt, ctx).kind == .ok
	assert e.stdout() == '${code}\nrejected\n'
	for name in ['execute_or_exit', 'execute_or_panic'] {
		a := parse_os_adapter_snippet("fn main() { _ := os.${name}('${cmd}') }")
		outcome := e.run_checked(a, ctx)
		if name == 'execute_or_exit' {
			assert outcome.kind == .exited
		} else {
			assert outcome.kind == .panic_
		}
		assert outcome.exit_code == 1
		assert e.stderr().contains('failed   code: ${code}')
	}
}
