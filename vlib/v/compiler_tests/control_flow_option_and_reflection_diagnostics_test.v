import arrays.parallel
import json2
import os
import v.cmdexec
import v.tempname

fn test_production_if_conditions_keep_required_conditional_groups() {
	root := os.join_path(os.temp_dir(), 'if_conditional_group_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn choose(enabled bool) int {
	if (match enabled { true { false } else { true } }) {
		return 0
	}
	return 1
}
fn main() {
	// Production programs omit assertions.
	if choose(false) != 0 { panic("wrong false branch") }
	if choose(true) != 1 { panic("wrong true branch") }
}
')!
	// TinyCC cannot build -prod binaries; use host GCC for TinyCC lanes.
	prod_cc := if @CCOMPILER in ['tcc', 'tinyc'] { 'gcc' } else { @CCOMPILER }
	// Exercise production condition checks without optimizing the generated C.
	modes := ['-no-parallel', '']
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		mut args := [@VEXE, '-no-memory-limit', '-nocache', '-prod', '-no-prod-options', '-cc',
			prod_cc]
		if mode != '' {
			args << mode
		}
		args << ['-o', os.join_path(root, 'choose_${i}'), 'run', source]
		jobs << spawn os.exec(args)
	}
	for i, result in jobs.wait() {
		assert result.exit_code == 0, '${modes[i]}: ${result.output}'
	}
	os.write_file(source, 'fn choose(enabled bool) bool {
	if (enabled) { return true }
	return false
}
fn main() { assert choose(true) }
')!
	nested_source := os.join_path(root, 'nested.v')
	os.write_file(nested_source, 'fn choose(enabled bool) bool {
	if (if enabled { true } else { false }) { return true }
	return false
}
fn main() { assert choose(true) }
')!
	check := [@VEXE, '-nocache', '-prod', '-check']
	job := spawn os.exec([...check, source])
	nested := os.exec([...check, nested_source])
	result := job.wait()
	assert result.exit_code != 0, result.output
	assert result.output.contains('unnecessary `()` in `if` condition'), result.output
	assert nested.exit_code != 0, nested.output
	assert nested.output.contains('cannot start with a parenthesized `if` expression'), nested.output
}

const diagnostic_vexe = @VEXE
const diagnostic_tests_dir = os.dir(@FILE)
const diagnostic_v_dir = os.dir(diagnostic_tests_dir)
const diagnostic_v_src = os.join_path(diagnostic_v_dir, 'v.v')

const wasm_compiler_dir = os.join_path(os.vtmp_dir(), 'v_wasm_compiler_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(match_tail_dir) or {}
	os.rmdir_all(wasm_compiler_dir) or {}
}

fn wasm_diagnostic_compiler() !string {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if os.getenv('VFLAGS') == '' && os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(diagnostic_v_src) {
		return os.real_path(shared)
	}
	v_bin := os.join_path(wasm_compiler_dir, 'compiler') + $if windows { '.exe' } $else { '' }
	if os.is_executable(v_bin) {
		return v_bin
	}
	os.mkdir_all(wasm_compiler_dir)!
	build := os.exec([diagnostic_vexe, '-gc', 'none', '-o', v_bin, diagnostic_v_src])
	assert build.exit_code == 0, build.output
	return v_bin
}

fn test_undefined_sumtype_match_variant_stops_before_codegen() {
	workspace := os.join_path(os.vtmp_dir(), 'v_match_diagnostic_${tempname.unique_token()}')
	os.mkdir(workspace)!
	defer { os.rmdir_all(workspace) or {} }
	source_path := os.join_path(workspace, 'v_undefined_sumtype_variant_${os.getpid()}.v')
	output_path := source_path.all_before_last('.')
	os.write_file(source_path,
		"type Value = int | string\n\nfn main() {\n\tvalue := Value(1)\n\tprintln(match value {\n\t\tNil { 'nil' }\n\t\telse { 'other' }\n\t})\n}\n")!
	result := cmdexec.run_in_merged_with_env(diagnostic_vexe, ['-nocache', '-b', 'c', '-o',
		output_path, source_path], '', {
		'VFLAGS': ''
	})
	assert result.exit_code != 0, result.output
	assert result.output.contains('`Value` has no variant `Nil`'), result.output
	assert !result.output.contains('C compilation failed'), result.output
	assert !result.output.contains('redict__Nil_str'), result.output
}

fn test_wasm_unsupported_aggregate_reports_source_error() {
	workspace := os.join_path(os.vtmp_dir(), 'v_wasm_diagnostic_${tempname.unique_token()}')
	os.mkdir(workspace)!
	defer { os.rmdir_all(workspace) or {} }
	v_bin := wasm_diagnostic_compiler()!
	// Maps of scalar/string keys are supported now; a nested dynamic array is not.
	source_path := os.join_path(workspace, 'v_wasm_nested_array_${os.getpid()}.v')
	output_path := source_path.all_before_last('.') + '.wasm'
	os.write_file(source_path,
		'fn main() {\n\tmut values := [][]int{}\n\tvalues << [1]\n}\n')!
	result :=
		os.exec([v_bin, '-b', 'wasm', '-o', output_path, source_path])
	assert result.exit_code != 0, result.output
	assert result.output.contains('v_wasm_nested_array_${os.getpid()}.v:1:4:'), result.output
	assert result.output.contains('the V wasm backend does not support type `[][]int` yet'), result.output

	assert !result.output.contains('panic:'), result.output
}

// Maps pass the wasm gate, but formatting, comparing and cloning them call runtime
// helpers with no wasm body. They must stay clean diagnostics, not compiler panics.
fn test_wasm_unsupported_map_helpers_report_errors() {
	workspace := os.join_path(os.vtmp_dir(), 'v_wasm_map_diagnostic_${tempname.unique_token()}')
	os.mkdir(workspace)!
	defer { os.rmdir_all(workspace) or {} }
	v_bin := wasm_diagnostic_compiler()!
	map_cases := [
		['println', "fn main() {\n\tmut m := map[string]int{}\n\tm['a'] = 1\n\tprintln(m)\n}\n",
			'does not support runtime value formatting yet'],
		['interpolation',
			"fn main() {\n\tmut m := map[string]int{}\n\tm['a'] = 1\n\ts := '\${m}'\n\tprintln(s)\n}\n",
			'does not support runtime value formatting yet'],
		['eq', "fn main() {\n\tm := {'a': 1}\n\tm2 := {'a': 1}\n\tprintln(m == m2)\n}\n",
			'does not support `==` and `!=` for maps yet'],
		['ne', "fn main() {\n\tm := {'a': 1}\n\tm2 := {'a': 1}\n\tprintln(m != m2)\n}\n",
			'does not support `==` and `!=` for maps yet'],
		['clone', "fn main() {\n\tm := {'a': 1}\n\tm2 := m.clone()\n\tprintln(m2['a'])\n}\n",
			'does not support cloning maps yet'],
		['nested',
			"fn main() {\n\tmut mm := map[string]map[string]int{}\n\tmm['x'] = map[string]int{}\n\tmm['x']['y'] = 5\n}\n",
			'does not support type `map[string]map[string]int` yet'],
	]
	mut commands := [][]string{}
	for c in map_cases {
		source_path := os.join_path(workspace, 'v_wasm_map_${c[0]}_${os.getpid()}.v')
		output_path := source_path.all_before_last('.') + '.wasm'
		os.write_file(source_path, c[1])!
		commands << [v_bin, '-b', 'wasm', '-o', output_path, source_path]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 3)
	for i, result in results {
		c := map_cases[i]
		assert result.exit_code != 0, c[0] + ': ' + result.output
		assert result.output.contains('v_wasm_map_${c[0]}_${os.getpid()}.v:1:4:'), c[0] + ': ' +
			result.output
		assert result.output.contains('error: the V wasm backend ${c[2]}'), c[0] + ': ' +
			result.output
		assert !result.output.contains('panic'), c[0] + ': ' + result.output
	}
}

const match_tail_dir = os.join_path(os.vtmp_dir(), 'v_match_tail_${tempname.unique_token()}')

// Compile on first use so either match test can run on its own.
fn run_match_tail_case(name string) os.Result {
	exe := os.join_path(match_tail_dir, 'prog' + $if windows { '.exe' } $else { '' })
	if !os.is_file(exe) {
		os.mkdir_all(match_tail_dir) or { panic(err) }
		main_v := os.join_path(match_tail_dir, 'main.v')
		os.write_file(main_v, match_tail_source) or { panic(err) }
		compile := os.exec([@VEXE, '-nocache', main_v, '-b', 'c', '-o', exe])
		if compile.exit_code != 0 {
			return compile
		}
	}
	return os.exec([exe, name])
}

const match_tail_source = r'const soft_break = `\u2028`
const page_break = `\u000c`
const column_break = `\u000b`
const wide = `\U0001F600`
const octal = `\101`

fn classify(ch rune) string {
	return match ch {
		`\t` { "tab" }
		`\n`, soft_break { "br" }
		page_break { "page" }
		column_break { "column" }
		wide { "wide" }
		octal { "octal" }
		else { "other" }
	}
}

fn runes() {
	println(classify(`\t`))
	println(classify(soft_break))
	println(classify(page_break))
	println(classify(column_break))
	println(classify(wide))
	println(classify(octal))
	println(int(soft_break))
	println(int(wide))
	println(int(octal))
	println(int(`\e`))
}

fn stepped(a int, b f64) (int, f64) {
	return a + 1, b + 1.0
}

fn pick(kind int, a int, b f64) (int, f64) {
	return match kind {
		1 { stepped(a, b) }
		else { a, b }
	}
}

fn tuples() {
	x, y := pick(1, 3, 4.0)
	println(x)
	println(y)
	p, q := pick(9, 3, 4.0)
	println(p)
	println(q)
}

fn main() {
	match arguments()[1] {
		"runes" { runes() }
		"tuples" { tuples() }
		else { panic("unknown match case") }
	}
}
'

// A rune names its code point in hex, in 16- or 32-bit unicode, or in octal. The
// duplicate-case check read only the letter after the backslash, so a line separator
// and a form feed written as unicode escapes both came out as the letter `u`, and a
// match over them was rejected as handling the same case twice.
fn test_runes_spelled_as_escapes_are_distinct_match_cases() {
	res := run_match_tail_case('runes')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split('\n').map(it.trim_space()) == ['tab', 'br', 'page', 'column',
		'wide', 'octal', '8232', '128512', '65', '27'], res.output
}

// A match returned as several values can hand the whole tuple over in one branch --
// a call that returns it -- and list the parts in another. Only the listing form was
// recognised, so the mixture was reported as returning the type of the last element.
fn test_a_match_returning_a_tuple_may_mix_a_call_with_a_listed_pair() {
	res := run_match_tail_case('tuples')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split('\n').map(it.trim_space()) == ['4', '5.0', '3', '4.0'], res.output
}

// Tests for where `err` exists. An `or {}` block names its error `err`, and so
// does the `else` block right after an `if x := call() {` guard; anywhere else
// `err` is an undefined identifier, unless the program declares something with
// that name. V3 used to accept `err` everywhere as an `IError`: the program
// passed `v -check` and then failed in the C compiler, where no `err` exists.
const prelude = "module main

import os

fn fails() !int {
	return error('x')
}

fn maybe() ?int {
	return none
}
"

struct Case {
	name string
	top  string // top-level code before main
	body string // the body of main; «err» marks the use that is checked
	ok   bool   // whether `err` is defined at the marked use
}

struct ErrScopeDiagnostic {
	file     string
	line     int
	col      int
	severity string
	message  string
}

const undefined_err_messages = ['undefined ident: `err`', 'undefined variable: `err`']

// option_err_hint follows the message when the block handles a failed Option.
const option_err_hint = ' (an Option carries no error, so `err` is not bound when it fails; return a Result `!T` to get the error)'

// option_err_cases names the rejected cases whose message ends with option_err_hint.
const option_err_cases = ['second_guard_else', 'option_guard_else', 'option_or', 'map_guard_else',
	'array_guard_else', 'option_fn_value_param_or']

const cases = [
	// outside any `or {}` block or guard `else`: an undefined identifier
	Case{'after_guard', '', 'if x := fails() {\n\t\tprintln(x)\n\t} else {\n\t}\n\tprintln(«err»)', false},
	Case{'no_block', '', 'println(«err»)', false},
	Case{'after_or', '', 'x := fails() or { 0 }\n\tprintln(x)\n\tprintln(«err»)', false},
	Case{'after_nested_or', '', 'x := fails() or {\n\t\ty := fails() or { 1 }\n\t\ty\n\t}\n\tprintln(x)\n\tprintln(«err»)', false},
	Case{'guard_then', '', 'if x := fails() {\n\t\tprintln(«err»)\n\t\tprintln(x)\n\t}', false},
	Case{'guard_else_if', '', 'if x := fails() {\n\t\tprintln(x)\n\t} else if os.args.len > 5 {\n\t\tprintln(«err»)\n\t}', false},
	Case{'guard_else_after_else_if', '', 'if x := fails() {\n\t\tprintln(x)\n\t} else if os.args.len > 5 {\n\t} else {\n\t\tprintln(«err»)\n\t}', false},
	Case{'plain_if_else', '', 'if os.args.len > 0 {\n\t\tprintln(1)\n\t} else {\n\t\tprintln(«err»)\n\t}', false},
	Case{'match_branch', '', 'match os.args.len {\n\t\t0 { println(«err») }\n\t\telse {}\n\t}', false},
	Case{'interpolation', '', "if x := fails() {\n\t\tprintln(x)\n\t} else {\n\t}\n\tprintln('error: \${«err»}')", false},
	// inside the blocks that name the error
	Case{'or_block', '', 'x := fails() or {\n\t\tprintln(«err»)\n\t\t0\n\t}\n\tprintln(x)', true},
	Case{'or_nested_block', '', 'x := fails() or {\n\t\tif os.args.len > 0 {\n\t\t\tprintln(«err»)\n\t\t}\n\t\t0\n\t}\n\tprintln(x)', true},
	Case{'or_closure_capture', '', 'x := fails() or {\n\t\tf := fn [err] () {\n\t\t\tprintln(«err»)\n\t\t}\n\t\tf()\n\t\t0\n\t}\n\tprintln(x)', true},
	Case{'guard_else', '', 'if x := fails() {\n\t\tprintln(x)\n\t} else {\n\t\tprintln(«err»)\n\t}', true},
	Case{'guard_else_nested', '', 'if x := fails() {\n\t\tprintln(x)\n\t} else {\n\t\tif os.args.len > 0 {\n\t\t\tprintln(«err»)\n\t\t}\n\t}', true},
	Case{'second_guard_else', '', 'if x := fails() {\n\t\tprintln(x)\n\t} else if y := maybe() {\n\t\tprintln(y)\n\t} else {\n\t\tprintln(«err»)\n\t}', false},
	Case{'option_guard_else', '', 'if x := maybe() {\n\t\tprintln(x)\n\t} else {\n\t\tprintln(«err»)\n\t}', false},
	Case{'option_or', '', 'x := maybe() or {\n\t\tprintln(«err»)\n\t\t0\n\t}\n\tprintln(x)', false},
	Case{'return_err_in_else', 'fn g() !int {\n\tif x := fails() {\n\t\treturn x\n\t} else {\n\t\treturn «err»\n\t}\n}\n', 'println(g() or { 0 })', true},
	Case{'mut_guard_else', '', 'if mut x := fails() {\n\t\tx++\n\t\tprintln(x)\n\t} else {\n\t\tprintln(«err»)\n\t}', true},
	Case{'map_guard_else', '', "m := {'a': 1}\n\tif v := m['b'] {\n\t\tprintln(v)\n\t} else {\n\t\tprintln(«err»)\n\t}", false},
	Case{'array_guard_else', '', 'a := [1]\n\tif v := a[3] {\n\t\tprintln(v)\n\t} else {\n\t\tprintln(«err»)\n\t}', false},
	Case{'chan_guard_else', '', 'ch := chan int{cap: 1}\n\tch.close()\n\tif v := <-ch {\n\t\tprintln(v)\n\t} else {\n\t\tprintln(«err»)\n\t}', true},
	// a call through a fn-typed value named like a function (`open`, `read`)
	Case{'fn_value_param_or', 'fn call(open fn () !int) !int {\n\tx := open() or { return «err» }\n\treturn x\n}\n', 'println(call(fails) or { 0 })', true},
	Case{'fn_value_local_or', '', 'read := fails\n\tx := read() or {\n\t\tprintln(«err»)\n\t\t0\n\t}\n\tprintln(x)', true},
	Case{'option_fn_value_param_or', 'fn call(open fn () ?int) ?int {\n\tx := open() or {\n\t\tprintln(«err»)\n\t\treturn none\n\t}\n\treturn x\n}\n', 'println(call(maybe) or { 0 })', false},
	Case{'closure_calls_fn_shadowed_outside', '', 'fails := maybe\n\tf := fn () {\n\t\tx := fails() or {\n\t\t\tprintln(«err»)\n\t\t\t0\n\t\t}\n\t\tprintln(x)\n\t}\n\tf()\n\t_ = fails', true},
	Case{'closure_lambda_calls_fn_shadowed_outside', '', 'fails := maybe\n\tf := fn () {\n\t\tr := [1].map(|x| fails() or {\n\t\t\tprintln(«err»)\n\t\t\tx\n\t\t})\n\t\tprintln(r)\n\t}\n\tf()\n\t_ = fails', true},
	// something the program declares with that name
	Case{'local_named_err', '', 'err := 5\n\tprintln(«err»)', true},
	Case{'param_named_err', 'fn show(err string) {\n\tprintln(«err»)\n}\n', "show('a')", true},
	Case{'const_named_err', 'const err = 5\n', 'println(«err» + 1)', true},
]

// expected_err_messages returns the messages accepted for the rejected case `c`.
fn expected_err_messages(c Case) []string {
	if c.name in option_err_cases {
		return undefined_err_messages.map(it + option_err_hint)
	}
	return undefined_err_messages
}

fn unmarked(text string) string {
	return text.replace('«', '').replace('»', '')
}

fn program(c Case) string {
	return prelude + '\n' + unmarked(c.top) + '\nfn main() {\n\t' + unmarked(c.body) + '\n}\n'
}

// marked_position returns the line and column, 1-based, of the marked `err`.
fn marked_position(c Case) (int, int) {
	text := if c.top.contains('«') {
		prelude + '\n' + c.top.all_before('«')
	} else {
		prelude + '\n' + unmarked(c.top) + '\nfn main() {\n\t' + c.body.all_before('«')
	}
	lines := text.split('\n')
	return lines.len, lines.last().runes().len + 1
}

// check_program runs `v -check` on the program of `c`.
fn check_program(c Case) os.Result {
	dir := os.join_path(os.vtmp_dir(), 'v_err_scope_${c.name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'main.v'), program(c)) or { panic(err) }
	return check_err_scope_source(os.join_path(dir, 'main.v'))
}

fn check_err_scope_source(path string, flags ...string) os.Result {
	return os.exec([@VEXE, '-nocache', '-gc', 'none', '-nocolor', '-check', ...flags, path])
}

// run_err_scope_batch runs `v -check` on one program that holds each case of `batch` as a module.
fn run_err_scope_batch(name string, batch []Case) os.Result {
	dir := os.join_path(os.vtmp_dir(), 'v_err_scope_batch_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	modules := batch.map('err_scope_${it.name}')
	for i, c in batch {
		module_name := modules[i]
		module_dir := os.join_path(dir, module_name)
		os.mkdir(module_dir) or { panic(err) }
		// Keep the original entry point reachable and the marked use at its original location.
		source := program(c).replace_once('module main\n', 'module ${module_name}\n').replace_once('\nfn main()',
			'\npub fn exercise()')
		os.write_file(os.join_path(module_dir, '${module_name}.v'), source) or { panic(err) }
	}
	imports := modules.map('import ${it}')
	calls := modules.map('\t${it}.exercise()')
	main_path := os.join_path(dir, 'main.v')
	os.write_file(main_path, 'module main\n\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n') or {
		panic(err)
	}
	return check_err_scope_source(main_path, '-json-errors')
}

// wrong_in_batch reports a wrong exit code, any error when `expected_exit` is 0, and otherwise each case of
// `batch` without its expected error. Other errors are not reported. `result` has JSON diagnostics.
fn wrong_in_batch(batch []Case, result os.Result, expected_exit int) []string {
	mut wrong := []string{}
	if result.exit_code != expected_exit {
		wrong << 'exit code: expected ${expected_exit}, got ${result.exit_code}\n${result.output}'
	}
	mut errors := map[string][]ErrScopeDiagnostic{}
	for line in result.output.split_into_lines() {
		if !line.starts_with('{') {
			continue
		}
		diagnostic := json2.decode[ErrScopeDiagnostic](line) or { panic(err) }
		if diagnostic.severity == 'error' {
			errors[os.file_name(diagnostic.file)] << diagnostic
		}
	}
	if expected_exit == 0 {
		wrong << errors.keys().map('${it}: expected no errors, got: ${errors[it]}')
		return wrong
	}
	for c in batch {
		line, col := marked_position(c)
		expected := expected_err_messages(c)
		found := errors['err_scope_${c.name}.v']
		if !found.any(it.line == line && it.col == col && it.message.all_before('\n') in expected) {
			wrong << '${c.name}: expected one of ${expected} at ${line}:${col}, got: ${found}'
		}
	}
	return wrong
}

// wrong_in_program reports an accepted case that fails or prints an error, and a rejected case without its
// expected error. Other errors of a rejected case are not reported.
fn wrong_in_program(c Case, result os.Result) []string {
	errors := result.output.split_into_lines().filter(it.contains(': error: '))
	if c.ok {
		if result.exit_code != 0 || errors.len > 0 {
			return ['${c.name}: expected a successful check\n${result.output}']
		}
		return []
	}
	line, col := marked_position(c)
	expected := expected_err_messages(c)
	if errors.any(it.all_after('main.v:${line}:${col}: error: ') in expected) {
		return []
	}
	return ['${c.name}: expected one of ${expected} at ${line}:${col}, got: ${errors}']
}

// wrong_err_scope_cases checks `all` with `run_batch`, or one by one with `run_program`.
fn wrong_err_scope_cases(all []Case, vflags string, run_batch fn (string, []Case) os.Result, run_program fn (Case) os.Result) []string {
	mut wrong := []string{}
	// Custom flags can affect module lookup or limit diagnostics for the batch.
	if vflags.trim_space() in ['', '-gc none'] {
		accepted := all.filter(it.ok)
		rejected := all.filter(!it.ok)
		wrong << wrong_in_batch(accepted, run_batch('accepted', accepted), 0)
		wrong << wrong_in_batch(rejected, run_batch('rejected', rejected), 1)
		return wrong
	}
	for c in all {
		wrong << wrong_in_program(c, run_program(c))
	}
	return wrong
}

fn test_err_exists_only_where_an_error_is_handled() {
	wrong := wrong_err_scope_cases(cases, os.getenv('VFLAGS'), run_err_scope_batch, check_program)
	assert wrong.len == 0, wrong.join('\n')
}

const plain_err_message = 'undefined ident: `err`'
const option_err_message = 'undefined variable: `err` (an Option carries no error, so `err` is not bound when it fails; return a Result `!T` to get the error)'

// wrong_names returns the part of each description that names what is wrong.
fn wrong_names(wrong []string) []string {
	return wrong.map(it.all_before(':'))
}

// json_diagnostic returns a line of `-json-errors` output about the file `name`.
fn json_diagnostic(name string, line int, col int, severity string, message string) string {
	return '{"file":"/tmp/${name}","line":${line},"col":${col},"severity":"${severity}","message":"${message}"}'
}

fn test_wrong_batch_diagnostics_are_noticed() {
	rejected := cases.filter(it.name in ['after_guard', 'option_or'])
	plain := json_diagnostic('err_scope_after_guard.v', 19, 10, 'error', plain_err_message)
	option := json_diagnostic('err_scope_option_or.v', 16, 11, 'error', option_err_message +
		'\\nmore details')
	right := ['a line that is not JSON', plain, option].join('\n')
	assert wrong_in_batch(rejected, os.Result{1, right}, 1) == []
	assert wrong_names(wrong_in_batch(rejected, os.Result{0, right}, 1)) == ['exit code']
	wrong_lines := [
		json_diagnostic('err_scope_option_or.v', 17, 11, 'error', option_err_message),
		json_diagnostic('err_scope_option_or.v', 16, 12, 'error', option_err_message),
		json_diagnostic('err_scope_option_or.v', 16, 11, 'warning', option_err_message),
		json_diagnostic('err_scope_option_or.v', 16, 11, 'error', plain_err_message),
		json_diagnostic('main.v', 16, 11, 'error', option_err_message),
	]
	assert wrong_lines.filter(wrong_names(wrong_in_batch(rejected, os.Result{1, plain + '\n' + it}, 1)) != [
		'option_or',
	]) == []
	hinted := plain.replace(plain_err_message, plain_err_message + option_err_hint)
	assert wrong_names(wrong_in_batch(rejected, os.Result{1, hinted + '\n' + option}, 1)) == [
		'after_guard',
	]
	assert wrong_names(wrong_in_batch(rejected, os.Result{1, ''}, 1)) == ['after_guard', 'option_or']

	accepted := cases.filter(it.name in ['or_block', 'guard_else'])
	warning := json_diagnostic('err_scope_or_block.v', 15, 11, 'warning', 'unused')
	assert wrong_in_batch(accepted, os.Result{0, warning}, 0) == []
	assert wrong_names(wrong_in_batch(accepted, os.Result{0, right}, 0)) == [
		'err_scope_after_guard.v',
		'err_scope_option_or.v',
	]
}

fn test_wrong_program_diagnostics_are_noticed() {
	plain := cases.filter(it.name == 'after_guard')[0]
	option := cases.filter(it.name == 'option_or')[0]
	accepted := cases.filter(it.name == 'or_block')[0]
	plain_line := '/tmp/main.v:19:10: error: ${plain_err_message}'
	option_line := '/tmp/main.v:16:11: error: ${option_err_message}'
	assert wrong_in_program(plain, os.Result{1, plain_line}) == []
	assert wrong_in_program(option, os.Result{1, option_line}) == []
	wrong_lines := [
		'',
		plain_line,
		option_line.replace('16:11', '17:11'),
		option_line.replace('16:11', '16:12'),
		option_line.replace(option_err_message, plain_err_message),
		option_line.replace('error:', 'warning:'),
	]
	assert wrong_lines.filter(wrong_names(wrong_in_program(option, os.Result{1, it})) != ['option_or']) == []
	hinted := plain_line + option_err_hint
	assert wrong_names(wrong_in_program(plain, os.Result{1, hinted})) == ['after_guard']

	assert wrong_in_program(accepted, os.Result{0, '/tmp/main.v:15:11: warning: unused'}) == []
	assert wrong_names(wrong_in_program(accepted, os.Result{1, ''})) == ['or_block']
	assert wrong_names(wrong_in_program(accepted, os.Result{0, plain_line})) == ['or_block']
}

fn test_custom_flags_check_each_program_by_itself() {
	some := cases.filter(it.name in ['after_guard', 'or_block', 'option_or'])
	run_batch := fn (name string, batch []Case) os.Result {
		return os.Result{2, '${name} ${batch.len}'}
	}
	run_program := fn (c Case) os.Result {
		return os.Result{2, ''}
	}
	batch_flags := ['', '-gc none', ' -gc none ']
	assert batch_flags.filter(wrong_names(wrong_err_scope_cases(some, it, run_batch, run_program)) != [
		'exit code',
		'exit code',
		'after_guard',
		'option_or',
	]) == []
	in_batch := wrong_err_scope_cases(some, '', run_batch, run_program)
	assert in_batch[0] == 'exit code: expected 0, got 2\naccepted 1'
	assert in_batch[1] == 'exit code: expected 1, got 2\nrejected 2'
	one_by_one := wrong_err_scope_cases(some, '-cc tcc', run_batch, run_program)
	assert wrong_names(one_by_one) == ['after_guard', 'or_block', 'option_or']
}

// build_program compiles `source` as `main.v` to check instantiated generic function bodies.
fn build_program(name string, source string) os.Result {
	dir := os.join_path(os.vtmp_dir(), 'v_err_scope_build_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'main.v'), source) or { panic(err) }
	return os.exec([@VEXE, '-nocache', '-gc', 'none', '-nocolor', '-o', os.join_path(dir, 'main'),
		os.join_path(dir, 'main.v')])
}

const generic_or_block = "module main

import io

struct Reader {}

struct App {
mut:
	id string
}

fn read[T](mut r T) !int {
	_ = r
	return error('x')
}

fn (mut app App) handle[T](mut reader T) {
	for {
		n := read(mut reader) or {
			if err is io.Eof {
				break
			}
			if err.msg().starts_with('x') {
				app.id = err.msg()
				break
			}
			break
		}
		println(n)
	}
}

fn main() {
	mut app := App{}
	mut r := Reader{}
	app.handle(mut r)
}
"

fn test_err_in_the_or_block_of_an_instance_of_a_generic_function() {
	result := build_program('generic_or', generic_or_block)
	assert result.exit_code == 0, result.output
	assert !result.output.contains(': error: '), result.output
}

struct UnwrappedNoneCase {
	statement string
	path      string
	output    string
}

fn test_unwrapped_values_cannot_be_compared_with_none() {
	dir := os.join_path(os.vtmp_dir(), 'unwrapped_none_${tempname.unique_token()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	mut statements := []string{}
	for expression in ['maybe()? == none', 'none == maybe()?', 'maybe()? != none', 'none != maybe()?',
		'maybe()? == (none)', '(none) != maybe()?', '(maybe() or { 0 }) == none', 'required()! == none'] {
		statements << 'assert ${expression}'
		statements << 'if ${expression} { println("absent") }'
	}
	// Custom flags can limit diagnostics or change module lookup.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		check_unwrapped_none_individually(dir, statements)!
		return
	}
	mut imports := []string{cap: statements.len}
	for i, statement in statements {
		name := 'comparison_${i}'
		module_dir := os.join_path(dir, name)
		os.mkdir(module_dir)!
		os.write_file(os.join_path(module_dir, '${name}.v'), 'module ${name}\n' + unwrapped_none_program(statement))!
		imports << 'import ${name} as _'
	}
	path := os.join_path(dir, 'main.v')
	output := os.join_path(dir, 'main.c')
	os.write_file(path, imports.join('\n') + '\nfn main() {}\n')!
	result := cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', '-nocolor', '-o', output, path])
	assert result.exit_code != 0, result.output
	assert !os.exists(output), 'the checker must reject the expressions before C generation'
	errors := result.output.split_into_lines().filter(it.contains(': error: '))
	for i, statement in statements {
		assert errors.any(it.contains('comparison_${i}.v:') && it.contains('cannot compare with `none`')
			&& it.contains('is not an Option')), '${statement}: ${result.output}'
	}
}

fn unwrapped_none_program(statement string) string {
	return 'fn maybe() ?int { return 1 }
fn required() !int { return 1 }
fn main() { ${statement} }
'
}

fn check_unwrapped_none_individually(dir string, statements []string) ! {
	mut none_cases := []UnwrappedNoneCase{cap: statements.len}
	for i, statement in statements {
		path := os.join_path(dir, 'main_${i}.v')
		output := os.join_path(dir, 'main_${i}.c')
		os.write_file(path, unwrapped_none_program(statement))!
		none_cases << UnwrappedNoneCase{statement, path, output}
	}
	results := parallel.amap(none_cases, fn (c UnwrappedNoneCase) os.Result {
		return cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', '-o', c.output, c.path])
	}, workers: 4)
	for i, result in results {
		c := none_cases[i]
		assert result.exit_code != 0, '${c.statement}: ${result.output}'
		assert result.output.contains('cannot compare with `none`'), result.output
		assert result.output.contains('is not an Option'), result.output
		assert !os.exists(c.output), 'the checker must reject the expression before C generation'
	}
}

fn test_wrapped_options_still_compare_with_none() {
	dir := os.join_path(os.vtmp_dir(), 'wrapped_none_${tempname.unique_token()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, 'fn maybe(present bool) ?int {
	if present { return 7 }
	return none
}
fn main() {
	assert maybe(false) == none
	assert none == maybe(false)
	assert maybe(true) != none
	assert none != maybe(true)
	assert maybe(false) == (none)
	assert (none) != maybe(true)
	value := maybe(true)
	if value != none {
		assert value != none
		assert value != (none)
	}
}
')!
	result := cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', 'run', path])
	assert result.exit_code == 0, result.output
}

fn test_generic_reflection_compile_error_has_position_without_unknown_function() {
	root := os.join_path(os.vtmp_dir(), 'generic_compile_error_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	expected_lines := {
		'methods': 7
		'fields':  6
	}
	for member in expected_lines.keys() {
		module_dir := os.join_path(root, member)
		os.mkdir(module_dir)!
		source := os.join_path(module_dir, '${member}.v')
		declaration := if member == 'methods' {
			'struct App {}\nfn (a &App) handler(x int) int { return x }'
		} else {
			'struct App { name string; age int }'
		}
		condition := if member == 'methods' { 'item.args.len != 2' } else { 'item.typ is int' }
		os.write_file(source, 'module ${member}\n${declaration}\nfn check[T]() {\n\t\$for item in T.${member} {\n\t\t\$if ${condition} {\n\t\t\t\$compile_error("invalid reflected member")\n\t\t}\n\t}\n}\npub fn exercise() { check[App]() }')!
	}
	main := os.join_path(root, 'main.v')
	os.write_file(main, 'module main

import methods
import fields

fn main() {
	methods.exercise()
	fields.exercise()
}
')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-o',
		os.join_path(root, 'output.c'), main])
	assert result.exit_code != 0, result.output
	assert !result.output.contains('unknown function'), result.output
	message := 'error: compile-time error: invalid reflected member'
	for member, line in expected_lines {
		assert result.output.count('${member}.v:${line}:4: ${message}') == 1, result.output
	}
	assert result.output.count(message) == expected_lines.len, result.output
}

fn test_compile_error_rejects_non_literal_message_explicitly() {
	root := os.join_path(os.vtmp_dir(), 'compile_error_message_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'message.v')
	os.write_file(source, 'fn main() { \$compile_error("name " + "handler") }')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-o',
		os.join_path(root, 'output.c'), source])
	assert result.exit_code != 0
	assert result.output.contains('`\$compile_error` expects a string literal'), result.output
	assert !result.output.contains('unknown function'), result.output
}

fn check_direct_unbound_values_require_mut(root string, source_path string, c_path string) ! {
	bodies := {
		'local':    'struct LocalApp { mut: value int }
fn (mut app LocalApp) add(x int) int { app.value += x; return app.value }
fn main() { mut app := LocalApp{}; f := LocalApp.add; _ = f(&app, 1) }'
		'imported': 'import sample
fn main() { mut app := sample.App{}; f := sample.App.add; _ = f(&app, 1) }'
	}
	mut modules := []string{cap: 4}
	for kind, body in bodies {
		for i, invocation in [body, body.replace('_ = f(', '_ = (f)(')] {
			name := '${kind}_unbound_call_${i}'
			modules << name
			dir := os.join_path(root, name)
			os.mkdir(dir)!
			os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n\n${invocation}\n')!
		}
	}
	imports := modules.map('import ${it} as _')
	os.write_file(source_path, 'module main\n\n${imports.join('\n')}\n\nfn main() {}\n')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-nocolor', '-o', c_path,
		source_path])
	assert result.exit_code != 0, result.output
	mut missing_mut := map[string]bool{}
	for line in result.output.split_into_lines() {
		location, message := line.split_once(': error: ') or { continue }
		if message.contains('is `mut`, so use') {
			// Strip the line and column while preserving drive letters in the path.
			file := location.all_before_last(':').all_before_last(':')
			missing_mut[os.file_name(file)] = true
		}
	}
	for name in modules {
		assert '${name}.v' in missing_mut, '${name}: missing mut argument diagnostic\n${result.output}'
	}
}

fn test_unbound_reflected_values_enforce_privacy_and_mut_arguments() {
	root := os.join_path(os.vtmp_dir(), 'unbound_value_contract_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'sample'))!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main.c')
	os.write_file(os.join_path(root, 'sample', 'sample.v'), 'module sample
pub struct App {
pub mut:
 base int
}
pub fn (app &App) one(x int) int { return app.base + x }
pub fn (mut app App) add(x int) int { app.base += x; return app.base }
fn (app &App) secret(x int) int { return app.base - x }
')!
	os.write_file(source_path, 'import sample
fn reflected[T](app &T) int {
 mut result := 0
 \$for method in T.methods {
  \$if method.name == "secret" {
   f := T.\$method
   result = f(app, 1)
  }
 }
 return result
}
fn main() { app := sample.App{}; println(reflected[sample.App](&app)) }
')!
	private_result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-o', c_path, source_path])
	assert private_result.exit_code != 0, private_result.output
	assert private_result.output.contains('method `sample.App.secret` is private'), private_result.output

	check_direct_unbound_values_require_mut(root, source_path, c_path)!
	mut commands := [][]string{}
	for body in [
		'import sample
fn reflected[T](mut app T) {
 \$for method in T.methods {
  \$if method.name == "add" {
   f := T.\$method
   _ = f(&app, 1)
  }
 }
}
fn main() { mut app := sample.App{}; reflected[sample.App](mut app) }',
		'import sample
fn reflected[T](mut app T) {
 \$for method in T.methods {
  \$if method.name == "add" {
   _ = (T.\$method)(&app, 1)
  }
 }
}
fn main() { mut app := sample.App{}; reflected[sample.App](mut app) }',
		'import sample
fn reflected[T](mut app T) {
 \$for method in T.methods {
  \$if method.name == "add" {
   fs := [T.\$method]
   _ = fs[0](&app, 1)
  }
 }
}
fn main() { mut app := sample.App{}; reflected[sample.App](mut app) }',
		'import sample
fn reflected[T](mut app T) {
 \$for method in T.methods {
  \$if method.name == "add" {
   fs := {"add": T.\$method}
   _ = (fs["add"] or { panic("missing") })(&app, 1)
  }
 }
}
fn main() { mut app := sample.App{}; reflected[sample.App](mut app) }',
		'import sample
struct Holder[T] {
 @[required]
 f fn (mut T, int) int
}
fn reflected[T](mut app T) {
 \$for method in T.methods {
  \$if method.name == "add" {
   holder := Holder[T]{f: T.\$method}
   _ = holder.f(&app, 1)
  }
 }
}
fn main() { mut app := sample.App{}; reflected[sample.App](mut app) }',
	] {
		invocations := if body.contains('_ = f(') {
			[body, body.replace('_ = f(', '_ = (f)(')]
		} else if body.contains('_ = fs[0](') {
			[body, body.replace('_ = fs[0](', '_ = (fs[0])(')]
		} else if body.contains('_ = holder.f(') {
			[body, body.replace('_ = holder.f(', '_ = (holder.f)(')]
		} else {
			[body]
		}
		for invocation in invocations {
			path := os.join_path(root, 'missing_mut_${commands.len}.v')
			output := os.join_path(root, 'missing_mut_${commands.len}.c')
			os.write_file(path, invocation + '\n')!
			commands << [@VEXE, '-no-retry-compilation', '-nocache', '-o', output, path]
		}
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, missing_mut in results {
		assert missing_mut.exit_code != 0, '${commands[i].last()}: ${missing_mut.output}'
		assert missing_mut.output.contains('is `mut`, so use'), missing_mut.output
	}
	os.write_file(source_path, 'import sample
struct Holder[T] {
 @[required]
 f fn (mut T, int) int
}
fn reflected[T](mut app T) int {
 mut result := 0
 \$for method in T.methods {
  \$if method.name == "add" {
   result = (T.\$method)(mut app, 2)
   fs := [T.\$method]
   result = fs[0](mut app, 2)
   fs_map := {"add": T.\$method}
   result = (fs_map["add"] or { panic("missing") })(mut app, 2)
   holder := Holder[T]{f: T.\$method}
   result = holder.f(mut app, 2)
   result = app.\$method(1)
   result = app.add(1)
  }
 }
 return result
}
struct ArrayApp { mut: value int }
fn (mut app ArrayApp) add[Y](x int) []int { app.value += x; return [app.value] }
fn invoke_array[T](mut app T) {
 result := app.add[int](1)
 if result != [1] { panic("generic array result") }
}
fn check_generic_array_receiver() {
 mut app := ArrayApp{}
 invoke_array[ArrayApp](mut app)
 if app.value != 1 { panic("generic array receiver") }
 println("generic array receiver passed")
}

struct CallbackApp { mut: value int }
fn increment(y int) int { return y + 1 }
fn (mut app CallbackApp) callback[Y](x int) fn (int) int { app.value += x; return increment }
fn invoke_callback[T](mut app T) {
 f := app.callback[int](1)
 result := f(2)
 if result != 3 { panic("generic callback result") }
}
fn check_generic_callback_receiver() {
 mut app := CallbackApp{}
 invoke_callback[CallbackApp](mut app)
 if app.value != 1 { panic("generic callback receiver") }
 println("generic callback receiver passed")
}

struct BoundApp { mut: value int }
fn (mut app BoundApp) add(x int) int { app.value += x; return app.value }
fn reflected_bound_array[T](mut app T) {
 \$for method in T.methods {
  \$if method.name == "add" {
   f := app.\$method
   fs := [f]
   result := fs[0](1)
   if result != 1 { panic("bound local array result") }
  }
 }
}
fn check_bound_local_array_receiver() {
 mut app := BoundApp{}
 reflected_bound_array[BoundApp](mut app)
 if app.value != 1 { panic("bound local receiver") }
 println("bound local array passed")
}

fn main() {
 mut app := sample.App{base: 10}
 read := sample.App.one
 read_result := read(&app, 1)
 if read_result != 11 { panic("public read result") }
 write := sample.App.add
 write_result := write(mut app, 3)
 if write_result != 13 { panic("public write result") }
 reflected_result := reflected[sample.App](mut app)
 if reflected_result != 23 || app.base != 23 { panic("reflected carrier result") }
 println("OK")
 check_generic_array_receiver()
 check_generic_callback_receiver()
 check_bound_local_array_receiver()
}
')!
	out := os.join_path(root, 'valid_calls')
	compile := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-o', out, source_path])
	assert compile.exit_code == 0, compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
	expected := [
		'OK',
		'generic array receiver passed',
		'generic callback receiver passed',
		'bound local array passed',
	]
	assert run.output.trim_space().split_into_lines() == expected, run.output
}
