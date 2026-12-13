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
	assert choose(false) == 0
	assert choose(true) == 1
}
')!
	// TinyCC cannot build -prod binaries; use host GCC for TinyCC lanes.
	prod_cc := if @CCOMPILER in ['tcc', 'tinyc'] { 'gcc' } else { @CCOMPILER }
	for mode in ['-no-parallel', ''] {
		result := os.execute('${os.quoted_path(@VEXE)} -no-memory-limit -nocache -prod -cc ${prod_cc} ${mode} run ${os.quoted_path(source)}')
		assert result.exit_code == 0, '${mode}: ${result.output}'
	}
	os.write_file(source, 'fn choose(enabled bool) bool {
	if (enabled) { return true }
	return false
}
fn main() { assert choose(true) }
')!
	result := os.execute('${os.quoted_path(@VEXE)} -nocache -prod -check ${os.quoted_path(source)}')
	assert result.exit_code != 0, result.output
	assert result.output.contains('unnecessary `()` in `if` condition'), result.output
	os.write_file(source, 'fn choose(enabled bool) bool {
	if (if enabled { true } else { false }) { return true }
	return false
}
fn main() { assert choose(true) }
')!
	nested := os.execute('${os.quoted_path(@VEXE)} -nocache -prod -check ${os.quoted_path(source)}')
	assert nested.exit_code != 0, nested.output
	assert nested.output.contains('cannot start with a parenthesized `if` expression'), nested.output
}

const diagnostic_vexe = @VEXE
const diagnostic_tests_dir = os.dir(@FILE)
const diagnostic_v3_dir = os.dir(diagnostic_tests_dir)
const diagnostic_v3_src = os.join_path(diagnostic_v3_dir, 'v.v')

fn wasm_diagnostic_compiler(workspace string) string {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if os.getenv('VFLAGS') == '' && os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(diagnostic_v3_src) {
		return os.real_path(shared)
	}
	v3_bin := os.join_path(workspace, 'compiler') + $if windows { '.exe' } $else { '' }
	build :=
		os.exec([diagnostic_vexe, '-gc', 'none', '-o', v3_bin, diagnostic_v3_src])
	assert build.exit_code == 0, build.output
	return v3_bin
}

fn test_undefined_sumtype_match_variant_stops_before_codegen() {
	workspace := os.join_path(os.vtmp_dir(), 'v3_match_diagnostic_${tempname.unique_token()}')
	os.mkdir(workspace)!
	defer { os.rmdir_all(workspace) or {} }
	source_path := os.join_path(workspace, 'v3_undefined_sumtype_variant_${os.getpid()}.v')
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
	workspace := os.join_path(os.vtmp_dir(), 'v3_wasm_diagnostic_${tempname.unique_token()}')
	os.mkdir(workspace)!
	defer { os.rmdir_all(workspace) or {} }
	v3_bin := wasm_diagnostic_compiler(workspace)
	source_path := os.join_path(workspace, 'v3_wasm_dynamic_map_${os.getpid()}.v')
	output_path := source_path.all_before_last('.') + '.wasm'
	os.write_file(source_path,
		'fn main() {\n\tmut values := map[string]int{}\n\tvalues["one"] = 1\n}\n')!
	result :=
		os.exec([v3_bin, '-b', 'wasm', '-o', output_path, source_path])
	assert result.exit_code != 0, result.output
	assert result.output.contains('v3_wasm_dynamic_map_${os.getpid()}.v:1:4:'), result.output
	assert result.output.contains('the V wasm backend does not support type `map[string]int` yet'), result.output

	assert !result.output.contains('panic:'), result.output
}

// Three things a match branch and a rune literal have to be read correctly for.
//
// A rune names its code point in hex, in 16- or 32-bit unicode, or in octal. The
// duplicate-case check read only the letter after the backslash, so a line separator
// and a form feed written as unicode escapes both came out as the letter `u`, and a
// match over them was rejected as handling the same case twice.
//
// A match returned as several values can hand the whole tuple over in one branch --
// a call that returns it -- and list the parts in another. Only the listing form was
// recognised, so the mixture was reported as returning the type of the last element.

fn match_tail_build_and_run(root string, source string) os.Result {
	main_v := os.join_path(root, 'main.v')
	os.write_file(main_v, source) or { panic(err) }
	exe := os.join_path(root, 'prog')
	compile := os.exec([@VEXE, '-nocache', main_v, '-b', 'c', '-o', exe])
	if compile.exit_code != 0 {
		return compile
	}
	return os.exec([exe])
}

fn test_runes_spelled_as_escapes_are_distinct_match_cases() {
	root := os.join_path(os.vtmp_dir(), 'v3_rune_escape_cases_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	res := match_tail_build_and_run(root, r'const soft_break = `\u2028`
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

fn main() {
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
')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split('\n').map(it.trim_space()) == ['tab', 'br', 'page', 'column',
		'wide', 'octal', '8232', '128512', '65', '27'], res.output
}

fn test_a_match_returning_a_tuple_may_mix_a_call_with_a_listed_pair() {
	root := os.join_path(os.vtmp_dir(), 'v3_tuple_match_tail_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	res := match_tail_build_and_run(root, 'fn stepped(a int, b f64) (int, f64) {
	return a + 1, b + 1.0
}

fn pick(kind int, a int, b f64) (int, f64) {
	return match kind {
		1 { stepped(a, b) }
		else { a, b }
	}
}

fn main() {
	x, y := pick(1, 3, 4.0)
	println(x)
	println(y)
	p, q := pick(9, 3, 4.0)
	println(p)
	println(q)
}
')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split('\n').map(it.trim_space()) == ['4', '5.0', '3', '4.0'], res.output
}
